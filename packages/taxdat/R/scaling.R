# Scaling functions: case draws -> cases and deaths (steps 01-06)
#
# All functions of the scaling chain used by the single scaling script (Analysis/R/run_scaling.R):
# draw matching, config readers, steps 01-04 (cases) and steps 05-06 (deaths).
# postprocess_admin_cases_draws(), the step 00 reader of the genquant output, stays in
# postprocessing.R. The Bayesian model fits are run once by fit_all_scaling_models.R;
# the readers below use their saved outputs.

# Scaling chain (steps 01-06) functions -----------------------------------------
# Scaling country-level case draws from the main pipeline into cases and deaths, in this order:
#   01  divide by the proportion reported                 -> med_sCh
#   02  split by age (p_u5, Model 2), then mild / severe  -> four pieces, med_mild, med_severe
#   03  divide by care-seeking (Wiens et al. 2025), sum   -> all_mild, all_severe, all_sCh
#   04  multiply by country test positivity               -> all_cCh
#   05  multiply med_severe by the facility CFR           -> facility_deaths
#   06  divide by the facility proportion                 -> total_deaths, community_deaths
# Steps 05-06 (deaths functions further down in this file) continue from med_severe in the same run.
#
# Draw matching (see "Draw matching" below) is a config option, the same for
# every step: by draw index (join on .draw) or pairwise (pair table with a
# combined draw id and lineage columns).
#
# Model fits (age, positivity, CFR, facility proportion) are NOT part of the
# per-country run_all() loop: they are fit once by fit_all_scaling_models.R and
# read here from scaling_input_dir. See run_scaling.R (step 7 of set_parameters.R).

# File names written by the fit scripts and read below (scaling_input_dir) ----
AGE_FIT_FILE <- "fit_cad_model2_country_random_endemicity_fixed.rds"

#' Value columns used in the scaling chain
#'
#' Columns that hold a draw-level quantity. slim_to_value() uses this to drop
#' every other value column before two tables are joined on their shared
#' columns, so a value column is never mistaken for a join key.
#' @export
SCALING_VALUE_COLS <- c("admin_cases", "med_sCh",
                        "u5_mild", "u5_severe", "o5_mild", "o5_severe",
                        "med_mild", "med_severe",
                        "all_mild", "all_severe", "all_sCh", "all_cCh",
                        "facility_deaths", "total_deaths", "community_deaths")

#' slim_to_value
#'
#' Keep the key and lineage columns of a draws table and one value column.
#'
#' @param df draws tibble
#' @param col the value column to keep
#' @return df without the other columns listed in SCALING_VALUE_COLS
#' @export
slim_to_value <- function(df, col) {
  dplyr::select(df, -dplyr::any_of(setdiff(SCALING_VALUE_COLS, col)))
}

#' lineage_col_names
#'
#' Names of the lineage columns of a draws table: one column per posterior
#' input, named <input>_draw (case_draw, p_u5_draw, care_mild_draw,
#' care_severe_draw, positivity_draw, cfr_draw, facility_prop_draw). The
#' combined draw id is .draw, which does not match this pattern.
#'
#' @param df draws tibble
#' @return character vector
#' @export
lineage_col_names <- function(df) {
  grep("^[A-Za-z][A-Za-z0-9_]*_draw$", names(df), value = TRUE)
}

# Draw matching ---------------------------------------------------------------

#' align_draws_to_reference
#'
#' Resample a posterior to exactly n_draws draws, re-indexed .draw = 1:n_draws.
#' By draw index: n_draws is the number of case draws, so every input can be
#' joined on .draw. Pairwise: n_draws is the pairwise_n_draws setting, which
#' thins each input to a manageable number of draws before the combinations
#' are built (see make_pair_table()). Sampling is with replacement only when the
#' source has fewer draws than n_draws.
#'
#' Country-level draws (with a country column, e.g. p_u5) come from one model
#' fitted to all countries, so posterior draw k of every country shares the same
#' global parameters. The posterior draw ids are therefore sampled ONCE and the
#' same ids are used for every country: new draw j of every country is the same
#' posterior draw. This keeps the correlation between countries, so totals summed
#' across countries have the right uncertainty. Ids are sampled from the draw ids
#' held by the most countries; a country that is missing some of them (e.g. a
#' fallback table with other ids), or that has more than one row per draw, is
#' resampled on its own, with a message.
#'
#' @param draws_df a tibble with a .draw column (and, optionally, a country column)
#' @param n_draws number of draws to resample to
#' @param keep_source if TRUE, the original .draw is kept in .src_draw, so the
#' lineage columns of a pairwise run point to a row of the input's own draw table
#' @param seed optional seed for this input. When given, the sampled ids depend
#' only on the seed and the draw ids of the input (not on the order of the calls
#' or on other random numbers), so every config picks the same posterior draws.
#' The global random state is restored afterwards.
#'
#' @return draws_df resampled to n_draws rows (per country, if a country
#' column is present), with .draw re-indexed 1:n_draws
#' @export
align_draws_to_reference <- function(draws_df, n_draws, keep_source = FALSE, seed = NULL) {

  if (!is.null(seed)) {
    had_seed <- exists(".Random.seed", envir = globalenv(), inherits = FALSE)
    if (had_seed) old_seed <- get(".Random.seed", envir = globalenv())
    on.exit(if (had_seed) assign(".Random.seed", old_seed, envir = globalenv())
            else rm(".Random.seed", envir = globalenv()), add = TRUE)
    set.seed(seed)
  }

  if (keep_source) {
    draws_df <- dplyr::mutate(draws_df, .src_draw = .draw)
  }

  # posterior draw ids to use, in order: new draw j = posterior draw pick[j]
  pick_ids <- function(ids) {
    ids <- sort(unique(ids))
    ids[sample.int(length(ids), n_draws, replace = length(ids) < n_draws)]
  }
  # rows of df for the picked ids, re-indexed .draw = 1:n_draws (a picked id can repeat)
  take_ids <- function(df, pick) {
    map <- tibble::tibble(.new_draw = seq_along(pick), .draw = pick)
    dplyr::inner_join(df, map, by = ".draw", relationship = "many-to-many") %>%
      dplyr::mutate(.draw = .new_draw) %>%
      dplyr::select(-.new_draw)
  }

  if (!"country" %in% names(draws_df)) {
    if (anyDuplicated(draws_df$.draw)) {   # more than one row per draw: sample rows, as before
      return(draws_df %>%
               dplyr::slice_sample(n = n_draws, replace = nrow(draws_df) < n_draws) %>%
               dplyr::mutate(.draw = dplyr::row_number()))
    }
    return(take_ids(draws_df, pick_ids(draws_df$.draw)) %>% dplyr::arrange(.draw))
  }

  # A country can be linked only if it has one row per draw
  by_country <- split(draws_df, as.character(draws_df$country))   # character: no empty factor levels
  one_row <- vapply(by_country, function(d) !anyDuplicated(d$.draw), logical(1))
  # Reference id set: the set of draw ids held by the most countries (fallback tables with other
  # ids then do not break the link for everyone); linked = countries that have all those ids
  id_sets <- lapply(by_country[one_row], function(d) sort(unique(d$.draw)))
  linked <- character(0)
  common <- integer(0)
  if (length(id_sets) > 0) {
    keys <- vapply(id_sets, function(x) paste(x, collapse = ","), character(1))
    common <- id_sets[[match(names(sort(table(keys), decreasing = TRUE))[1], keys)]]
    linked <- names(id_sets)[vapply(id_sets, function(x) all(common %in% x), logical(1))]
  }

  pick <- if (length(linked) > 0) pick_ids(common) else integer(0)
  unlinked <- setdiff(names(by_country), linked)
  if (length(unlinked) > 0) {
    message("align_draws_to_reference(): resampled on their own (draw ids not shared with the ",
            "other countries): ", paste(unlinked, collapse = ", "))
  }

  out_linked <- if (length(linked) > 0) {
    take_ids(dplyr::filter(draws_df, as.character(country) %in% linked), pick)
  } else NULL
  out_unlinked <- purrr::map_dfr(unlinked, function(cty) {
    by_country[[cty]] %>%
      dplyr::slice_sample(n = n_draws, replace = nrow(by_country[[cty]]) < n_draws) %>%
      dplyr::mutate(.draw = dplyr::row_number())
  })

  dplyr::bind_rows(out_linked, out_unlinked) %>%
    dplyr::arrange(country, .draw)
}

#' make_pair_table
#'
#' Pair table for pairwise draw matching. Each row is one combined draw: its
#' new id (.draw), the upstream draw it extends (.prev_draw) and, for each
#' posterior input, the draw of that input it uses. The table is defined at
#' draw-index level, so it is shared across countries and admin units.
#'
#' If the full cross of upstream draws and input draws has at most max_pairs
#' rows it is used as is; otherwise max_pairs combinations are sampled without
#' replacement.
#'
#' @param prev_draws vector of the upstream .draw values
#' @param input_draws named list: name = lineage column (e.g. "p_u5_draw"),
#' value = vector of that input's .draw values. Independent inputs (e.g. the two
#' care-seeking posteriors) are separate list elements and are drawn independently.
#' @param max_pairs cap on the number of combined draws
#'
#' @return tibble with .draw, .prev_draw and one column per input
#' @export
make_pair_table <- function(prev_draws, input_draws = list(), max_pairs = 1000) {

  if (length(input_draws) == 0 || is.null(names(input_draws)) || any(!nzchar(names(input_draws)))) {
    stop("make_pair_table(): input_draws must be a non-empty named list")
  }

  prev_draws <- sort(unique(prev_draws))
  id_list <- c(list(.prev_draw = prev_draws), lapply(input_draws, function(x) sort(unique(x))))
  dims <- lengths(id_list)
  grid_n <- prod(as.numeric(dims))

  if (grid_n <= max_pairs) {
    pairs <- do.call(tidyr::expand_grid, id_list)
  } else {
    # sample max_pairs cells of the full cross without building it
    idx0 <- sample.int(grid_n, size = max_pairs) - 1
    pos <- vector("list", length(dims))
    for (k in rev(seq_along(dims))) {
      pos[[k]] <- idx0 %% dims[[k]] + 1
      idx0 <- idx0 %/% dims[[k]]
    }
    pairs <- tibble::as_tibble(stats::setNames(
      purrr::map2(id_list, pos, ~ .x[.y]), names(id_list)))
  }

  pairs %>%
    dplyr::mutate(.draw = dplyr::row_number(), .before = 1)
}

#' make_step_pair_table
#'
#' Convenience wrapper used by the run scripts: returns NULL in index mode, and
#' a pair table in pairwise mode (upstream draws taken from prev_df).
#'
#' @param prev_df the upstream draws table (must have .draw)
#' @param input_list named list: lineage column name = draws tibble (with .draw)
#' @param pairing_settings list from get_config_pairing_settings()
#' @return NULL or a pair table
#' @export
make_step_pair_table <- function(prev_df, input_list, pairing_settings) {
  if (pairing_settings$pairing_mode != "pairwise") return(NULL)
  make_pair_table(unique(prev_df$.draw),
                  lapply(input_list, function(x) unique(x$.draw)),
                  max_pairs = pairing_settings$max_pairs)
}

#' attach_input_draws
#'
#' Internal: add the value column col2 of df2 to df1, by draw index or
#' pairwise. Used by combine_draws() and split_cases_by_age_severity().
#'
#' By draw index: join on every column the two tables share (country and .draw,
#' plus whatever else identifies the row), and stop if the row count changes.
#' Lineage columns that only df2 has are carried over.
#'
#' Pairwise: every row of df1 is expanded to the pairs of pair_table that start
#' from its .draw. .draw becomes the combined id, and a lineage column named
#' in_col records the draw of df2 that was used (the original posterior draw if
#' df2 carries .src_draw, see align_draws_to_reference()). A guard stops the
#' join if the result would have more than max_rows rows.
#'
#' @keywords internal
attach_input_draws <- function(df1, df2, col2, drop_from_keys = character(0),
                               pairing = c("index", "pairwise"),
                               pair_table = NULL, in_col = NULL, max_rows = Inf) {

  pairing <- match.arg(pairing)

  if (pairing == "index") {

    join_cols <- setdiff(intersect(names(df1), names(df2)), c(drop_from_keys, col2))
    extra_lineage <- setdiff(lineage_col_names(df2), names(df1))

    # Only pull the join keys, the one value column and any lineage columns
    # from df2, so df1's own columns are never touched or dropped by the join.
    df2_slim <- df2 %>%
      dplyr::select(dplyr::all_of(join_cols), dplyr::all_of(col2), dplyr::any_of(extra_lineage))

    result <- dplyr::inner_join(df1, df2_slim, by = join_cols)

    if (nrow(result) != nrow(df1)) {
      stop("combine_draws(): row count changed from ", nrow(df1), " to ", nrow(result),
           " after joining on (", paste(join_cols, collapse = ", "), ") -- df2 is not unique on ",
           "those columns, or df2 is missing some of df1's keys (e.g. a country with no draws). ",
           "Check whether df1/df2 have overlapping keys across separate configs (e.g. multiple ",
           "time-period configs for the same country sharing .draw indices).")
    }
    return(result)
  }

  # ---- pairwise ----
  if (is.null(pair_table) || is.null(in_col)) {
    stop("pairwise matching needs pair_table and in_col")
  }
  if (!all(c(".draw", ".prev_draw", in_col) %in% names(pair_table))) {
    stop("pair_table must have .draw, .prev_draw and ", in_col)
  }

  pt <- pair_table %>% dplyr::select(.draw, .prev_draw, .in_draw = dplyr::all_of(in_col))

  # guard on the total row count, before the join is built
  n_rows_per_prev <- df1 %>% dplyr::count(.draw, name = "n_rows")
  n_pairs_per_prev <- pt %>% dplyr::count(.prev_draw, name = "n_pairs")
  expected <- n_rows_per_prev %>%
    dplyr::inner_join(n_pairs_per_prev, by = c(".draw" = ".prev_draw")) %>%
    dplyr::summarise(total = sum(as.numeric(n_rows) * as.numeric(n_pairs))) %>%
    dplyr::pull(total)

  if (expected > max_rows) {
    stop("pairwise matching would create ", format(expected, big.mark = ","), " rows, above ",
         "pairwise_max_rows = ", format(max_rows, big.mark = ","),
         ". Lower pairwise_n_draws or pairwise_max_pairs, or raise pairwise_max_rows.")
  }

  joined <- df1 %>%
    dplyr::rename(.prev_draw = .draw) %>%
    dplyr::inner_join(pt, by = ".prev_draw", relationship = "many-to-many")

  join_keys <- if ("country" %in% names(df2)) c("country", ".in_draw") else ".in_draw"
  df2_slim <- df2 %>%
    dplyr::rename(.in_draw = .draw) %>%
    dplyr::select(dplyr::all_of(join_keys), dplyr::all_of(col2), dplyr::any_of(".src_draw"))

  result <- dplyr::inner_join(joined, df2_slim, by = join_keys)

  if (nrow(result) != expected) {
    stop("pairwise join: expected ", expected, " rows but got ", nrow(result),
         " -- df2 is missing draws for some countries or is not unique on ",
         paste(join_keys, collapse = ", "), ".")
  }

  result[[in_col]] <- if (".src_draw" %in% names(result)) result$.src_draw else result$.in_draw

  result %>%
    dplyr::select(-.prev_draw, -.in_draw, -dplyr::any_of(".src_draw"))
}

#' combine_draws
#'
#' Join two draws tibbles and combine two columns with a binary operator.
#' Covers every scaling step -- call it with different inputs/op rather than
#' writing a separate function for each step.
#'
#' df1 may be at any granularity that includes a .draw column (and a "country"
#' column when df2 is country-level): per-admin-unit draws, several rows per
#' country, not just one row per country/draw. df2 supplies a country-level (or
#' fully global) factor. All of df1's columns (country, .draw, location_period_id,
#' admin_level, period_start, ...) are kept as they are; only the two input value
#' columns are consumed.
#'
#' Pairing:
#'   "index"    (default, as in dev_ca_scaling): df1 and df2 are joined on their
#'              shared columns including .draw, so draw k is combined with draw k.
#'              The join must not change the row count. Also use this to sum two
#'              tables built from the same upstream draws (all_mild + all_severe):
#'              they share .draw and the lineage columns, so they are summed
#'              within the same upstream draw.
#'   "pairwise" df1 draws are paired with df2 draws through pair_table (see
#'              make_pair_table()). The result has a new combined .draw and a
#'              lineage column in_col. max_rows guards the size of the result.
#'
#' @param df1 draws tibble with .draw
#' @param col1 name of the column in df1 to combine
#' @param df2 draws tibble supplying the factor
#' @param col2 name of the column in df2 to combine
#' @param out_col name of the output column
#' @param op binary operator to apply (default `*`)
#' @param pairing "index" or "pairwise"
#' @param pair_table pair table (pairwise only)
#' @param in_col pair table column holding df2's draw id, also the name of the
#' lineage column added (pairwise only)
#' @param max_rows maximum number of result rows (pairwise only)
#'
#' @return df1 with col1/col2 replaced by out_col, all other df1 columns kept
#' (plus the lineage column in pairwise mode)
#' @export
combine_draws <- function(df1, col1, df2, col2, out_col, op = `*`,
                          pairing = c("index", "pairwise"),
                          pair_table = NULL, in_col = NULL, max_rows = Inf) {

  pairing <- match.arg(pairing)

  joined <- attach_input_draws(df1, df2, col2, drop_from_keys = col1,
                               pairing = pairing, pair_table = pair_table,
                               in_col = in_col, max_rows = max_rows)

  joined %>%
    dplyr::mutate(!!out_col := op(!!rlang::sym(col1), !!rlang::sym(col2))) %>%
    dplyr::select(-dplyr::any_of(setdiff(c(col1, col2), out_col)))
}

# Config readers ----------------------------------------------------------------

#' get_config_block_values
#'
#' Read keys of one config block (scaling:, fits:, deaths:) from every config
#' yml in config_dir and check that all configs agree. Missing keys fall back to
#' defaults. Errors, listing the distinct values, if any config disagrees.
#'
#' @param config_dir directory of per-country config ymls
#' @param block name of the block
#' @param keys character vector of keys to read
#' @param defaults named list of defaults for keys missing from a config
#' @return named list with one value per key
#' @export
get_config_block_values <- function(config_dir, block, keys, defaults = list()) {

  # a single config yml is accepted as well as a directory (per-config run in set_parameters.R)
  config_files <- if (file.exists(config_dir) && !dir.exists(config_dir)) config_dir else
    list.files(config_dir, pattern = "\\.ya?ml$", full.names = TRUE)
  if (length(config_files) == 0) stop("No config ymls found in ", config_dir)

  per_config <- purrr::map(config_files, function(f) {
    vals <- yaml::read_yaml(f)[[block]]
    out <- list()
    for (k in keys) {
      v <- vals[[k]]
      if (is.null(v)) v <- defaults[[k]]
      out[k] <- list(v)
    }
    out
  })

  result <- list()
  for (k in keys) {
    distinct_vals <- unique(lapply(per_config, function(x) x[[k]]))
    if (length(distinct_vals) > 1) {
      stop(k, " disagrees across configs in ", config_dir, " -- it is meant to be one value for a ",
           "whole run, but found: ",
           paste(vapply(distinct_vals, function(v) paste(format(v), collapse = ","), character(1)),
                 collapse = " | "))
    }
    result[k] <- list(distinct_vals[[1]])
  }
  result
}

#' get_config_reporting_ratio
#'
#' The proportion of medically-attended sCh that is reported, for the reporting
#' scenario chosen in the config (scaling: reporting_scenario = primary, low or
#' high, resolved to reporting_primary 0.15, reporting_low 0.05 or
#' reporting_high 0.25). One scalar for the whole run, shared by every country.
#' Errors if configs disagree. The function name is kept from dev_ca_scaling;
#' the value is a proportion reported, not a ratio.
#'
#' @param config_dir directory of per-country config ymls
#' @return single numeric scalar, with the scenario name in attr(, "scenario")
#' @export
get_config_reporting_ratio <- function(config_dir) {

  vals <- get_config_block_values(
    config_dir, "scaling",
    c("reporting_scenario", "reporting_primary", "reporting_low", "reporting_high"),
    defaults = list(reporting_scenario = "primary", reporting_primary = 0.15,
                    reporting_low = 0.05, reporting_high = 0.25))

  scenario <- vals$reporting_scenario
  if (!scenario %in% c("primary", "low", "high")) {
    stop("reporting_scenario must be primary, low or high, not '", scenario, "'")
  }

  value <- vals[[paste0("reporting_", scenario)]]
  attr(value, "scenario") <- scenario
  value
}

#' get_config_severity_scalars
#'
#' The proportion of medically-attended sCh that is moderate-to-severe, for
#' under 5 (default 0.122) and 5 and over (default 0.183; Camacho et al. 2018,
#' Yemen). Two global scalars read from the scaling: block, checked for
#' agreement across configs.
#'
#' @param config_dir directory of per-country config ymls
#' @return named list: severity_u5, severity_o5
#' @export
get_config_severity_scalars <- function(config_dir) {
  get_config_block_values(config_dir, "scaling", c("severity_u5", "severity_o5"),
                          defaults = list(severity_u5 = 0.122, severity_o5 = 0.183))
}

#' get_config_pairing_settings
#'
#' Draw matching settings of the scaling chain (steps 01-06 share one set): pairing_mode
#' ("index" = match by draw id, or "pairwise"), and for pairwise mode pairwise_n_draws (each
#' input is thinned to this many draws before the combinations are built; the case draws are
#' not thinned), pairwise_max_pairs and pairwise_max_rows, from scaling:. By draw index no
#' thinning setting is needed: every input is resampled to the number of case draws.
#' The defaults are [TBD] placeholders.
#'
#' @param config_dir directory of per-country config ymls, or a single config yml
#' @return list: pairing_mode ("index" or "pairwise"), n_draws (draws kept per
#' input before pairing, pairwise), max_pairs (cap on combined draws per step), max_rows
#' (guard on rows per table)
#' @export
get_config_pairing_settings <- function(config_dir) {

  keys <- c("pairing_mode", "pairwise_n_draws", "pairwise_max_pairs", "pairwise_max_rows")
  vals <- get_config_block_values(
    config_dir, "scaling", keys,
    defaults = stats::setNames(list("index", 100, 1000, 5e7), keys))

  if (!vals$pairing_mode %in% c("index", "pairwise")) {
    stop("pairing_mode must be index or pairwise, not '", vals$pairing_mode, "'")
  }

  # as.numeric: a yml value such as 5e+07 is read as text
  list(pairing_mode = vals$pairing_mode, n_draws = as.numeric(vals$pairwise_n_draws),
       max_pairs = as.numeric(vals$pairwise_max_pairs), max_rows = as.numeric(vals$pairwise_max_rows))
}

#' get_config_positivity_settings
#'
#' Test-positivity settings of step 04: the test type (culture_pcr, the primary and default, or rdt) and the summary
#' of pbar_c used as the fixed covariate (mean or median) come from the Bayesian models
#' config (positivity: section); the fallback rule for countries without testing data comes
#' from the country configs (scaling: positivity_fallback).
#'
#' @param config_dir directory of per-country config ymls
#' @param models_config path to bayesian_models_config.yml (NULL = defaults)
#' @return list: test_type, covariate_summary, fallback
#' @export
get_config_positivity_settings <- function(config_dir, models_config = NULL) {

  bm <- get_bayesian_models_config(models_config)$positivity
  vals <- get_config_block_values(config_dir, "scaling", "positivity_fallback",
                                  defaults = list(positivity_fallback = "global_with_sigma"))

  if (!vals$positivity_fallback %in% c("global", "global_with_sigma")) {
    stop("positivity_fallback must be global or global_with_sigma")
  }

  list(test_type = bm$test_type, covariate_summary = bm$covariate_summary,
       fallback = vals$positivity_fallback)
}

#' get_config_deaths_settings
#'
#' Settings of steps 05-06: the CFR and facility-proportion model ids come from the Bayesian
#' models config (cfr: and facility: sections); the fallback rules for countries without
#' data come from the country configs (scaling: cfr_fallback, facility_prop_fallback).
#'
#' @param config_dir directory of per-country config ymls
#' @param models_config path to bayesian_models_config.yml (NULL = defaults)
#' @return list: cfr_model_id, facility_model_id, cfr_fallback, facility_prop_fallback
#' @export
get_config_deaths_settings <- function(config_dir, models_config = NULL) {

  bm <- get_bayesian_models_config(models_config)
  vals <- get_config_block_values(
    config_dir, "scaling", c("cfr_fallback", "facility_prop_fallback"),
    defaults = list(cfr_fallback = "new_country", facility_prop_fallback = "region"))

  if (!vals$cfr_fallback %in% c("new_country", "global_mean")) {
    stop("cfr_fallback must be new_country or global_mean")
  }
  if (!vals$facility_prop_fallback %in% c("region", "global")) {
    stop("facility_prop_fallback must be region or global")
  }

  list(cfr_model_id = bm$cfr$model_id, facility_model_id = as.integer(bm$facility$model_id),
       cfr_fallback = vals$cfr_fallback, facility_prop_fallback = vals$facility_prop_fallback)
}

#' make_scenario_suffix
#'
#' File name suffix of a scenario run: the user's suffix (if any) followed by the
#' reporting scenario, so the three scenario runs (primary, low, high) write
#' separate output files.
#'
#' @param suffix user suffix or NULL
#' @param scenario reporting scenario ("primary", "low" or "high")
#' @return character string
#' @export
make_scenario_suffix <- function(suffix, scenario) {
  parts <- c(suffix, scenario)
  paste(parts[!is.na(parts) & nzchar(parts)], collapse = "_")
}

# Step 01 -----------------------------------------------------------------------

#' scale_by_reporting_ratio
#'
#' Step 01. Inflate reported case draws to medically-attended sCh by dividing by
#' the proportion reported (see get_config_reporting_ratio()), one scalar applied
#' to every row, so there is no join. Logic unchanged from dev_ca_scaling; the
#' optional out_col renames the result (med_sCh).
#'
#' @param cases_draws country x .draw (or admin-unit x .draw) tibble of case draws
#' @param value_col name of the column in cases_draws to scale
#' @param reporting_ratio single numeric scalar: proportion of medically-attended sCh reported
#' @param out_col name of the output column (default: value_col, as before)
#'
#' @return cases_draws with value_col divided by reporting_ratio
#' @export
scale_by_reporting_ratio <- function(cases_draws, value_col, reporting_ratio, out_col = value_col) {

  cases_draws %>%
    dplyr::mutate(!!out_col := !!rlang::sym(value_col) / as.numeric(reporting_ratio)) %>%
    dplyr::select(-dplyr::any_of(setdiff(value_col, out_col)))
}

# Step 02 -----------------------------------------------------------------------

#' postprocess_country_p_u5
#'
#' Per-country, per-draw posterior of the proportion of cases under 5, from the
#' fitted case age-distribution model (Model 2:
#' cad_model2_country_random_endemicity_fixed.stan, fit by
#' fit_cholera_age_model.R, saved to scaling_input_dir). Averages a country's own
#' per-observation pbar draws across its rows (with one endemic label per
#' country they are identical). Check that the country mapping matches the
#' lookup files written by the updated fit.
#'
#' @param scaling_input_dir directory containing the saved Model 2 fit,
#' country_lookup.csv, and country_id_vec.csv
#' @param country_lookup tibble with columns country, country_id
#' @param country_id_vec integer vector, length = number of age-model rows,
#' giving each row's country_id
#'
#' @return tibble with country, .draw, p_u5 -- one row per country present in
#' country_lookup, per draw
#' @export
postprocess_country_p_u5 <- function(scaling_input_dir,
                                     country_lookup = readr::read_csv(
                                       file.path(scaling_input_dir, "country_lookup.csv"),
                                       show_col_types = FALSE),
                                     country_id_vec = readr::read_csv(
                                       file.path(scaling_input_dir, "country_id_vec.csv"),
                                       show_col_types = FALSE)$country_id) {

  fit <- readRDS(file.path(scaling_input_dir, AGE_FIT_FILE))
  pbar_mat <- unclass(fit$draws("pbar", format = "matrix"))
  storage.mode(pbar_mat) <- "double"

  country_ids_present <- sort(unique(country_id_vec))

  purrr::map_dfr(country_ids_present, function(cid) {
    cols <- which(country_id_vec == cid)
    draws <- if (length(cols) == 1) pbar_mat[, cols] else rowMeans(pbar_mat[, cols, drop = FALSE])
    tibble::tibble(
      country = country_lookup$country[match(cid, country_lookup$country_id)],
      .draw = seq_along(draws),
      p_u5 = draws
    )
  })
}

#' postprocess_country_p_u5_fallback
#'
#' Fallback per-draw proportion of cases under 5 for countries with no age-split
#' data (absent from country_lookup). Uses Model 2's p_epidemic_posterior =
#' inverse-logit(gamma0) (epidemic = reference class, endemic = 0), no country term.
#' Decided: every country without age data is treated as epidemic, even one that
#' would be labelled endemic. Must stay consistent with how X_c is defined for
#' step 04
#' (see get_country_p_u5_summaries()).
#'
#' @param scaling_input_dir directory containing the saved Model 2 fit
#' @param missing_countries character vector of country codes with no age-split data
#'
#' @return tibble with country, .draw, p_u5 -- one row per missing country, per draw
#' @export
postprocess_country_p_u5_fallback <- function(scaling_input_dir, missing_countries) {

  if (length(missing_countries) == 0) {
    return(tibble::tibble(country = character(0), .draw = integer(0), p_u5 = numeric(0)))
  }

  fit <- readRDS(file.path(scaling_input_dir, AGE_FIT_FILE))
  p_fallback <- as.numeric(unclass(fit$draws("p_epidemic_posterior", format = "matrix")))

  tidyr::expand_grid(country = missing_countries, .draw = seq_along(p_fallback)) %>%
    dplyr::mutate(p_u5 = rep(p_fallback, times = length(missing_countries)))
}

#' get_country_p_u5_summaries
#'
#' One value per country: the posterior mean or median of pbar_c (config option),
#' plus the same summary of the global epidemic-class proportion under 5,
#' inverse-logit(gamma0 (epidemic = reference class, endemic = 0)) = p_epidemic_posterior. Used by the
#' test-positivity fit (fixed covariate X_c and centring value X_global) and by
#' its fallback. Step 02 does not use it: the age split uses the full draws from
#' postprocess_country_p_u5().
#'
#' @param scaling_input_dir directory containing the saved Model 2 fit and lookups
#' @param summary "mean" or "median"
#' @param country_lookup,country_id_vec see postprocess_country_p_u5()
#'
#' @return list: country (tibble country, x_c) and x_global (number)
#' @export
get_country_p_u5_summaries <- function(scaling_input_dir, summary = c("mean", "median"),
                                       country_lookup = readr::read_csv(
                                         file.path(scaling_input_dir, "country_lookup.csv"),
                                         show_col_types = FALSE),
                                       country_id_vec = readr::read_csv(
                                         file.path(scaling_input_dir, "country_id_vec.csv"),
                                         show_col_types = FALSE)$country_id) {

  summary <- match.arg(summary)
  summ <- match.fun(summary)

  p_u5 <- postprocess_country_p_u5(scaling_input_dir, country_lookup, country_id_vec)
  country <- p_u5 %>%
    dplyr::group_by(country) %>%
    dplyr::summarise(x_c = summ(p_u5), .groups = "drop")

  fit <- readRDS(file.path(scaling_input_dir, AGE_FIT_FILE))
  p_epi <- as.numeric(unclass(fit$draws("p_epidemic_posterior", format = "matrix")))

  list(country = country, x_global = summ(p_epi))
}

#' split_cases_by_age_severity
#'
#' Step 02. Splits medically-attended sCh draws by age with p_u5, then each age
#' group into mild and moderate-to-severe. Both age groups use the same p_u5
#' draw (they come from the same joined row). Returns four value columns per row.
#'
#' @param med_cases tibble of med_sCh draws (country, .draw, admin keys, value_col)
#' @param p_u5_draws country x .draw tibble with p_u5
#' @param severity_u5,severity_o5 proportion moderate-to-severe, under 5 / 5 and over
#' @param value_col name of the med_sCh column
#' @param pairing,pair_table,max_rows see combine_draws(); the pair table column
#' for p_u5 is p_u5_draw
#'
#' @return med_cases without value_col, with u5_mild, u5_severe, o5_mild, o5_severe
#' (and p_u5_draw in pairwise mode)
#' @export
split_cases_by_age_severity <- function(med_cases, p_u5_draws, severity_u5, severity_o5,
                                        value_col = "med_sCh",
                                        pairing = c("index", "pairwise"),
                                        pair_table = NULL, max_rows = Inf) {

  pairing <- match.arg(pairing)

  attach_input_draws(med_cases, p_u5_draws, "p_u5", drop_from_keys = value_col,
                     pairing = pairing, pair_table = pair_table,
                     in_col = "p_u5_draw", max_rows = max_rows) %>%
    dplyr::mutate(
      .u5 = !!rlang::sym(value_col) * p_u5,
      .o5 = !!rlang::sym(value_col) * (1 - p_u5),
      u5_mild = .u5 * (1 - severity_u5),
      u5_severe = .u5 * severity_u5,
      o5_mild = .o5 * (1 - severity_o5),
      o5_severe = .o5 * severity_o5
    ) %>%
    dplyr::select(-.u5, -.o5, -p_u5, -dplyr::all_of(value_col))
}

#' aggregate_age_groups
#'
#' Step 02. Sums the age groups into med_mild and med_severe. The four pieces are
#' kept, so they can be saved as intermediates; the totals are identical to the
#' old weighted severe proportion.
#'
#' @param pieces output of split_cases_by_age_severity()
#' @return pieces with med_mild and med_severe added
#' @export
aggregate_age_groups <- function(pieces) {
  pieces %>%
    dplyr::mutate(med_mild = u5_mild + o5_mild,
                  med_severe = u5_severe + o5_severe)
}

# Step 03 -----------------------------------------------------------------------

#' read_careseeking_draws
#'
#' Reads the Wiens et al. (2025) posterior draws of care-seeking for mild and for
#' moderate-to-severe illness from scaling_input_dir. Global posteriors (no
#' country column). Returned unaligned: the run script thins or resamples them
#' with align_draws_to_reference().
#'
#' @param scaling_input_dir directory with the two posterior files
#' @param mild_file,severe_file file names (column x holds the draws)
#' @param value_col column holding the draws
#' @return list: mild and severe, each a tibble with .draw and care_seeking
#' @export
read_careseeking_draws <- function(scaling_input_dir,
                                   mild_file = "prop_sought_general_est.csv",
                                   severe_file = "prop_sought_severe_est.csv",
                                   value_col = "x") {
  read_one <- function(f) {
    readr::read_csv(file.path(scaling_input_dir, f), show_col_types = FALSE) %>%
      dplyr::transmute(.draw = dplyr::row_number(), care_seeking = !!rlang::sym(value_col))
  }
  list(mild = read_one(mild_file), severe = read_one(severe_file))
}

# Step 04 -----------------------------------------------------------------------

#' read_test_positivity_meta
#'
#' Meta file written by fit_test_positivity_model.R: test type, the summary used
#' for the covariate, and X_global.
#' @param scaling_input_dir directory with the fit outputs
#' @param test_type culture_pcr (primary, default) or rdt
#' @return one-row tibble
#' @export
read_test_positivity_meta <- function(scaling_input_dir, test_type) {
  readr::read_csv(file.path(scaling_input_dir, paste0("test_positivity_meta_", test_type, ".csv")),
                  show_col_types = FALSE)
}

#' postprocess_country_test_positivity
#'
#' Step 04 input. Per-country draws of the proportion of suspected cases that are
#' confirmed (mu_bar_c of the beta-binomial test-positivity model), for the chosen
#' test type, from the fit written by fit_test_positivity_model.R.
#'
#' @param scaling_input_dir directory with the fit, lookup and meta files
#' @param test_type culture_pcr (primary, default) or rdt
#' @param covariate_summary if given, checked against the summary the fit used
#'
#' @return tibble with country, .draw, prop_conf -- one row per country in the
#' positivity lookup, per draw
#' @export
postprocess_country_test_positivity <- function(scaling_input_dir, test_type = "culture_pcr",
                                                 covariate_summary = NULL) {

  meta <- read_test_positivity_meta(scaling_input_dir, test_type)
  if (!is.null(covariate_summary) && meta$covariate_summary != covariate_summary) {
    stop("The positivity fit used the ", meta$covariate_summary, " of pbar_c as covariate but the config ",
         "asks for the ", covariate_summary, ". Refit with fit_all_scaling_models.R or change the config.")
  }

  fit <- readRDS(file.path(scaling_input_dir, paste0("fit_test_positivity_bb_", test_type, ".rds")))
  lookup <- readr::read_csv(file.path(scaling_input_dir,
                                      paste0("test_positivity_country_lookup_", test_type, ".csv")),
                            show_col_types = FALSE)

  mu <- unclass(fit$draws("mu", format = "matrix"))
  storage.mode(mu) <- "double"
  if (ncol(mu) != nrow(lookup)) {
    stop("mu has ", ncol(mu), " columns but the positivity lookup has ", nrow(lookup), " countries")
  }

  purrr::map_dfr(seq_len(ncol(mu)), function(j) {
    tibble::tibble(country = lookup$country[lookup$country_id == j],
                   .draw = seq_len(nrow(mu)), prop_conf = mu[, j])
  })
}

#' postprocess_country_test_positivity_fallback
#'
#' Draws for countries with no testing data (not in the positivity lookup): the
#' covariate-adjusted global level without a country effect,
#' inverse-logit(theta0 + beta * (X_c - X_global)). X_c is the summary of the
#' country's pbar_c draws if it has age data, and X_global otherwise (the same
#' epidemic-class rule as postprocess_country_p_u5_fallback()).
#' [TBD: rule to be confirmed] fallback = "global_with_sigma" adds a new
#' country effect theta ~ N(0, sigma) per draw.
#'
#' @param scaling_input_dir directory with the fit, meta and age-model files
#' @param missing_countries character vector of countries with no testing data
#' @param test_type culture_pcr (primary, default) or rdt
#' @param fallback "global" or "global_with_sigma"
#'
#' @return tibble with country, .draw, prop_conf
#' @export
postprocess_country_test_positivity_fallback <- function(scaling_input_dir, missing_countries,
                                                          test_type = "culture_pcr",
                                                          fallback = c("global_with_sigma", "global")) {

  fallback <- match.arg(fallback)

  if (length(missing_countries) == 0) {
    return(tibble::tibble(country = character(0), .draw = integer(0), prop_conf = numeric(0)))
  }

  meta <- read_test_positivity_meta(scaling_input_dir, test_type)
  summaries <- get_country_p_u5_summaries(scaling_input_dir, summary = meta$covariate_summary)
  x_c <- summaries$country$x_c[match(missing_countries, summaries$country$country)]
  x_c[is.na(x_c)] <- meta$x_global

  fit <- readRDS(file.path(scaling_input_dir, paste0("fit_test_positivity_bb_", test_type, ".rds")))
  theta0 <- as.numeric(unclass(fit$draws("theta0", format = "matrix")))
  beta <- as.numeric(unclass(fit$draws("beta", format = "matrix")))
  sigma <- as.numeric(unclass(fit$draws("sigma", format = "matrix")))
  n <- length(theta0)

  purrr::map_dfr(seq_along(missing_countries), function(i) {
    eta <- theta0 + beta * (x_c[i] - meta$x_global)
    if (fallback == "global_with_sigma") eta <- eta + stats::rnorm(n, 0, sigma)
    tibble::tibble(country = missing_countries[i], .draw = seq_len(n), prop_conf = stats::plogis(eta))
  })
}

# Deaths functions (steps 05-06 of the single scaling chain) -----------------------
# Cases to total deaths, continuing from the med_severe draws of step 02 in the same run:
#   05  facility_deaths  = med_severe x CFR_c            (CFR: Model E, p_j)
#   06  total_deaths     = facility_deaths / mu_bar_c    (facility proportion: model 5)
#       community_deaths = total_deaths - facility_deaths
# Draw matching (combine_draws(), make_pair_table()) is shared with steps 01-04 and
# is defined above. The model fits are run once by fit_all_scaling_models.R;
# the functions below read their saved outputs.
#
# File names written by the fit scripts and read below (scaling_input_dir):
#   cfr_p_j_draws.rds, cfr_country_lookup.csv, cfr_meta.csv, fit_cfr_model_e.rds
#   fit_facility_to_total_deaths_m<id>.rds, facility_country_lookup.csv,
#   facility_region_lookup.csv

# Step 05: CFR ------------------------------------------------------------------

#' postprocess_country_cfr
#'
#' Step 05 input. Per-country draws of p_j, the underlying country CFR (not the
#' predicted annual CFR cfr_pred_j), from the Model E fit written by
#' fit_facility_cfr_model.R. The draws are read from cfr_p_j_draws.rds, one
#' column per ISO code.
#'
#' @param scaling_input_dir directory with the fit outputs
#' @param model_id CFR model id the config expects (checked against cfr_meta.csv)
#' @return tibble with country, .draw, cfr
#' @export
postprocess_country_cfr <- function(scaling_input_dir, model_id = "E") {

  meta <- readr::read_csv(file.path(scaling_input_dir, "cfr_meta.csv"), show_col_types = FALSE)
  if (toupper(meta$model_id) != toupper(model_id)) {
    stop("The saved CFR fit is model ", meta$model_id, " but the config asks for model ", model_id)
  }

  p_j <- readRDS(file.path(scaling_input_dir, "cfr_p_j_draws.rds"))
  if (is.null(colnames(p_j))) stop("cfr_p_j_draws.rds must have one named column (ISO code) per country")

  purrr::map_dfr(colnames(p_j), function(iso) {
    tibble::tibble(country = iso, .draw = seq_len(nrow(p_j)), cfr = as.numeric(p_j[, iso]))
  })
}

#' postprocess_country_cfr_fallback
#'
#' Draws for countries without WHO CFR data. [TBD: rule to be decided]
#' Implemented options (config deaths: cfr_fallback):
#'   "new_country": a new country drawn from the Model E population,
#'                  inverse-logit(mu_p + sigma_u * z), z ~ N(0, 1) per draw
#'   "global_mean": the population mean without a country effect, inverse-logit(mu_p)
#'
#' @param scaling_input_dir directory with the Model E fit
#' @param missing_countries character vector of countries without WHO CFR data
#' @param fallback "new_country" or "global_mean"
#' @return tibble with country, .draw, cfr
#' @export
postprocess_country_cfr_fallback <- function(scaling_input_dir, missing_countries,
                                             fallback = c("new_country", "global_mean")) {

  fallback <- match.arg(fallback)

  if (length(missing_countries) == 0) {
    return(tibble::tibble(country = character(0), .draw = integer(0), cfr = numeric(0)))
  }

  fit <- readRDS(file.path(scaling_input_dir, "fit_cfr_model_e.rds"))
  mu_p <- as.numeric(unclass(fit$draws("theta", format = "matrix")))
  sigma_u <- as.numeric(unclass(fit$draws("sigma_u", format = "matrix")))
  n <- length(mu_p)

  purrr::map_dfr(missing_countries, function(cty) {
    eta <- if (fallback == "new_country") mu_p + sigma_u * stats::rnorm(n) else mu_p
    tibble::tibble(country = cty, .draw = seq_len(n), cfr = stats::plogis(eta))
  })
}

# Step 06: facility proportion --------------------------------------------------

#' prepare_facility_to_total_data
#'
#' Reads the facility_to_total_ratio records of GB_scale_factors.xlsx and builds
#' the data of model 5 (07_facility_to_total_deaths_m5_region_baseline.stan):
#' y = facility deaths (numerator), n = total deaths (denominator), one row per
#' record, with country and region indices. Drops rows with no numerator and
#' composite rows already covered by other rows. Record exclusions (the Peru
#' outlier 3063, the Haiti subnational records 3049-3059) are read from a file,
#' not hard-coded.
#'
#' @param xlsx_path path to GB_scale_factors.xlsx
#' @param exclusions_csv csv with a record_id column (and optionally reason);
#' NULL = no exclusions
#' @param sheet sheet holding the records
#' @return list: obs (kept records), excluded (dropped records), stan_data,
#' country_lookup (country, country_id, region, region_id), region_lookup (region, region_id)
#' @export
prepare_facility_to_total_data <- function(xlsx_path, exclusions_csv = NULL,
                                           sheet = "parameter_extraction") {

  excluded_ids <- integer(0)
  if (!is.null(exclusions_csv)) {
    if (!file.exists(exclusions_csv)) stop("Record exclusions file not found: ", exclusions_csv)
    excluded_ids <- readr::read_csv(exclusions_csv, show_col_types = FALSE)$record_id
  }

  raw <- readxl::read_excel(xlsx_path, sheet = sheet, col_types = "text") %>%
    dplyr::filter(param_name == "facility_to_total_ratio") %>%
    dplyr::mutate(
      record_id = as.integer(record_id),
      country = country_iso,
      record_type = dplyr::recode(value_type, ratio = "ratio", percentage = "percent"),
      y = suppressWarnings(as.numeric(numerator)),
      n = suppressWarnings(as.numeric(denominator)),
      location = dplyr::coalesce(location_name, "national"),
      region_who = who_region
    ) %>%
    dplyr::filter(!record_id %in% excluded_ids)

  # composite rows (e.g. a composite of several locations) are the sum of other
  # rows that are also in the data -> drop them
  comp <- stringr::str_detect(raw$admin_level, "composite")
  raw$drop_composite <- vapply(seq_len(nrow(raw)), function(i) {
    if (is.na(comp[i]) || !comp[i]) return(FALSE)
    parts <- stringr::str_split(raw$location[i], stringr::fixed("|"))[[1]]
    others <- raw$location[raw$country_iso == raw$country_iso[i] & !(comp %in% TRUE)]
    all(parts %in% others)
  }, logical(1))

  dat <- raw %>%
    dplyr::mutate(reason = dplyr::case_when(
      is.na(y) ~ "no numerator",
      drop_composite ~ "composite of rows already included",
      TRUE ~ NA_character_))

  excluded <- dplyr::filter(dat, !is.na(reason))

  obs <- dat %>%
    dplyr::filter(is.na(reason)) %>%
    dplyr::mutate(country = factor(country), c_id = as.integer(country),
                  region = factor(region_who), r_id = as.integer(region))

  country_lookup <- obs %>%
    dplyr::distinct(country, c_id, region, r_id) %>%
    dplyr::arrange(c_id) %>%
    dplyr::transmute(country = as.character(country), country_id = c_id,
                     region = as.character(region), region_id = r_id)

  if (anyDuplicated(country_lookup$country_id)) {
    stop("each country must belong to exactly one WHO region")
  }
  stopifnot(all(obs$y <= obs$n), all(obs$n > 0))

  region_lookup <- country_lookup %>%
    dplyr::distinct(region, region_id) %>%
    dplyr::arrange(region_id)

  stan_data <- list(N = nrow(obs), C = nlevels(obs$country), country = obs$c_id,
                    n = as.integer(obs$n), y = as.integer(obs$y), x = rep(0L, nrow(obs)),
                    R = nlevels(obs$region), region = country_lookup$region_id)

  list(obs = obs, excluded = excluded, stan_data = stan_data,
       country_lookup = country_lookup, region_lookup = region_lookup)
}

#' postprocess_country_facility_prop
#'
#' Step 06 input. Per-country draws of mu_bar, the country mean proportion of
#' deaths that occur in a facility, from the model 5 fit written by
#' fit_facility_to_total_deaths_model.R.
#'
#' @param scaling_input_dir directory with the fit and lookup files
#' @param model_id facility model id (5 = base + region)
#' @return tibble with country, .draw, facility_prop
#' @export
postprocess_country_facility_prop <- function(scaling_input_dir, model_id = 5) {

  fit <- readRDS(file.path(scaling_input_dir,
                           paste0("fit_facility_to_total_deaths_m", model_id, ".rds")))
  lookup <- readr::read_csv(file.path(scaling_input_dir, "facility_country_lookup.csv"),
                            show_col_types = FALSE)

  mu <- unclass(fit$draws("mu_bar", format = "matrix"))
  storage.mode(mu) <- "double"
  if (ncol(mu) != nrow(lookup)) {
    stop("mu_bar has ", ncol(mu), " columns but facility_country_lookup.csv has ", nrow(lookup), " countries")
  }

  purrr::map_dfr(seq_len(ncol(mu)), function(j) {
    tibble::tibble(country = lookup$country[lookup$country_id == j],
                   .draw = seq_len(nrow(mu)), facility_prop = mu[, j])
  })
}

#' postprocess_country_facility_prop_fallback
#'
#' Draws for countries with no facility-proportion records. The Stan file outputs
#' mu_bar only for countries in the data, so a new-country draw is computed here
#' from the alpha, sigma_u and region (v) posterior draws:
#'   region = the country's WHO region if it is among the regions of the data:
#'            inverse-logit(alpha + v[r] + sigma_u * z)
#'   otherwise (or fallback = "global"): a new region as well,
#'            inverse-logit(alpha + sigma_v * z_r + sigma_u * z)
#' [TBD, open question 3: model 5 needs a region for a new country, so the
#' fallback uses the WHO region effect.]
#'
#' @param scaling_input_dir directory with the fit and lookup files
#' @param missing_countries character vector of countries with no records
#' @param country_region tibble with country (ISO code) and region (WHO region
#' name, as spelled in facility_region_lookup.csv); NULL = every country uses a
#' new region
#' @param model_id facility model id
#' @param fallback "region" or "global"
#' @return tibble with country, .draw, facility_prop
#' @export
postprocess_country_facility_prop_fallback <- function(scaling_input_dir, missing_countries,
                                                       country_region = NULL, model_id = 5,
                                                       fallback = c("region", "global")) {

  fallback <- match.arg(fallback)

  if (length(missing_countries) == 0) {
    return(tibble::tibble(country = character(0), .draw = integer(0), facility_prop = numeric(0)))
  }

  fit <- readRDS(file.path(scaling_input_dir,
                           paste0("fit_facility_to_total_deaths_m", model_id, ".rds")))
  region_lookup <- readr::read_csv(file.path(scaling_input_dir, "facility_region_lookup.csv"),
                                   show_col_types = FALSE)

  alpha <- as.numeric(unclass(fit$draws("alpha", format = "matrix")))
  sigma_u <- as.numeric(unclass(fit$draws("sigma_u", format = "matrix")))
  sigma_v <- as.numeric(unclass(fit$draws("sigma_v", format = "matrix")))
  v <- unclass(fit$draws("v", format = "matrix"))
  storage.mode(v) <- "double"
  n <- length(alpha)

  purrr::map_dfr(missing_countries, function(cty) {
    reg <- if (fallback == "region" && !is.null(country_region)) {
      country_region$region[match(cty, country_region$country)]
    } else {
      NA_character_
    }
    r_id <- region_lookup$region_id[match(reg, region_lookup$region)]

    if (is.na(r_id)) {
      if (fallback == "region") {
        warning("No WHO region found among the facility-proportion regions for ", cty,
                " -- using a new region effect")
      }
      region_effect <- sigma_v * stats::rnorm(n)
    } else {
      region_effect <- v[, r_id]
    }

    tibble::tibble(country = cty, .draw = seq_len(n),
                   facility_prop = stats::plogis(alpha + region_effect + sigma_u * stats::rnorm(n)))
  })
}

# Output ------------------------------------------------------------------------

#' summarise_deaths
#'
#' Summaries across draws (mean and 95% interval) of facility, community and
#' total deaths. By default the draws are first summed over the admin units of
#' each (country, admin level, period), so the interval is for the total; with
#' by_unit = TRUE each admin unit is summarised on its own.
#'
#' @param deaths_df tibble with the death columns, .draw and the key columns
#' @param value_cols death columns to summarise
#' @param by_unit if TRUE keep location_period_id
#' @return long tibble: key columns, quantity, mean, q025, q975
#' @export
summarise_deaths <- function(deaths_df,
                             value_cols = c("facility_deaths", "community_deaths", "total_deaths"),
                             by_unit = FALSE) {

  value_cols <- intersect(value_cols, names(deaths_df))
  keys <- c("country", "admin_level", if (by_unit) "location_period_id",
            intersect(c("period_start", "period_end"), names(deaths_df)))

  deaths_df %>%
    dplyr::group_by(dplyr::across(dplyr::all_of(c(keys, ".draw")))) %>%
    dplyr::summarise(dplyr::across(dplyr::all_of(value_cols), ~ sum(.x, na.rm = TRUE)), .groups = "drop") %>%
    tidyr::pivot_longer(dplyr::all_of(value_cols), names_to = "quantity", values_to = "value") %>%
    dplyr::group_by(dplyr::across(dplyr::all_of(c(keys, "quantity")))) %>%
    dplyr::summarise(mean = mean(value), median = stats::median(value), q025 = stats::quantile(value, 0.025),
                     q975 = stats::quantile(value, 0.975), .groups = "drop")
}
