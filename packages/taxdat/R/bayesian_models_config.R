#' @title Get Bayesian models config
#' @description Reads the separate config that controls the four Bayesian model fits of the
#' scaling pipeline (age model, test positivity, facility CFR, facility-to-total proportion)
#' and fills in defaults, the same way get_scaling_parameters() does for the country configs.
#' This file is NOT one of the per-country configs: keep it outside the config directory
#' that run_all() loops over (default location: scaling_models_config_path()).
#'
#' Sections: paths (input_dir, output_dir, stan_dir; default <scaling_input_root()>/data,
#' <scaling_input_root()>/fits and ./Analysis/Stan/), force_refit, sampler (settings shared by
#' all fits), and one section each for age, positivity, cfr and facility. Each model section
#' has fit (TRUE/FALSE) and may carry its own sampler: overrides. If path is NULL or the file
#' does not exist, the defaults are returned.
#'
#' @param path path to bayesian_models_config.yml (or NULL for defaults)
#' @return nested list with defaults filled in and validated
#' @export
get_bayesian_models_config <- function(path = NULL) {

  defaults <- list(
    paths = list(
      input_dir = file.path(scaling_input_root(), "data"),
      output_dir = file.path(scaling_input_root(), "fits"),
      stan_dir = "./Analysis/Stan/"),
    force_refit = FALSE,
    sampler = list(chains = 4, parallel_chains = 4, iter_warmup = 1000,
                   iter_sampling = 1000, adapt_delta = 0.95, seed = 123),
    age = list(
      fit = TRUE, year_from = 2021, year_to = 2024,
      age_csv_path = NULL, totals_csv_path = NULL, no_split_csv_path = NULL,
      sampler = list()),
    positivity = list(
      fit = TRUE, test_type = "culture_pcr", covariate_summary = "mean",
      year_from = 2021, year_to = 2024, tp_rows = "keep", tp_min_n = 100,
      countries_csv = NULL, sampler = list()),
    cfr = list(fit = TRUE, model_id = "E", year_from = 2021, year_to = 2024, sampler = list()),
    facility = list(fit = TRUE, model_id = 5, sampler = list())
  )

  user <- list()
  if (!is.null(path)) {
    if (file.exists(path)) {
      user <- yaml::read_yaml(path)
      if (is.null(user)) user <- list()
    } else {
      message("Bayesian models config ", path, " not found -- using the defaults")
    }
  }

  unknown <- setdiff(names(user), names(defaults))
  if (length(unknown) > 0) stop("Unknown section(s) in ", path, ": ", paste(unknown, collapse = ", "))
  for (sec in intersect(names(user), c("paths", "sampler", "age", "positivity", "cfr", "facility"))) {
    bad <- setdiff(names(user[[sec]]), names(defaults[[sec]]))
    if (length(bad) > 0) stop("Unknown key(s) in section ", sec, " of ", path, ": ", paste(bad, collapse = ", "))
  }

  # modifyList keeps NULL defaults out, so add them back as NULL entries after merging
  cfg <- utils::modifyList(defaults, user)
  for (sec in c("age", "positivity")) {
    for (k in names(defaults[[sec]])) if (is.null(cfg[[sec]][[k]])) cfg[[sec]][k] <- list(NULL)
  }

  if (!cfg$positivity$test_type %in% c("culture_pcr", "rdt")) {
    stop("positivity: test_type must be culture_pcr or rdt")
  }
  if (!cfg$positivity$covariate_summary %in% c("mean", "median")) {
    stop("positivity: covariate_summary must be mean or median")
  }
  if (!identical(as.character(cfg$cfr$model_id), "E")) stop("cfr: only model_id E is implemented")
  if (!identical(as.integer(cfg$facility$model_id), 5L)) stop("facility: only model_id 5 is implemented")
  for (sec in c("age", "positivity", "cfr", "facility")) {
    if (!is.logical(cfg[[sec]]$fit)) stop(sec, ": fit must be true or false")
  }
  if (!is.logical(cfg$force_refit)) stop("force_refit must be true or false")
  for (sec in c("age", "positivity", "cfr")) {
    if (cfg[[sec]]$year_from > cfg[[sec]]$year_to) stop(sec, ": year_from is after year_to")
  }

  cfg
}

#' @title Folder of the scaling inputs
#' @description The folder that holds data/ (raw data: care-seeking draws, age data, positivity,
#' WHO CFR, facility records) and fits/ (the four Bayesian model fits and their lookup files).
#' Set by the environment variable CHOLERA_SCALING_INPUT_DIR (on Baobab, hpc/unige/env.sh points
#' it to the team share); otherwise <cholera_directory>/Analysis/scaling_inputs.
#' @param cholera_directory repository root
#' @return path
#' @export
scaling_input_root <- function(cholera_directory = ".") {
  root <- Sys.getenv("CHOLERA_SCALING_INPUT_DIR", "")
  if (root == "") root <- file.path(cholera_directory, "Analysis", "scaling_inputs")
  root
}

#' @title Path of the Bayesian models config
#' @description Set by the environment variable CHOLERA_SCALING_CONFIG; otherwise
#' <cholera_directory>/Analysis/configs/scaling/bayesian_models_config.yml. If the file does not
#' exist, get_bayesian_models_config() uses its defaults. Written by
#' Analysis/R/write_bayesian_models_config.R.
#' @param cholera_directory repository root
#' @return path
#' @export
scaling_models_config_path <- function(cholera_directory = ".") {
  p <- Sys.getenv("CHOLERA_SCALING_CONFIG", "")
  if (p == "") p <- file.path(cholera_directory, "Analysis", "configs", "scaling", "bayesian_models_config.yml")
  p
}

#' @title Record of the Bayesian model fits used by a scaling run
#' @description One row per fit: the fit file, its date (file modification time) and the
#' fingerprint saved in fit_signatures.rds by fit_all_scaling_models.R (NA if missing).
#' @param fits_dir folder with the fits
#' @param test_type positivity test type (culture_pcr or rdt)
#' @return tibble: model, fit_file, fitted_at, signature
#' @export
get_scaling_fit_record <- function(fits_dir, test_type = "culture_pcr") {
  fit_files <- c(age = "fit_cad_model2_country_random_endemicity_fixed.rds",
                 positivity = paste0("fit_test_positivity_bb_", test_type, ".rds"),
                 cfr = "fit_cfr_model_e.rds",
                 facility = "fit_facility_to_total_deaths_m5.rds")
  sig_file <- file.path(fits_dir, "fit_signatures.rds")
  sigs <- if (file.exists(sig_file)) readRDS(sig_file) else list()
  paths <- file.path(fits_dir, fit_files)
  tibble::tibble(
    model = names(fit_files),
    fit_file = normalizePath(paths, mustWork = FALSE),
    fitted_at = ifelse(file.exists(paths), format(file.mtime(paths), "%Y-%m-%d %H:%M:%S"), NA_character_),
    signature = vapply(names(fit_files), function(m) if (is.null(sigs[[m]])) NA_character_ else sigs[[m]],
                       character(1), USE.NAMES = FALSE))
}

#' @title Apply the Bayesian models config to a fit script's options
#' @description Used by the four fit scripts: copies the paths, the sampler settings (shared
#' settings first, then the section's own overrides) and the section's other keys into the
#' optparse list `opt`, so the same variable names are used downstream whether a value came from
#' the command line or from the config. A key in the config replaces the command-line default.
#' @param opt the parsed optparse list
#' @param section one of "age", "positivity", "cfr", "facility"
#' @param path path to bayesian_models_config.yml (NULL = defaults)
#' @return opt with the config values applied, and opt$models_config_list holding the full config
#' @export
apply_models_config <- function(opt, section, path = NULL) {

  cfg <- get_bayesian_models_config(path)
  sec <- cfg[[section]]

  opt$input_dir <- cfg$paths$input_dir
  opt$scaling_input_dir <- cfg$paths$output_dir
  opt$stan_dir <- cfg$paths$stan_dir

  sampler <- utils::modifyList(cfg$sampler, sec$sampler)
  for (k in names(sampler)) opt[[k]] <- sampler[[k]]

  for (k in setdiff(names(sec), c("fit", "sampler"))) {
    if (!is.null(sec[[k]])) opt[[k]] <- sec[[k]]
  }
  opt$models_config_list <- cfg
  opt
}
