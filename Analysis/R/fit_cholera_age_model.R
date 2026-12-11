# fit_cholera_age_model.R
#
# Standalone, non-interactive fit of the case age-distribution model used by
# the case scaling (run_scaling.R (step 7 of set_parameters.R), step 02). Extracted
# from cholera_age_model_fits.qmd, which fits and compares eight model
# variants for exploration -- this script fits only the one that was kept,
# cad_model2_country_random_endemicity_fixed.stan ("Country (random) +
# Endemicity (fixed)"), and writes exactly what the pipeline needs into
# scaling_input_dir:
#   - fit_cad_model2_country_random_endemicity_fixed.rds  (the saved fit; all
#     draws of pbar and gamma0 are kept -- the step 04 summaries are computed
#     from them)
#   - country_lookup.csv     (country, region, country_id, endemic, region_id)
#   - country_id_vec.csv     (country_id per age-model row, for averaging
#                             a country's own draws across its years)
#
# Data: WHO annual under-5 / 5+ cases, 2021-2024. The endemic flag is one label
# per country (cases reported in 3+ of the modelling years).
#
# Run this first (fit_all_scaling_models.R does so), any time the underlying age
# data or model changes. Not part of run_all()'s per-country-config loop -- this
# is a single global model, fit once, not per country.

library(dplyr)
library(tidyr)
library(readr)
library(cmdstanr)
library(optparse)
library(countrycode)

`%||%` <- function(a, b) if (is.null(a)) b else a

opt_list <- list(
  make_option(c("-a", "--age_csv_path"), type = "character",
              default = NULL,
              help = "Country-year age-split case counts (default: input_dir/cholera_age_data.csv)"),
  make_option(c("-t", "--totals_csv_path"), type = "character",
              default = NULL,
              help = "Table 1 totals (default: input_dir/cholera_totals.csv)"),
  make_option(c("-n", "--no_split_csv_path"), type = "character", default = NULL,
              help = "Optional country-years with cases but no age split (country, year)"),
  make_option(c("--year_from"), type = "integer", default = 2021,
              help = "First modelling year"),
  make_option(c("--year_to"), type = "integer", default = 2024,
              help = "Last modelling year"),
  make_option(c("-s", "--stan_dir"), type = "character",
              default = "./Analysis/Stan/", help = "Directory containing the .stan model files"),
  make_option(c("-o", "--scaling_input_dir"), type = "character",
              default = "./Analysis/scaling_input/",
              help = "Output directory (shared with run_scaling.R (step 7 of set_parameters.R))"),
  make_option(c("-g", "--models_config"), type = "character",
              default = "./scaling_test/bayesian_models_config.yml",
              help = "bayesian_models_config.yml: paths, sampler and age settings (defaults used if the file is missing)"),
  make_option(c("-r", "--refit"), type = "logical", default = FALSE,
              help = "Re-fit even if a cached fit .rds already exists"),
  make_option(c("--chains"), type = "integer", default = 4),
  make_option(c("--parallel_chains"), type = "integer", default = 4),
  make_option(c("--iter_warmup"), type = "integer", default = 1000),
  make_option(c("--iter_sampling"), type = "integer", default = 1000),
  make_option(c("--adapt_delta"), type = "numeric", default = 0.95),
  make_option(c("--seed"), type = "integer", default = 123)
)
opt <- parse_args(OptionParser(option_list = opt_list))

# Paths, sampler settings, years and csv paths come from the Bayesian models config (age:
# section); a value there replaces the command-line default
opt <- taxdat::apply_models_config(opt, "age", opt$models_config)
opt$age_csv_path <- opt$age_csv_path %||% file.path(opt$input_dir, "cholera_age_data.csv")
opt$totals_csv_path <- opt$totals_csv_path %||% file.path(opt$input_dir, "cholera_totals.csv")

if (!dir.exists(opt$scaling_input_dir)) {
  dir.create(opt$scaling_input_dir, recursive = TRUE)
}

model_name <- "cad_model2_country_random_endemicity_fixed"
stan_file <- file.path(opt$stan_dir, paste0(model_name, ".stan"))
fit_rds_path <- file.path(opt$scaling_input_dir, paste0("fit_", model_name, ".rds"))

if (!file.exists(stan_file)) {
  stop("Stan file not found: ", stan_file)
}

# Data ------------------------------------------------------------------

if (!file.exists(opt$age_csv_path)) {
  stop(
    "`", opt$age_csv_path, "` was not found. Render cholera_age_distribution.qmd ",
    "first (it writes this file as part of the \"Run the scraper if needed\" step)."
  )
}

#' to_iso3
#' Convert a country-name column to ISO3, reporting (not silently dropping)
#' anything that fails to match -- every downstream join in this pipeline
#' (severity, p_u5, case draws in run_scaling.R (step 7 of set_parameters.R)) keys on
#' ISO3 codes like "BDI" (from get_country_from_string() on genquant
#' filenames), not full country names, so an unconverted "Burundi" would
#' never match and would silently fall through to the no-data fallback
#' regardless of how much real age-split data actually exists for it.
#'
#' custom_match resolves a handful of official/UN-style names that
#' commonly fail default dictionary matching -- explicit rather than left
#' to automatic fuzzy matching, since a WRONG silent match (e.g. a fuzzy
#' matcher once mapped "Niger" to Nigeria's code during testing of this
#' function) is far more dangerous than a flagged non-match: it produces no
#' warning at all and silently misattributes one country's data to another.
to_iso3 <- function(country_raw, source_label) {

  custom_match <- c(
    "C\u00f4te d\u2019Ivoire" = "CIV", "C\u00f4te d'Ivoire" = "CIV",
    "Democratic Republic of the Congo" = "COD",
    "Congo" = "COG", "Republic of the Congo" = "COG",
    "Iran (Islamic Republic of)" = "IRN", "Iran" = "IRN",
    "Tanzania (United Republic of)" = "TZA", "United Republic of Tanzania" = "TZA",
    "Republic of Korea" = "KOR"
  )

  iso3 <- countrycode::countrycode(country_raw, origin = "country.name",
                                    destination = "iso3c", warn = FALSE,
                                    custom_match = custom_match)

  unmatched <- unique(country_raw[is.na(iso3)])
  if (length(unmatched) > 0) {
    warning(
      length(unmatched), " distinct value(s) in ", source_label,
      " could not be matched to an ISO3 country code and will be dropped: ",
      paste(unmatched, collapse = ", "),
      " -- check for numeric country codes, merged/concatenated fields, ",
      "or non-standard names that need a custom_match entry in to_iso3()."
    )
  }

  mapping_check <- tibble::tibble(raw = country_raw, iso3 = iso3) %>%
    dplyr::distinct() %>%
    dplyr::arrange(raw)
  message("Country name -> ISO3 mapping used for ", source_label,
          " -- VERIFY THIS BY EYE, especially similarly-named/spelled countries",
          " (e.g. confirm Niger is not mapped to Nigeria's code):")
  print(mapping_check, n = Inf)

  iso3
}

cholera_age <- read_csv(
  opt$age_csv_path,
  col_types = cols(
    year = col_integer(), region = col_character(), country = col_character(),
    cases_le5 = col_integer(), cases_gt5 = col_integer(), .default = col_guess()
  )
) %>%
  mutate(country = to_iso3(country, opt$age_csv_path)) %>%
  filter(!is.na(country)) %>%
  mutate(n_known_age = cases_le5 + cases_gt5) %>%
  filter(n_known_age > 0)

message(dplyr::n_distinct(cholera_age$country), " distinct countries in ", opt$age_csv_path,
        " after ISO3 conversion: ", paste(sort(unique(cholera_age$country)), collapse = ", "))

# Endemicity classification (one label per country) ---------------------
# A country is endemic (1) if it reported cases in 3 or more of the modelling
# years (year_from-year_to, default 2021-2024), else epidemic (0). The label is
# per country, not per country-year, so every row of a country gets the same
# flag and the Stan files need no change. A country-year counts as "reported"
# if it appears in (a) the age-split data, (b) the Table 1 totals file, or
# (c) the optional list of country-years with cases but no age split.

model_years <- opt$year_from:opt$year_to

cholera_age <- cholera_age %>% filter(year %in% model_years)

presence_age_split <- cholera_age %>%
  distinct(country, year) %>%
  transmute(country, year)

read_presence <- function(path, label) {
  if (is.null(path) || is.na(path) || !nzchar(path) || !file.exists(path)) {
    warning("`", path, "` (", label, ") not found -- not used for the endemic flag.")
    return(tibble(country = character(0), year = integer(0)))
  }
  read_csv(path, col_types = cols(year = col_integer(), country = col_character(),
                                  .default = col_guess())) %>%
    mutate(country = to_iso3(country, path)) %>%
    filter(!is.na(country), year %in% model_years) %>%
    { if ("total_cases" %in% names(.)) filter(., is.na(total_cases) | total_cases > 0) else . } %>%
    distinct(country, year)
}

presence_totals <- read_presence(opt$totals_csv_path, "Table 1 totals")
presence_no_split <- read_presence(opt$no_split_csv_path, "country-years with no age split")

presence_history <- bind_rows(presence_age_split, presence_totals, presence_no_split) %>%
  distinct(country, year)

countries_with_data <- sort(unique(cholera_age$country))

endemicity <- tibble(country = countries_with_data) %>%
  left_join(count(presence_history, country, name = "n_years_reported"), by = "country") %>%
  mutate(n_years_reported = coalesce(n_years_reported, 0L),
         endemic = as.integer(n_years_reported >= 3))

message("Endemic countries (reported in 3+ of ", min(model_years), "-", max(model_years), "): ",
        sum(endemicity$endemic), " of ", nrow(endemicity))

# Country / region indices ------------------------------------------------

model_data <- cholera_age %>%
  left_join(endemicity, by = "country")

country_lookup <- model_data %>%
  count(country, region) %>%
  group_by(country) %>%
  slice_max(n, n = 1, with_ties = FALSE) %>%
  ungroup() %>%
  arrange(country) %>%
  mutate(country_id = row_number()) %>%
  left_join(endemicity %>% select(country, endemic), by = "country") %>%
  select(country, region, country_id, endemic)

region_lookup <- country_lookup %>%
  distinct(region) %>%
  arrange(region) %>%
  mutate(region_id = row_number())

country_lookup <- country_lookup %>% left_join(region_lookup, by = "region")

model_data <- model_data %>%
  left_join(country_lookup %>% select(country, country_id), by = "country")

C <- nrow(country_lookup)

message(C, " countries with age-split data across ", nrow(region_lookup), " regions.")

# Fit ---------------------------------------------------------------------

if (file.exists(fit_rds_path) && !isTRUE(opt$refit)) {
  message("Using cached fit: ", fit_rds_path, " (pass --refit TRUE to re-fit)")
} else {
  message("Compiling and fitting ", model_name, " (", stan_file, ") ...")

  stan_data <- list(
    N = nrow(model_data),
    C = C,
    country = model_data$country_id,
    n = model_data$n_known_age,
    y = model_data$cases_le5,
    endemic = model_data$endemic
  )

  mod <- cmdstan_model(stan_file)
  fit <- mod$sample(
    data = stan_data,
    chains = opt$chains,
    parallel_chains = opt$parallel_chains,
    iter_warmup = opt$iter_warmup,
    iter_sampling = opt$iter_sampling,
    adapt_delta = opt$adapt_delta,
    seed = opt$seed,
    refresh = 0
  )

  # fit$save_object() (not a plain saveRDS()) moves the CmdStan output CSVs
  # to sit next to the .rds, so the cached fit is self-contained and still
  # readable in a future session -- see cholera_age_model_fits.qmd's
  # fit-function chunk for the full explanation.
  fit$save_object(file = fit_rds_path)
}

# Persist the lookup + row-level country index -----------------------------
# Neither of these is written anywhere in cholera_age_model_fits.qmd -- both
# only exist in that notebook's in-session environment -- so the pipeline
# (a separate, non-interactive process) has no way to get them without this.

write_csv(country_lookup, file.path(opt$scaling_input_dir, "country_lookup.csv"))
write_csv(tibble(country_id = model_data$country_id),
          file.path(opt$scaling_input_dir, "country_id_vec.csv"))

message("Wrote fit, country_lookup.csv, and country_id_vec.csv to ", opt$scaling_input_dir)
