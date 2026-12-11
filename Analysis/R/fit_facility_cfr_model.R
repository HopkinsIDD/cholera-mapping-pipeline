# fit_facility_cfr_model.R
#
# Standalone fit of the facility CFR model (step 05): Model E of cfr_models.qmd,
# beta-binomial with no region effect, one row per country-year of WHO annual report
# facility deaths and suspected cases, country effect pooled across countries:
#
#   deaths ~ BetaBinomial(cases, p_j * phi, (1 - p_j) * phi)
#   logit(p_j) = theta + sigma_u * z_j
#
# The other seven CFR models of the notebook (A-D, F, A2, B2) are comparison fits only.
# Step 05 uses p_j, the underlying country CFR (not the predicted annual CFR cfr_pred_j).
#
# Writes into scaling_input_dir:
#   - fit_cfr_model_e.rds     (the saved fit; also used by the CFR fallback)
#   - cfr_p_j_draws.rds       (draws x countries matrix of p_j, one column per ISO code)
#   - cfr_country_lookup.csv  (country, country_id, region: the country index)
#   - cfr_meta.csv            (model_id, year_from, year_to, n_obs, n_countries)
#
# Reads from input_dir: who_annual_report.csv and who_annual_report_OCs.csv.
# Independent of the other fits.

library(dplyr)
library(readr)
library(cmdstanr)
library(optparse)
library(taxdat)

`%||%` <- function(a, b) if (is.null(a)) b else a

opt_list <- list(
  make_option(c("-i", "--input_dir"), type = "character", default = NULL,
              help = "Directory with the WHO annual report csv files (default: scaling_input_dir)"),
  make_option(c("-o", "--scaling_input_dir"), type = "character",
              default = "./Analysis/scaling_input/", help = "Output directory"),
  make_option(c("-s", "--stan_dir"), type = "character", default = "./Analysis/Stan/"),
  make_option(c("-g", "--models_config"), type = "character",
              default = "./scaling_test/bayesian_models_config.yml",
              help = "bayesian_models_config.yml: paths, sampler and cfr settings (defaults used if the file is missing)"),
  make_option(c("--model_id"), type = "character", default = NULL, help = "CFR model id; only E is implemented"),
  make_option(c("--year_from"), type = "integer", default = NULL, help = "First year kept (config: cfr: year_from)"),
  make_option(c("--year_to"), type = "integer", default = 2024, help = "Last year kept"),
  make_option(c("--year_col"), type = "character", default = "time_left",
              help = "Column of who_annual_report.csv holding the year or date"),
  make_option(c("-r", "--refit"), type = "logical", default = FALSE),
  make_option(c("--chains"), type = "integer", default = 4),
  make_option(c("--parallel_chains"), type = "integer", default = 4),
  make_option(c("--iter_warmup"), type = "integer", default = 1000),
  make_option(c("--iter_sampling"), type = "integer", default = 1000),
  make_option(c("--adapt_delta"), type = "numeric", default = 0.95),
  make_option(c("--seed"), type = "integer", default = 42)
)
opt <- parse_args(OptionParser(option_list = opt_list))

# Paths, sampler settings and model settings come from the Bayesian models config (cfr:
# section); a value there replaces the command-line default
opt <- taxdat::apply_models_config(opt, "cfr", opt$models_config)


opt$input_dir <- opt$input_dir %||% opt$scaling_input_dir

if (toupper(opt$model_id) != "E") stop("Only CFR Model E is implemented here, not ", opt$model_id)

stan_file <- file.path(opt$stan_dir, "cfr_betabinomial_no_region_noncentered.stan")
fit_rds_path <- file.path(opt$scaling_input_dir, "fit_cfr_model_e.rds")
if (!file.exists(stan_file)) stop("Stan file not found: ", stan_file)

# Data (as in cfr_models.qmd, section 1) -----------------------------------------

df_raw <- read_csv(file.path(opt$input_dir, "who_annual_report.csv"), show_col_types = FALSE)
df_lookup <- read_csv(file.path(opt$input_dir, "who_annual_report_OCs.csv"), show_col_types = FALSE)

df_joined <- df_raw %>%
  left_join(
    df_lookup %>%
      select(country_name = Country, country_iso = `ISO-3 country code`, region = `WHO Region`,
             observation_collection_id = `Related WHO Annual Report OC`) %>%
      filter(!is.na(observation_collection_id)),
    by = "observation_collection_id") %>%
  filter(suspected_cases > 0, !is.na(deaths), !is.na(region)) %>%
  filter(deaths == floor(deaths), deaths <= suspected_cases) %>%
  mutate(deaths = as.integer(deaths), cases = as.integer(suspected_cases))

year_vec <- df_joined[[opt$year_col]]
year_vec <- if (inherits(year_vec, "Date") || inherits(year_vec, "POSIXt")) {
  as.integer(format(year_vec, "%Y"))
} else {
  suppressWarnings(as.integer(year_vec))
}
n_before <- nrow(df_joined)
df_joined <- df_joined[!is.na(year_vec) & year_vec >= opt$year_from & year_vec <= opt$year_to, , drop = FALSE]
message("Year filter ", opt$year_from, "-", opt$year_to, ": ", nrow(df_joined), " of ", n_before, " rows kept")

# one row per country, indexed in observation_collection_id order
country_levels <- df_joined %>%
  distinct(observation_collection_id, country_name, country_iso, region) %>%
  arrange(observation_collection_id) %>%
  mutate(country_id = row_number())

if (anyDuplicated(country_levels$country_iso)) {
  stop("More than one observation collection per ISO code: ",
       paste(country_levels$country_iso[duplicated(country_levels$country_iso)], collapse = ", "))
}

df_joined <- df_joined %>%
  left_join(country_levels %>% select(observation_collection_id, country_id), by = "observation_collection_id")

stan_data <- list(N = nrow(df_joined), J = nrow(country_levels),
                  deaths = df_joined$deaths, cases = df_joined$cases,
                  country_id = df_joined$country_id)

message(stan_data$N, " observations from ", stan_data$J, " countries")

# Fit ---------------------------------------------------------------------------

if (file.exists(fit_rds_path) && !isTRUE(opt$refit)) {
  message("Using cached fit: ", fit_rds_path, " (pass --refit TRUE to re-fit)")
} else {
  mod <- cmdstan_model(stan_file)
  fit <- mod$sample(data = stan_data, seed = opt$seed, chains = opt$chains,
                    parallel_chains = opt$parallel_chains, iter_warmup = opt$iter_warmup,
                    iter_sampling = opt$iter_sampling, adapt_delta = opt$adapt_delta,
                    max_treedepth = 12, refresh = 0)
  fit$save_object(file = fit_rds_path)
}

fit <- readRDS(fit_rds_path)
p_j <- unclass(fit$draws("p_j", format = "matrix"))
storage.mode(p_j) <- "double"
if (ncol(p_j) != nrow(country_levels)) {
  stop("The cached fit has ", ncol(p_j), " countries but the current data has ", nrow(country_levels),
       ". The year filter or data changed -- rerun with --refit TRUE.")
}
colnames(p_j) <- country_levels$country_iso

saveRDS(p_j, file.path(opt$scaling_input_dir, "cfr_p_j_draws.rds"))
write_csv(country_levels %>% transmute(country = country_iso, country_id, region),
          file.path(opt$scaling_input_dir, "cfr_country_lookup.csv"))
write_csv(tibble(model_id = "E", year_from = opt$year_from, year_to = opt$year_to,
                 n_obs = stan_data$N, n_countries = stan_data$J),
          file.path(opt$scaling_input_dir, "cfr_meta.csv"))

message("Wrote the CFR fit, p_j draws, country index and meta file to ", opt$scaling_input_dir)
