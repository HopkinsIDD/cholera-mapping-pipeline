# fit_facility_to_total_deaths_model.R
#
# Standalone fit of the facility-to-total deaths model (step 06): model 5 of
# 07_facility_to_total_models.qmd, beta-binomial with country and WHO-region effects and
# no study-type terms:
#
#   y ~ BetaBinomial(n, mu_c * phi, (1 - mu_c) * phi)
#   logit(mu_c) = alpha + v_region[c] + u_c
#
# y = facility deaths, n = total deaths, one row per record of the facility_to_total_ratio
# parameter in GB_scale_factors.xlsx. Rows without a numerator and composite rows are
# dropped (taxdat::prepare_facility_to_total_data()); record exclusions are read from
# facility_record_exclusions.csv. The other seven models of the notebook (m1-m4, m6-m8)
# are comparison fits only.
#
# Writes into scaling_input_dir:
#   - fit_facility_to_total_deaths_m5.rds
#   - facility_country_lookup.csv (country, country_id, region, region_id)
#   - facility_region_lookup.csv  (region, region_id)
#
# Reads from input_dir: GB_scale_factors.xlsx, facility_record_exclusions.csv.
# Independent of the other fits.

library(dplyr)
library(readr)
library(cmdstanr)
library(optparse)
library(taxdat)

`%||%` <- function(a, b) if (is.null(a)) b else a

opt_list <- list(
  make_option(c("-i", "--input_dir"), type = "character", default = NULL,
              help = "Directory with GB_scale_factors.xlsx (default: scaling_input_dir)"),
  make_option(c("-o", "--scaling_input_dir"), type = "character",
              default = "./Analysis/scaling_input/", help = "Output directory"),
  make_option(c("-s", "--stan_dir"), type = "character", default = "./Analysis/Stan/"),
  make_option(c("-g", "--models_config"), type = "character",
              default = "./scaling_test/bayesian_models_config.yml",
              help = "bayesian_models_config.yml: paths, sampler and facility settings (defaults used if the file is missing)"),
  make_option(c("--model_id"), type = "integer", default = NULL, help = "Facility model id; only 5 is implemented"),
  make_option(c("--xlsx"), type = "character", default = NULL, help = "Path to GB_scale_factors.xlsx"),
  make_option(c("--exclusions_csv"), type = "character", default = NULL,
              help = "csv with the record_id values to drop (default: input_dir/facility_record_exclusions.csv)"),
  make_option(c("-r", "--refit"), type = "logical", default = FALSE),
  make_option(c("--chains"), type = "integer", default = 4),
  make_option(c("--parallel_chains"), type = "integer", default = 4),
  make_option(c("--iter_warmup"), type = "integer", default = 1000),
  make_option(c("--iter_sampling"), type = "integer", default = 2000),
  make_option(c("--adapt_delta"), type = "numeric", default = 0.95),
  make_option(c("--seed"), type = "integer", default = 2026)
)
opt <- parse_args(OptionParser(option_list = opt_list))

# Paths, sampler settings and model settings come from the Bayesian models config (facility:
# section); a value there replaces the command-line default
opt <- taxdat::apply_models_config(opt, "facility", opt$models_config)
opt$model_id <- as.integer(opt$model_id)
opt$model_id <- opt$model_id %||% 5L
opt$input_dir <- opt$input_dir %||% opt$scaling_input_dir
opt$xlsx <- opt$xlsx %||% file.path(opt$input_dir, "GB_scale_factors.xlsx")
opt$exclusions_csv <- opt$exclusions_csv %||% file.path(opt$input_dir, "facility_record_exclusions.csv")

if (opt$model_id != 5) stop("Only facility model 5 (base + region) is implemented here, not ", opt$model_id)

stan_file <- file.path(opt$stan_dir, "07_facility_to_total_deaths_m5_region_baseline.stan")
fit_rds_path <- file.path(opt$scaling_input_dir, "fit_facility_to_total_deaths_m5.rds")
if (!file.exists(stan_file)) stop("Stan file not found: ", stan_file)
if (!file.exists(opt$xlsx)) stop("`", opt$xlsx, "` was not found")

# Data --------------------------------------------------------------------------

prep <- taxdat::prepare_facility_to_total_data(
  opt$xlsx,
  exclusions_csv = if (file.exists(opt$exclusions_csv)) opt$exclusions_csv else NULL)

if (!file.exists(opt$exclusions_csv)) {
  warning("`", opt$exclusions_csv, "` not found -- no record exclusions applied")
}

message(prep$stan_data$N, " records from ", prep$stan_data$C, " countries in ", prep$stan_data$R,
        " WHO regions; ", nrow(prep$excluded), " dropped: ",
        paste(unique(prep$excluded$reason), collapse = "; "))

# Fit ---------------------------------------------------------------------------

if (file.exists(fit_rds_path) && !isTRUE(opt$refit)) {
  message("Using cached fit: ", fit_rds_path, " (pass --refit TRUE to re-fit)")
} else {
  mod <- cmdstan_model(stan_file)
  fit <- mod$sample(data = prep$stan_data, seed = opt$seed, chains = opt$chains,
                    parallel_chains = opt$parallel_chains, iter_warmup = opt$iter_warmup,
                    iter_sampling = opt$iter_sampling, adapt_delta = opt$adapt_delta, refresh = 0)
  fit$save_object(file = fit_rds_path)
}

n_mu <- ncol(readRDS(fit_rds_path)$draws("mu_bar", format = "matrix"))
if (n_mu != nrow(prep$country_lookup)) {
  stop("The cached fit has ", n_mu, " countries but the current data has ", nrow(prep$country_lookup),
       ". The data or exclusions changed -- rerun with --refit TRUE.")
}

write_csv(prep$country_lookup, file.path(opt$scaling_input_dir, "facility_country_lookup.csv"))
write_csv(prep$region_lookup, file.path(opt$scaling_input_dir, "facility_region_lookup.csv"))

message("Wrote the facility fit and the country and region lookups to ", opt$scaling_input_dir)
