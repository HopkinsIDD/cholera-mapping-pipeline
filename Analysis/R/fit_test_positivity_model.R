# fit_test_positivity_model.R
#
# Standalone fit of the country test-positivity model (step 04), from
# 04_test_positivity.qmd. Beta-binomial, one row per country-year of WHO tested /
# test-positive counts (one test type), with the country proportion of cases under 5
# as a fixed covariate:
#
#   y ~ BetaBinomial(N, mu_c * phi, (1 - mu_c) * phi)
#   logit(mu_c) = theta0 + theta_c + beta * (Xbar_c - X_global)
#
# Xbar_c is the mean or median (config positivity: covariate_summary) of the
# country's pbar_c draws from the age model, X_global the same summary of the global
# epidemic-class proportion under 5. The covariate is fixed, so the model is fit once.
#
# Needs the age model fit (fit_cholera_age_model.R), so run it after that one
# (fit_all_scaling_models.R does this). Writes into scaling_input_dir:
#   - fit_test_positivity_bb_<test>.rds
#   - test_positivity_country_lookup_<test>.csv (country, country_id, x_c, n_obs)
#   - test_positivity_meta_<test>.csv           (test_type, covariate_summary, x_global, years)
#
# Reads from input_dir: positivity_all_years_clean.csv and prop_pos_adj_est.csv
# (global positivity draws, the prior for theta0).

library(dplyr)
library(tidyr)
library(readr)
library(cmdstanr)
library(optparse)
library(countrycode)
library(taxdat)

`%||%` <- function(a, b) if (is.null(a)) b else a

opt_list <- list(
  make_option(c("-i", "--input_dir"), type = "character", default = NULL,
              help = "Directory with the positivity csv files (default: scaling_input_dir)"),
  make_option(c("-o", "--scaling_input_dir"), type = "character",
              default = "./Analysis/scaling_input/",
              help = "Directory with the age model fit; outputs are written here"),
  make_option(c("-s", "--stan_dir"), type = "character", default = "./Analysis/Stan/"),
  make_option(c("-g", "--models_config"), type = "character",
              default = "./scaling_test/bayesian_models_config.yml",
              help = "bayesian_models_config.yml: paths, sampler and positivity settings (defaults used if the file is missing)"),
  make_option(c("-t", "--test_type"), type = "character", default = NULL,
              help = "culture_pcr (primary, default) or rdt (default: from the config, else culture_pcr)"),
  make_option(c("--covariate_summary"), type = "character", default = NULL,
              help = "mean or median (default: from the config, else mean)"),
  make_option(c("--year_from"), type = "integer", default = 2021),
  make_option(c("--year_to"), type = "integer", default = 2024),
  make_option(c("--tp_rows"), type = "character", default = "keep",
              help = "Rows with positive == tested: keep, drop_small or drop_all"),
  make_option(c("--tp_min_n"), type = "integer", default = 100),
  make_option(c("--countries_csv"), type = "character", default = NULL,
              help = "Optional csv with a country column (ISO3): countries to predict even without test data (added to the fit)"),
  make_option(c("-r", "--refit"), type = "logical", default = FALSE),
  make_option(c("--chains"), type = "integer", default = 4),
  make_option(c("--parallel_chains"), type = "integer", default = 4),
  make_option(c("--iter_warmup"), type = "integer", default = 1000),
  make_option(c("--iter_sampling"), type = "integer", default = 1000),
  make_option(c("--adapt_delta"), type = "numeric", default = 0.95),
  make_option(c("--seed"), type = "integer", default = 2026)
)
opt <- parse_args(OptionParser(option_list = opt_list))

# Paths, sampler settings and model settings come from the Bayesian models config (positivity:
# section); a value there replaces the command-line default
opt <- taxdat::apply_models_config(opt, "positivity", opt$models_config)


opt$input_dir <- opt$input_dir %||% opt$scaling_input_dir

stopifnot(opt$test_type %in% c("culture_pcr", "rdt"),
          opt$covariate_summary %in% c("mean", "median"),
          opt$tp_rows %in% c("keep", "drop_small", "drop_all"))

model_name <- "test_positivity_bb"
stan_file <- file.path(opt$stan_dir, paste0(model_name, ".stan"))
fit_rds_path <- file.path(opt$scaling_input_dir, paste0("fit_", model_name, "_", opt$test_type, ".rds"))
if (!file.exists(stan_file)) stop("Stan file not found: ", stan_file)

positivity_csv <- file.path(opt$input_dir, "positivity_all_years_clean.csv")
global_pos_csv <- file.path(opt$input_dir, "prop_pos_adj_est.csv")
if (!file.exists(positivity_csv)) stop("`", positivity_csv, "` was not found")

# Data --------------------------------------------------------------------------

to_iso3 <- function(country_raw, source_label) {
  custom_match <- c(
    "Côte d’Ivoire" = "CIV", "Côte d'Ivoire" = "CIV",
    "Democratic Republic of the Congo" = "COD",
    "Congo" = "COG", "Republic of the Congo" = "COG",
    "Iran (Islamic Republic of)" = "IRN", "Iran" = "IRN",
    "Tanzania (United Republic of)" = "TZA", "United Republic of Tanzania" = "TZA",
    "Tanzania (Mainland)" = "TZA", "Tanzania (Zanzibar)" = "TZA",
    "Republic of Korea" = "KOR"
  )
  iso3 <- countrycode::countrycode(country_raw, origin = "country.name", destination = "iso3c",
                                   warn = FALSE, custom_match = custom_match)
  unmatched <- unique(country_raw[is.na(iso3)])
  if (length(unmatched) > 0) {
    warning(length(unmatched), " value(s) in ", source_label, " could not be matched to an ISO3 ",
            "code and will be dropped: ", paste(unmatched, collapse = ", "))
  }
  message("Country name -> ISO3 mapping used for ", source_label, " -- VERIFY BY EYE:")
  print(tibble::tibble(raw = country_raw, iso3 = iso3) %>% distinct() %>% arrange(raw), n = Inf)
  iso3
}

# WHO tables have thousands separators ("4 215") and NR / "_" / "-" for missing values
to_num <- function(x) suppressWarnings(as.numeric(gsub("[^0-9.]", "", as.character(x))))

tested_col <- paste0(opt$test_type, "_tested")
pos_col <- paste0(opt$test_type, "_positive")

dat <- read_csv(positivity_csv, col_types = cols(.default = "c")) %>%
  filter(row_type == "country", as.integer(year) %in% opt$year_from:opt$year_to) %>%
  transmute(country = to_iso3(country, positivity_csv),
            year = as.integer(year),
            n_tested = to_num(.data[[tested_col]]),
            y_pos = to_num(.data[[pos_col]])) %>%
  filter(!is.na(country)) %>%
  mutate(reason = case_when(
    is.na(n_tested) | n_tested == 0 ~ "not tested / not reported",
    is.na(y_pos) ~ "positives not reported",
    y_pos > n_tested ~ "positives > tested",
    y_pos == n_tested & opt$tp_rows == "drop_all" ~ "positive = tested (dropped)",
    y_pos == n_tested & opt$tp_rows == "drop_small" & n_tested < opt$tp_min_n ~ "positive = tested and small N (dropped)",
    TRUE ~ NA_character_))

print(count(dat, reason))
fit_dat <- dat %>% filter(is.na(reason)) %>% select(-reason)

# Countries without test data are kept in the model (as in 04_test_positivity.qmd): they have no
# likelihood rows, so their country effect is drawn from N(0, sigma) ("new country" prediction).
# Added: countries in the age model, plus any in --countries_csv.
extra <- character(0)
age_lookup_path <- file.path(opt$scaling_input_dir, "country_lookup.csv")
if (file.exists(age_lookup_path)) extra <- c(extra, read_csv(age_lookup_path, show_col_types = FALSE)$country)
if (!is.null(opt$countries_csv)) extra <- c(extra, read_csv(opt$countries_csv, show_col_types = FALSE)$country)
countries <- sort(unique(c(fit_dat$country, extra)))
message(nrow(fit_dat), " rows from ", length(countries), " countries (", opt$test_type, ", ",
        opt$year_from, "-", opt$year_to, ")")

# Fixed covariate: summary of pbar_c per country, and X_global ----------------------
# Countries with positivity data but no age model use X_global, the same
# epidemic-class rule as postprocess_country_p_u5_fallback().

summaries <- taxdat::get_country_p_u5_summaries(opt$scaling_input_dir, summary = opt$covariate_summary)
x_global <- summaries$x_global
x_c <- summaries$country$x_c[match(countries, summaries$country$country)]
no_age <- countries[is.na(x_c)]
if (length(no_age) > 0) {
  message(length(no_age), " countries use X_global (no age model): ", paste(no_age, collapse = ", "))
  x_c[is.na(x_c)] <- x_global
}

# Prior for the global intercept: moment-matched normal to the logit of the global draws
if (file.exists(global_pos_csv)) {
  g <- qlogis(read_csv(global_pos_csv, show_col_types = FALSE)$x)
  theta0_mu <- mean(g); theta0_sd <- sd(g)
} else {
  warning("`", global_pos_csv, "` not found -- theta0 ~ N(0, 5^2)")
  theta0_mu <- 0; theta0_sd <- 5
}

# Fit ---------------------------------------------------------------------------

if (file.exists(fit_rds_path) && !isTRUE(opt$refit)) {
  message("Using cached fit: ", fit_rds_path, " (pass --refit TRUE to re-fit)")
} else {
  stan_data <- list(
    N_obs = nrow(fit_dat), C = length(countries), cc = match(fit_dat$country, countries),
    n_tested = as.integer(fit_dat$n_tested), y_pos = as.integer(fit_dat$y_pos),
    x_mean = x_c, x_sd = rep(0, length(countries)), x_measurement_error = 0L, x_ref = x_global,
    theta0_mu = theta0_mu, theta0_sd = theta0_sd,
    beta_sd = 5, phi_shape = 2, phi_rate = 0.1, sigma_sd = 1, prior_only = 0L)

  mod <- cmdstan_model(stan_file)
  fit <- mod$sample(data = stan_data, seed = opt$seed, chains = opt$chains,
                    parallel_chains = opt$parallel_chains, iter_warmup = opt$iter_warmup,
                    iter_sampling = opt$iter_sampling, adapt_delta = opt$adapt_delta, refresh = 0)
  fit$save_object(file = fit_rds_path)
}

# Lookup and meta files read by postprocess_country_test_positivity() -----------------

write_csv(tibble(country = countries, country_id = seq_along(countries), x_c = x_c,
                 n_obs = as.integer(table(factor(fit_dat$country, levels = countries)))),
          file.path(opt$scaling_input_dir, paste0("test_positivity_country_lookup_", opt$test_type, ".csv")))
write_csv(tibble(test_type = opt$test_type, covariate_summary = opt$covariate_summary,
                 x_global = x_global, year_from = opt$year_from, year_to = opt$year_to),
          file.path(opt$scaling_input_dir, paste0("test_positivity_meta_", opt$test_type, ".csv")))

message("Wrote ", basename(fit_rds_path), ", the country lookup and the meta file to ", opt$scaling_input_dir)
