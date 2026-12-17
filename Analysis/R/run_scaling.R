# Step 7 of set_parameters.R: the scaling of case draws to cases and deaths, one chain (01-06),
# for the config being run. Sourced after the genquant step, like run_stan_genquant.R.
#
#   00  case draws per admin unit from the genquant output (postprocess_admin_cases_draws)
#   01  med_sCh   = cases / proportion reported
#   02  split by age (p_u5, Model 2), then mild / severe -> four pieces, med_mild, med_severe
#   03  all_mild, all_severe = med_mild / care_mild, med_severe / care_severe (Wiens 2025);
#       all_sCh = all_mild + all_severe, summed within the same upstream draw
#   04  all_cCh   = all_sCh x country test positivity
#   05  facility_deaths  = med_sCh x CFR_c                  (CFR: Model E, p_j)
#   06  total_deaths     = facility_deaths / facility proportion_c   (model 5)
#       community_deaths = total_deaths - facility_deaths
#
# Steps 05-06 start from med_sCh (step 01), all medically attended sCh. Every input, intermediate and final output is
# saved, with a manifest, as <config file name>_<mapping hash>_<object>_<scenario>.rds in
# scaling_output_dir (mapping hash: first 8 characters of the hash in the genquant file name).
#
# Folders:
#   inputs   <CHOLERA_SCALING_INPUT_DIR>/data  raw data (care-seeking draws, WHO annual report, ...)
#            <CHOLERA_SCALING_INPUT_DIR>/fits  the four Bayesian model fits and their lookup files
#            (on Baobab hpc/unige/env.sh sets CHOLERA_SCALING_INPUT_DIR to the team share;
#            otherwise Analysis/scaling_inputs in this checkout)
#   models   CHOLERA_SCALING_CONFIG, otherwise Analysis/configs/scaling/bayesian_models_config.yml
#   outputs  Analysis/output/scaling in this checkout
# Needs in scope: config, config_file (path of the yml), file_names (get_filenames()), and
# cholera_directory. The Bayesian model fits must already exist (fit_all_scaling_models.R).
# Draw matching for every combine below: config scaling: pairing_mode (index = match by draw id,
# or pairwise, with the inputs thinned to pairwise_n_draws draws).
# The reports are made afterwards by generate_scaling_report.R.

library(dplyr)    # the tidyverse packages used here (tidyverse itself is not installed on Baobab)
library(tidyr)
library(purrr)
library(readr)
library(stringr)
library(tibble)
library(ggplot2)
library(taxdat)

scaling_models_config <- scaling_models_config_path(cholera_directory)
scaling_input_dir <- scaling_input_root(cholera_directory)
scaling_data_dir <- file.path(scaling_input_dir, "data")    # raw data
scaling_fits_dir <- file.path(scaling_input_dir, "fits")    # model fits and lookup files
scaling_output_dir <- file.path(cholera_directory, "Analysis", "output", "scaling")
case_filter_draws <- 1000          # smallest draw count across the configs' Stan fits
scaling_seed <- 123                # same for every config: identical pairwise draw tables
# Output names start with <config file name>_<first 8 characters of the mapping hash>
config_prefix <- make_scaling_prefix(config_file, file_names[["stan_genquant"]])

if (!file.exists(file_names[["stan_genquant"]])) {
  stop("Genquant output not found, run the genquant step first: ", file_names[["stan_genquant"]])
}
for (d in c(scaling_data_dir, scaling_fits_dir)) {
  if (!dir.exists(d)) stop("Scaling input folder not found: ", d,
                           " (set CHOLERA_SCALING_INPUT_DIR, see hpc/unige/env.sh)")
}
if (!dir.exists(scaling_output_dir)) dir.create(scaling_output_dir, recursive = TRUE)
set.seed(scaling_seed)

# Step 00: reported case draws of this config. postprocess_admin_cases_draws() reads
# *_filename keys, which are the short keys of file_names here (full paths)
config_list <- config
config_list$file_names <- list(
  stan_genquant_filename = file_names[["stan_genquant"]],
  observations_filename = file_names[["data"]],
  stan_input_filename = file_names[["stan_input"]])
mai_admin_case_draws <- postprocess_admin_cases_draws(config_list, redo_aux = FALSE,
                                                      filter_draws = case_filter_draws)
if (!"country" %in% names(mai_admin_case_draws)) {
  mai_admin_case_draws$country <- paste(config$countries_name, collapse = "-")
}

# Settings from the configs: every config in config_file must agree
reporting_ratio <- get_config_reporting_ratio(config_file)       # proportion reported, one scalar
reporting_scenario <- attr(reporting_ratio, "scenario")
reporting_ratio <- as.numeric(reporting_ratio)
severity_scalars <- get_config_severity_scalars(config_file)     # default 0.122 (under 5), 0.183 (5 and over)
pairing <- get_config_pairing_settings(config_file)
positivity_settings <- get_config_positivity_settings(config_file, scaling_models_config)  # test type, covariate summary: models config
death_cfg <- get_config_deaths_settings(config_file, scaling_models_config)               # model ids: models config; fallbacks: country configs

pairwise <- pairing$pairing_mode == "pairwise"
out_suffix <- make_scenario_suffix(NULL, reporting_scenario)
message("Scenario: ", reporting_scenario, " (proportion reported = ", reporting_ratio,
        "); draw matching: ", pairing$pairing_mode)

n_draws <- dplyr::n_distinct(mai_admin_case_draws$.draw)

# Case draw id: the lineage column of the base draws (pairwise mode only)
base_case_draws <- if (pairwise) dplyr::mutate(mai_admin_case_draws, case_draw = .draw) else mai_admin_case_draws

sid <- scaling_fits_dir

# By draw index every input is resampled to the number of case draws (thinned if the posterior
# has more draws), so draw k of each input is combined; pairwise, each input is thinned to
# pairwise_n_draws draws and keeps the original draw id in .src_draw for the lineage columns.
# The case draws are never thinned here (their number is set by case_filter_draws).
n_input_draws <- if (pairwise) pairing$n_draws else n_draws
# The same posterior draw ids are used for every country (see align_draws_to_reference()).
# Each input has its own fixed seed (scaling_seed + offset), so every config picks the same
# posterior draws for that input, and different inputs are sampled independently.
align_input <- function(df, seed_offset) {
  align_draws_to_reference(df, n_input_draws, keep_source = pairwise, seed = scaling_seed + seed_offset)
}

# Step 03 input: care-seeking posteriors (Wiens et al. 2025), global, no country column
care_seek <- read_careseeking_draws(scaling_data_dir)
care_seek_mild <- align_input(care_seek$mild, 1)
care_seek_severe <- align_input(care_seek$severe, 2)

# Step 02 input: country p_u5 draws (Model 2); fallback for countries without age data is
# the epidemic class, no country term
country_lookup <- readr::read_csv(file.path(sid, "country_lookup.csv"), show_col_types = FALSE)
country_id_vec <- readr::read_csv(file.path(sid, "country_id_vec.csv"), show_col_types = FALSE)$country_id
missing_age_countries <- setdiff(unique(base_case_draws$country), country_lookup$country)

p_u5_draws <- dplyr::bind_rows(
    postprocess_country_p_u5(sid, country_lookup, country_id_vec = country_id_vec),
    postprocess_country_p_u5_fallback(sid, missing_age_countries)
  ) %>%
  align_input(3)

# Step 04 input: country test-positivity draws (new model); fallback for countries without
# testing data [TBD]
positivity_lookup <- readr::read_csv(
  file.path(sid, paste0("test_positivity_country_lookup_", positivity_settings$test_type, ".csv")),
  show_col_types = FALSE)
missing_positivity_countries <- setdiff(unique(base_case_draws$country), positivity_lookup$country)

prop_conf_draws <- dplyr::bind_rows(
    postprocess_country_test_positivity(sid, positivity_settings$test_type,
                                        positivity_settings$covariate_summary),
    postprocess_country_test_positivity_fallback(sid, missing_positivity_countries,
                                                 positivity_settings$test_type,
                                                 positivity_settings$fallback)
  ) %>%
  align_input(4)

# Step 01: divide reported cases by the proportion reported -> med_sCh. One global
# scalar, so every row (country, admin unit, draw) is divided by the same value
med_sCh <- scale_by_reporting_ratio(base_case_draws, "admin_cases", reporting_ratio, out_col = "med_sCh")

# Step 02: age split with p_u5, then mild / moderate-to-severe in each age group. Both
# age groups use the same p_u5 draw; the four pieces are saved, then summed
pair_table_step02 <- make_step_pair_table(med_sCh, list(p_u5_draw = p_u5_draws), pairing)
age_severity_pieces <- split_cases_by_age_severity(
    med_sCh, p_u5_draws, severity_scalars$severity_u5, severity_scalars$severity_o5,
    value_col = "med_sCh", pairing = pairing$pairing_mode,
    pair_table = pair_table_step02, max_rows = pairing$max_rows) %>%
  aggregate_age_groups()

med_mild <- slim_to_value(age_severity_pieces, "med_mild")
med_severe <- slim_to_value(age_severity_pieces, "med_severe")

# Step 03: divide by care-seeking (P(a symptomatic person seeks care), so dividing gives all
# cases regardless of care-seeking). The two care-seeking posteriors are independent, with
# their own lineage columns; all_mild and all_severe are then summed within the same
# upstream draw (they share .draw and the lineage columns).
pair_table_step03 <- make_step_pair_table(
  med_severe, list(care_mild_draw = care_seek_mild, care_severe_draw = care_seek_severe), pairing)

all_mild <- combine_draws(med_mild, "med_mild", care_seek_mild, "care_seeking", "all_mild", op = `/`,
                          pairing = pairing$pairing_mode, pair_table = pair_table_step03,
                          in_col = "care_mild_draw", max_rows = pairing$max_rows)
all_severe <- combine_draws(med_severe, "med_severe", care_seek_severe, "care_seeking", "all_severe", op = `/`,
                            pairing = pairing$pairing_mode, pair_table = pair_table_step03,
                            in_col = "care_severe_draw", max_rows = pairing$max_rows)

all_sCh <- combine_draws(all_mild, "all_mild", all_severe, "all_severe", "all_sCh", op = `+`)

# Step 04: multiply by the country proportion confirmed (test positivity) -> all_cCh
pair_table_step04 <- make_step_pair_table(all_sCh, list(positivity_draw = prop_conf_draws), pairing)

all_cCh <- combine_draws(all_sCh, "all_sCh", prop_conf_draws, "prop_conf", "all_cCh", op = `*`,
                         pairing = pairing$pairing_mode, pair_table = pair_table_step04,
                         in_col = "positivity_draw", max_rows = pairing$max_rows)

# Step 05 input: country CFR draws p_j (Model E); fallback for countries without WHO data [TBD]
cfr_lookup <- readr::read_csv(file.path(sid, "cfr_country_lookup.csv"), show_col_types = FALSE)
missing_cfr_countries <- setdiff(unique(base_case_draws$country), cfr_lookup$country)

cfr_draws <- dplyr::bind_rows(
    postprocess_country_cfr(sid, death_cfg$cfr_model_id),
    postprocess_country_cfr_fallback(sid, missing_cfr_countries, death_cfg$cfr_fallback)
  ) %>%
  align_input(5)

# Step 06 input: country proportion of deaths in a facility (mu_bar, model 5); fallback for
# countries without records: a new country effect (plus the WHO region effect)
facility_lookup <- readr::read_csv(file.path(sid, "facility_country_lookup.csv"), show_col_types = FALSE)
missing_facility_countries <- setdiff(unique(base_case_draws$country), facility_lookup$country)

who_oc_file <- file.path(scaling_data_dir, "who_annual_report_OCs.csv")
country_region <- if (file.exists(who_oc_file)) {
  readr::read_csv(who_oc_file, show_col_types = FALSE) %>%
    dplyr::transmute(country = `ISO-3 country code`, region = `WHO Region`) %>%
    dplyr::distinct()
} else {
  NULL
}

facility_prop_draws <- dplyr::bind_rows(
    postprocess_country_facility_prop(sid, death_cfg$facility_model_id),
    postprocess_country_facility_prop_fallback(sid, missing_facility_countries, country_region,
                                               death_cfg$facility_model_id,
                                               death_cfg$facility_prop_fallback)
  ) %>%
  align_input(6)

# Step 05: facility deaths = med_sCh x CFR. med_sCh (step 01) is all medically attended
# suspected cases, mild and moderate-to-severe, which matches the CFR (deaths among all
# facility-based suspected cases). Not all_sCh or all_cCh: from step 03 on the cases include
# community cases, so a facility CFR applied there would count them and step 06 would then
# scale up again. Deaths therefore do not depend on the age/severity split or care-seeking.
# Key assumption: the CFR comes only from surveillance-reporting facilities but is applied to
# all medically attended sCh (CFRs equal in reporting and non-reporting facilities, or the
# WHO data cover a substantial proportion of all facilities).
pair_table_step05 <- make_step_pair_table(med_sCh, list(cfr_draw = cfr_draws), pairing)

facility_deaths <- combine_draws(med_sCh, "med_sCh", cfr_draws, "cfr", "facility_deaths", op = `*`,
                                 pairing = pairing$pairing_mode, pair_table = pair_table_step05,
                                 in_col = "cfr_draw", max_rows = pairing$max_rows)

# Step 06: total deaths = facility deaths / facility proportion; community = total - facility.
# combine_draws() consumes the facility_deaths column, so a copy rides along to compute the
# community deaths of the same row
pair_table_step06 <- make_step_pair_table(facility_deaths, list(facility_prop_draw = facility_prop_draws), pairing)

deaths_all <- facility_deaths %>%
  dplyr::mutate(.facility_deaths = facility_deaths) %>%
  combine_draws("facility_deaths", facility_prop_draws, "facility_prop", "total_deaths", op = `/`,
                pairing = pairing$pairing_mode, pair_table = pair_table_step06,
                in_col = "facility_prop_draw", max_rows = pairing$max_rows) %>%
  dplyr::mutate(facility_deaths = .facility_deaths,
                community_deaths = total_deaths - .facility_deaths) %>%
  dplyr::select(-.facility_deaths)

total_deaths <- slim_to_value(deaths_all, "total_deaths")
community_deaths <- slim_to_value(deaths_all, "community_deaths")

deaths_summary <- summarise_deaths(deaths_all)
deaths_summary_by_unit <- summarise_deaths(deaths_all, by_unit = TRUE)

run_settings <- list(
  reporting_scenario = reporting_scenario, reporting_ratio = reporting_ratio,
  severity_scalars = severity_scalars, pairing = pairing,
  positivity_settings = positivity_settings, death_cfg = death_cfg,
  scaling_models_config = scaling_models_config,
  scaling_input_dir = normalizePath(scaling_input_dir, mustWork = FALSE),
  genquant_file = normalizePath(file_names[["stan_genquant"]], mustWork = FALSE),
  fits_used = get_scaling_fit_record(scaling_fits_dir, positivity_settings$test_type),
  missing_age_countries = missing_age_countries,
  missing_positivity_countries = missing_positivity_countries,
  missing_cfr_countries = missing_cfr_countries,
  missing_facility_countries = missing_facility_countries)

# Save every input, intermediate and final output of the chain, in step order, and a manifest
# that lists them. In pairwise mode the tables carry the combined draw id and the lineage
# columns. Re-running a scenario overwrites that scenario's files only (the scenario is part
# of the file name).
manifest <- NULL
save_out <- function(x, name, step, description, file_type = "rds") {
  manifest <<- save_step_output(x, name, step, description, output_dir = scaling_output_dir,
                                prefix = config_prefix, suffix = out_suffix, manifest = manifest,
                                file_type = file_type)
}

save_out(mai_admin_case_draws, "mai_admin_case_draws", "00", "Reported case draws per admin unit (input)")
save_out(med_sCh, "med_sCh", "01", "Medically attended sCh = cases / proportion reported")
save_out(p_u5_draws, "p_u5_draws", "02", "Input: country proportion of cases under 5, per draw (Model 2; fallback = epidemic class)")
save_out(age_severity_pieces, "age_severity_pieces", "02", "med_sCh split into the four age x severity pieces")
save_out(med_mild, "med_mild", "02", "Medically attended mild sCh (under 5 + 5 and over)")
save_out(med_severe, "med_severe", "02", "Medically attended moderate-to-severe sCh (under 5 + 5 and over)")
save_out(care_seek_mild, "care_seek_mild", "03", "Input: care-seeking posterior, mild (Wiens et al. 2025), aligned to the run")
save_out(care_seek_severe, "care_seek_severe", "03", "Input: care-seeking posterior, moderate-to-severe (Wiens et al. 2025), aligned to the run")
save_out(all_mild, "all_mild", "03", "All mild sCh = med_mild / care-seeking (mild)")
save_out(all_severe, "all_severe", "03", "All moderate-to-severe sCh = med_severe / care-seeking (severe)")
save_out(all_sCh, "all_sCh", "03", "All sCh = all_mild + all_severe, same upstream draw")
save_out(prop_conf_draws, "prop_conf_draws", "04", "Input: country proportion confirmed (test positivity), per draw")
save_out(all_cCh, "all_cCh", "04", "All confirmed cholera = all_sCh x proportion confirmed")
save_out(cfr_draws, "cfr_draws", "05", "Input: country facility CFR p_j (Model E), per draw")
save_out(facility_deaths, "facility_deaths", "05", "Facility deaths = med_sCh x CFR")
save_out(facility_prop_draws, "facility_prop_draws", "06", "Input: country proportion of deaths in a facility (model 5), per draw")
save_out(total_deaths, "total_deaths", "06", "Total deaths = facility deaths / facility proportion")
save_out(community_deaths, "community_deaths", "06", "Community deaths = total deaths - facility deaths")
save_out(deaths_all, "deaths_all", "06", "Facility, community and total deaths per row, with lineage columns")
save_out(deaths_summary, "deaths_summary", "06", "Deaths summary by country, admin level and period (mean and 95% interval)")
save_out(deaths_summary, "deaths_summary", "06", "Deaths summary by country, admin level and period (csv copy)", file_type = "csv")
save_out(deaths_summary_by_unit, "deaths_summary_by_unit", "06", "Deaths summary by admin unit and period, mean and 95% interval (csv)", file_type = "csv")
save_out(run_settings, "scaling_run_settings", "all", "Settings of this run (scenario, severity, pairing, model settings, fits used, countries on a fallback)")
save_out(get_output_sf_reload(config_list), "admin_sf", "00", "Admin unit polygons of this config (for the report maps)")
if (pairwise) {
  save_out(pair_table_step02, "pair_table_step02", "02", "Pairwise: combined draw id and input draw ids, step 02")
  save_out(pair_table_step03, "pair_table_step03", "03", "Pairwise: combined draw id and input draw ids, step 03")
  save_out(pair_table_step04, "pair_table_step04", "04", "Pairwise: combined draw id and input draw ids, step 04")
  save_out(pair_table_step05, "pair_table_step05", "05", "Pairwise: combined draw id and input draw ids, step 05")
  save_out(pair_table_step06, "pair_table_step06", "06", "Pairwise: combined draw id and input draw ids, step 06")
}
write_step_manifest(manifest, scaling_output_dir, prefix = config_prefix, suffix = out_suffix)

