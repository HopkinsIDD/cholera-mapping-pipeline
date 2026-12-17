# install.packages("packages/taxdat", type="source", repos=NULL)
library(readr)
library(taxdat)
#========================================================READ ME========================================================#
# This new general config writer is updated for the general pipeline run in Jan, 2023
# This new writer with the updated "automate_mapping_config" function in the config_helpers.R
# All script settings and relevant parameters should be specified to generate the configs needed
#========================================================READ ME========================================================#



####       Modify the following settings      ##############
cholera_directory <- "."
setwd(cholera_directory)
config_path <- "Analysis/configs/..." #<-----dependent on where to save the configs
dir.create(file.path(cholera_directory, config_path), FALSE)

Sys.setenv("CHOLERA_TESTING" = "FALSE")
scale <- "country" ## country or region maps
specified_countries <- c("SDN") #<-----by default NULL if running all countries
# covar_names <- c("dist_to_water", "water_access", "san_access", "open_defe", "stunting", "wasting", "access_cities")
# ^-----refer to "Layers/covariate_dictionary.yml" for covariate names if running any covariates other than the population
covar_names <- c() #<-----if running without using any covariates other than population
Sys.setenv("CHOLERA_START_TIME" = "2016-01-01")
Sys.setenv("CHOLERA_END_TIME" = "2020-12-31")


ids <- read_csv("Analysis/R/locations_todeletelater.csv") # location ids
cw <- read_csv("Analysis/R/region_country.csv")
locs <- dplyr::right_join(cw, ids, by = c("country" = "region")) ## region & country grouping


## Change the parameter values before generating
locs <- dplyr::filter(locs, !is.na(region))
if(!is.null(specified_countries)){
  locs <- locs[locs$country %in% specified_countries, ]
}

config_start_time <- Sys.getenv("CHOLERA_START_TIME","2016-01-01")
config_end_time <- Sys.getenv("CHOLERA_END_TIME","2020-12-31")

params_df <- data.frame(
    name = 'prd-jul2023',
    aoi = 'raw',
    res_space = 20,
    res_time = '1 years',
    grid_rand_effects_N = 1,
    case_definition = 'suspected',
    start_time = config_start_time,
    end_time = config_end_time,
    data_source = 'sql',
    ovrt_metadata_table = 'no',
    OCs = '',
    taxonomy = '',
    summary_admin_levels = '[0,1,2]',
    adjust_pop_UN = TRUE,
    # ---- Scaling (step 7 of set_parameters.R, written to the config's scaling: block) ----
    # The Bayesian model settings (age, positivity, CFR, facility models) are not set here:
    # they live in bayesian_models_config.yml.
    severity_u5 = 0.122,                # proportion of under-5 cases that are moderate-to-severe (Yemen outbreak, Camacho et al. 2018)
    severity_o5 = 0.183,                # proportion of 5-and-over cases that are moderate-to-severe (Yemen outbreak, Camacho et al. 2018)
    reporting_scenario = 'primary',     # one scenario per run: primary, low or high
    reporting_primary = 0.15,           # proportion of medically attended sCh that is reported, per scenario
    reporting_low = 0.05,
    reporting_high = 0.25,
    pairing_mode = 'index',             # index (match draws by id) or pairwise
    pairwise_n_draws = 100,             # pairwise only: draws kept per input (case draws are never thinned)
    pairwise_max_pairs = 1000,          # pairwise only: cap on combined draws per step
    pairwise_max_rows = 50000000,       # pairwise only: guard on table size
    positivity_fallback = 'global_with_sigma',  # countries without positivity data [TBD]
    cfr_fallback = 'new_country',               # countries without CFR data [TBD]
    facility_prop_fallback = 'region',          # countries without facility-death data [TBD]
    obs_model = 3,
    inv_od_sd_adm0 = 0.01,
    inv_od_sd_nopool = 1,
    spatial_effect = 'yes',
    do_sd_w_mixture = 'yes',
    mu_sd_w = 10,
    sd_sd_w = 3,
    ncpus_parallel_prep = 2,
    do_parallel_prep = 'yes',
    time_effect = 'yes',
    time_effect_autocorr = 'no',
    use_intercept = 'no',
    covariate_transformations = '',
    beta_sigma_scale = 1,
    sigma_eta_scale = 1,
    mu_alpha = 0,
    sd_alpha = 1,
    exp_prior = 'no',
    do_infer_sd_eta = 'no',
    do_zerosum_cnst = 'yes',
    use_weights = 'no',
    covar_warmup = 'yes',
    warmup = 'yes',
    aggregate = 'yes',
    tfrac_thresh = 0,
    drop_multiyear_adm0 = 'yes',
    drop_censored_adm0 = 'yes',
    drop_censored_adm0_thresh = 2,
    drop_low_pop_lps = FALSE,
    drop_low_pop_lps_thresh = '',
    censoring = 'yes',
    censoring_thresh = 0.65,
    set_tfrac = 'yes',
    snap_tol =  '7/365',
    use_pop_weight = 'yes',
    use_rho_prior = 'yes',
    sfrac_thresh_border = '0.3',
    sfrac_thresh_conn = '0.05',
    ingest_covariates = 'no',
    ingest_new_covariates = 'no',
    ncores = 4,
    model = 'mapping_model_inference',
    genquant = 'mapping_model_generate',
    iter_warmup = 1000,
    iter_sampling = 1000,
    recompile = 'yes',
    output_directory = '',
    observations_filename = '',
    covariate_filename = '',
    stan_input_filename = '',
    initial_values_filename = '',
    stan_output_filename = '',
    stan_genquant_filename = '',
    country_data_report_filename = '',
    data_comparison_report_filename = ''
    )



###################### Generating Configs ########################
rm(config_start_time, config_end_time)
par <- params_df[1,]
start_year <- lubridate::year(as.Date(par$start_time))
end_year <- lubridate::year(as.Date(par$end_time))
run_name <- par$name

if(scale == "region"){

  regions <- unique(locs$region)
  for (i in 1:length(regions)){
    ctry_names <- locs[which(locs$region == regions[i]),]$country
    ctry_ids <- locs[which(locs$region == regions[i]),]$id
    if(nrow(locs) == 1){OC_list <- params_df$OCs}else{OC_list <- NULL} #if one country, multiple OCs will be allowed
    config_path2 <- paste0(config_path)
    dir.create(config_path2, showWarnings = FALSE)

    config_fname <- paste0(config_path2, "/config_", run_name, "_", regions[i], "_", start_year, "_", end_year, ".yml")
    # sink(file = config_fname)
    automate_mapping_config(cholera_directory, par, OC_list, covar_names, ctry_names, ctry_ids, config_fname)
    # sink()

  }

} else if (scale == "country"){

  for (j in 1:nrow(locs)){
    ctry_name <- locs[j,]$country
    ctry_id <- locs[j,]$id
    if(nrow(locs) == 1){OC_list <- params_df$OCs}else{OC_list <- NULL}
    config_path2 <- paste0(config_path)
    dir.create(config_path2, showWarnings = FALSE)

    config_fname <- paste0(config_path2, "/config_", run_name, "_", ctry_name, "_", start_year, "_", end_year, ".yml")
    # sink(file = config_fname)
    automate_mapping_config(cholera_directory, par, OC_list, covar_names, ctry_name, ctry_id, config_fname)
    # sink()
  }

} else {
  stop(paste("Writing configs at", scale, "scale is not yet implemented."))
}

