# fit_all_scaling_models.R
#
# Driver that runs the four Bayesian model fits of the scaling pipeline once, in order, before
# any scenario run (run_scaling.R (step 7 of set_parameters.R)):
#
#   1. fit_cholera_age_model.R               step 02  (must run first)
#   2. fit_test_positivity_model.R           step 04  (needs the age fit: pbar_c, X_global)
#   3. fit_facility_cfr_model.R              step 05  (independent)
#   4. fit_facility_to_total_deaths_model.R  step 06  (independent)
#
# Care-seeking (step 03) has no fit: the two Wiens et al. 2025 posteriors are read as
# external draw files at run time.
#
# Everything about the fits comes from the separate Bayesian models config
# (bayesian_models_config.yml, see get_bayesian_models_config()): input, output and Stan folders,
# which fits run, force_refit, the sampler settings (shared, with optional per-model
# overrides) and each model's own settings (positivity test type and covariate summary, CFR
# and facility model ids, year ranges). The country configs are not read here.
#
# A fit is skipped when its saved result matches the data files, settings and Stan file it
# was run with (a signature stored in fit_signatures.rds next to the fits). The positivity
# signature also includes the age fit's, so refitting the age model refits positivity.
# Force a refit of everything with --force_refit TRUE (or force_refit: true in the config).
#
# Run from the repository root:
#   Rscript Analysis/R/fit_all_scaling_models.R            (models config: CHOLERA_SCALING_CONFIG)
#   Rscript Analysis/R/fit_all_scaling_models.R -g other.yml

library(optparse)
library(taxdat)

`%||%` <- function(a, b) if (is.null(a)) b else a

opt_list <- list(
  make_option(c("-g", "--models_config"), type = "character",
              default = taxdat::scaling_models_config_path(),
              help = "Bayesian models config yml (defaults are used if the file is missing)"),
  make_option(c("--script_dir"), type = "character", default = "./Analysis/R/",
              help = "Directory with the four fit scripts"),
  make_option(c("--force_refit"), type = "logical", default = NULL,
              help = "Refit everything (default: force_refit in the config)"),
  make_option(c("--rscript"), type = "character", default = file.path(R.home("bin"), "Rscript"))
)
opt <- parse_args(OptionParser(option_list = opt_list))

cfg <- taxdat::get_bayesian_models_config(opt$models_config)

force_refit <- isTRUE(opt$force_refit %||% cfg$force_refit)
in_dir <- cfg$paths$input_dir
fits_dir <- cfg$paths$output_dir
stan_dir <- cfg$paths$stan_dir
dir.create(fits_dir, recursive = TRUE, showWarnings = FALSE)
test_type <- cfg$positivity$test_type

age_csv <- cfg$age$age_csv_path %||% file.path(in_dir, "cholera_age_data.csv")
totals_csv <- cfg$age$totals_csv_path %||% file.path(in_dir, "cholera_totals.csv")

# Signatures --------------------------------------------------------------------------

md5_file <- function(f) if (!is.null(f) && file.exists(f)) unname(tools::md5sum(f)) else NA_character_
md5_string <- function(s) {
  tmp <- tempfile(); on.exit(unlink(tmp)); writeLines(s, tmp); unname(tools::md5sum(tmp))
}
signature <- function(files, settings) {
  md5_string(paste(c(vapply(files, md5_file, character(1)),
                     paste(deparse(settings), collapse = "")), collapse = "|"))
}

sig_file <- file.path(fits_dir, "fit_signatures.rds")
saved_sigs <- if (file.exists(sig_file)) readRDS(sig_file) else list()

# Settings that change a fit: the model's own section (without fit) and its sampler settings
model_settings <- function(section) {
  sec <- cfg[[section]]
  c(sec[setdiff(names(sec), c("fit", "sampler"))], list(sampler = utils::modifyList(cfg$sampler, sec$sampler)))
}

# One entry per fit: script, expected outputs, signature inputs ------------------------

stan_f <- function(f) file.path(stan_dir, f)
out_f <- function(f) file.path(fits_dir, f)

specs <- list(
  age = list(
    script = "fit_cholera_age_model.R",
    outputs = out_f(c("fit_cad_model2_country_random_endemicity_fixed.rds", "country_lookup.csv", "country_id_vec.csv")),
    files = c(age_csv, totals_csv, cfg$age$no_split_csv_path, stan_f("cad_model2_country_random_endemicity_fixed.stan"))),
  positivity = list(
    script = "fit_test_positivity_model.R",
    outputs = out_f(c(paste0("fit_test_positivity_bb_", test_type, ".rds"),
                      paste0("test_positivity_country_lookup_", test_type, ".csv"),
                      paste0("test_positivity_meta_", test_type, ".csv"))),
    files = c(file.path(in_dir, "positivity_all_years_clean.csv"), file.path(in_dir, "prop_pos_adj_est.csv"),
              cfg$positivity$countries_csv, stan_f("test_positivity_bb.stan"))),
  cfr = list(
    script = "fit_facility_cfr_model.R",
    outputs = out_f(c("fit_cfr_model_e.rds", "cfr_p_j_draws.rds", "cfr_country_lookup.csv", "cfr_meta.csv")),
    files = c(file.path(in_dir, "who_annual_report.csv"), file.path(in_dir, "who_annual_report_OCs.csv"),
              stan_f("cfr_betabinomial_no_region_noncentered.stan"))),
  facility = list(
    script = "fit_facility_to_total_deaths_model.R",
    outputs = out_f(c("fit_facility_to_total_deaths_m5.rds", "facility_country_lookup.csv", "facility_region_lookup.csv")),
    files = c(file.path(in_dir, "GB_scale_factors.xlsx"), file.path(in_dir, "facility_record_exclusions.csv"),
              stan_f("07_facility_to_total_deaths_m5_region_baseline.stan")))
)

# Run in order -------------------------------------------------------------------------

age_refit <- FALSE

for (nm in names(specs)) {
  sp <- specs[[nm]]
  if (!isTRUE(cfg[[nm]]$fit)) { message("[", nm, "] switched off in the config (", nm, ": fit: false) -- skipped"); next }

  sig <- signature(sp$files, c(model_settings(nm), if (nm == "positivity") list(age_signature = saved_sigs$age)))
  up_to_date <- !force_refit && !(nm == "positivity" && age_refit) &&
    identical(saved_sigs[[nm]], sig) && all(file.exists(sp$outputs))

  if (up_to_date) { message("[", nm, "] cached fit matches data, settings and Stan file -- skipped"); next }

  message("[", nm, "] fitting ...")
  status <- system2(opt$rscript, c(file.path(opt$script_dir, sp$script),
                                   "--models_config", opt$models_config, "--refit", "TRUE"))
  if (!identical(status, 0L)) stop("[", nm, "] ", sp$script, " failed (exit status ", status, ")")

  if (nm == "age") age_refit <- TRUE
  saved_sigs[[nm]] <- sig
  saveRDS(saved_sigs, sig_file)
}

message("Done. Fits and lookup files are in ", fits_dir)
