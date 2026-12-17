# write_bayesian_models_config.R
#
# Writes the Bayesian models config (bayesian_models_config.yml) used by the four model fits of
# the scaling (fit_all_scaling_models.R) and by step 7 (run_scaling.R): sampler settings, which
# fits run, and each model's settings (age and CFR data years, positivity test type, ...).
#
# Every setting is written out, so the file records what the fits used. Anything not given on
# the command line takes the default of get_bayesian_models_config(). The folders (paths:) are
# left out unless given, so they follow CHOLERA_SCALING_INPUT_DIR (<dir>/data and <dir>/fits).
#
# Written to --out, by default CHOLERA_SCALING_CONFIG (on Baobab
# $SHARE/scaling_inputs/bayesian_models_config.yml, shared by the team). An existing file is
# only replaced with --overwrite TRUE: a changed setting refits that model for everyone the
# next time fit_all_scaling_models.R runs.
#
# Run from the repository root, for example:
#   Rscript Analysis/R/write_bayesian_models_config.R
#   Rscript Analysis/R/write_bayesian_models_config.R --test_type rdt --overwrite TRUE
#   Rscript Analysis/R/write_bayesian_models_config.R --iter_warmup 250 --iter_sampling 250 --out test.yml

library(optparse)
library(taxdat)

`%||%` <- function(a, b) if (is.null(a)) b else a
d <- get_bayesian_models_config(NULL)   # the defaults

opt_list <- list(
  make_option("--out", type = "character", default = scaling_models_config_path(),
              help = "File to write [default %default]"),
  make_option("--overwrite", type = "logical", default = FALSE,
              help = "Replace an existing file [default %default]"),
  # folders (left out unless given: then they follow CHOLERA_SCALING_INPUT_DIR)
  make_option("--input_dir", type = "character", default = NULL, help = "Raw data folder"),
  make_option("--output_dir", type = "character", default = NULL, help = "Fits folder"),
  make_option("--stan_dir", type = "character", default = NULL, help = "Stan files folder"),
  make_option("--force_refit", type = "logical", default = d$force_refit,
              help = "Refit every model even if nothing changed [default %default]"),
  # sampler, shared by the four fits
  make_option("--chains", type = "integer", default = d$sampler$chains, help = "[default %default]"),
  make_option("--parallel_chains", type = "integer", default = d$sampler$parallel_chains, help = "[default %default]"),
  make_option("--iter_warmup", type = "integer", default = d$sampler$iter_warmup, help = "[default %default]"),
  make_option("--iter_sampling", type = "integer", default = d$sampler$iter_sampling, help = "[default %default]"),
  make_option("--adapt_delta", type = "double", default = d$sampler$adapt_delta, help = "[default %default]"),
  make_option("--seed", type = "integer", default = d$sampler$seed, help = "[default %default]"),
  # which fits run
  make_option("--fit_age", type = "logical", default = d$age$fit, help = "[default %default]"),
  make_option("--fit_positivity", type = "logical", default = d$positivity$fit, help = "[default %default]"),
  make_option("--fit_cfr", type = "logical", default = d$cfr$fit, help = "[default %default]"),
  make_option("--fit_facility", type = "logical", default = d$facility$fit, help = "[default %default]"),
  # data years (the same for the age, positivity and CFR models unless set one by one)
  make_option("--year_from", type = "integer", default = d$age$year_from, help = "[default %default]"),
  make_option("--year_to", type = "integer", default = d$age$year_to, help = "[default %default]"),
  make_option("--age_year_from", type = "integer", default = NULL),
  make_option("--age_year_to", type = "integer", default = NULL),
  make_option("--positivity_year_from", type = "integer", default = NULL),
  make_option("--positivity_year_to", type = "integer", default = NULL),
  make_option("--cfr_year_from", type = "integer", default = NULL),
  make_option("--cfr_year_to", type = "integer", default = NULL),
  # positivity
  make_option("--test_type", type = "character", default = d$positivity$test_type,
              help = "culture_pcr or rdt [default %default]"),
  make_option("--covariate_summary", type = "character", default = d$positivity$covariate_summary,
              help = "mean or median [default %default]"),
  make_option("--tp_rows", type = "character", default = d$positivity$tp_rows,
              help = "keep, drop_small or drop_all [default %default]"),
  make_option("--tp_min_n", type = "integer", default = d$positivity$tp_min_n, help = "[default %default]"),
  # optional data files (default: in the raw data folder)
  make_option("--age_csv_path", type = "character", default = NULL),
  make_option("--totals_csv_path", type = "character", default = NULL),
  make_option("--no_split_csv_path", type = "character", default = NULL),
  make_option("--countries_csv", type = "character", default = NULL)
)
opt <- parse_args(OptionParser(option_list = opt_list))

if (file.exists(opt$out) && !isTRUE(opt$overwrite)) {
  stop(opt$out, " exists. Use --overwrite TRUE to replace it (changed settings refit those models for everyone).")
}

drop_null <- function(x) x[!vapply(x, is.null, logical(1))]

cfg <- drop_null(list(
  paths = if (!all(vapply(list(opt$input_dir, opt$output_dir, opt$stan_dir), is.null, logical(1)))) {
    drop_null(list(input_dir = opt$input_dir, output_dir = opt$output_dir, stan_dir = opt$stan_dir))
  },
  force_refit = opt$force_refit,
  sampler = list(chains = opt$chains, parallel_chains = opt$parallel_chains,
                 iter_warmup = opt$iter_warmup, iter_sampling = opt$iter_sampling,
                 adapt_delta = opt$adapt_delta, seed = opt$seed),
  age = drop_null(list(
    fit = opt$fit_age,
    year_from = opt$age_year_from %||% opt$year_from, year_to = opt$age_year_to %||% opt$year_to,
    age_csv_path = opt$age_csv_path, totals_csv_path = opt$totals_csv_path,
    no_split_csv_path = opt$no_split_csv_path)),
  positivity = drop_null(list(
    fit = opt$fit_positivity, test_type = opt$test_type, covariate_summary = opt$covariate_summary,
    year_from = opt$positivity_year_from %||% opt$year_from,
    year_to = opt$positivity_year_to %||% opt$year_to,
    tp_rows = opt$tp_rows, tp_min_n = opt$tp_min_n, countries_csv = opt$countries_csv)),
  cfr = list(fit = opt$fit_cfr, model_id = d$cfr$model_id,
             year_from = opt$cfr_year_from %||% opt$year_from, year_to = opt$cfr_year_to %||% opt$year_to),
  facility = list(fit = opt$fit_facility, model_id = d$facility$model_id)
))

# Write to a temporary file, check it reads back as a valid config, then move it in place
tmp <- tempfile(fileext = ".yml")
header <- c(
  "# Bayesian models config of the scaling, written by Analysis/R/write_bayesian_models_config.R",
  paste0("# on ", format(Sys.time(), "%Y-%m-%d %H:%M %Z"), " by ", Sys.getenv("USER", Sys.getenv("USERNAME", "?")), "."),
  "# Edit by rerunning that script (--overwrite TRUE). A changed setting refits that model the next",
  "# time fit_all_scaling_models.R runs. Folders (paths:) not given follow CHOLERA_SCALING_INPUT_DIR.",
  "")
# Whole numbers as integers (4, not 4.0) and true/false for logicals
as_int <- function(x) {
  if (is.list(x)) return(lapply(x, as_int))
  if (is.double(x) && length(x) == 1 && x == round(x)) return(as.integer(x))
  x
}
yaml_true_false <- function(x) structure(ifelse(x, "true", "false"), class = "verbatim")
writeLines(c(header, yaml::as.yaml(as_int(cfg), handlers = list(logical = yaml_true_false))), tmp)
invisible(get_bayesian_models_config(tmp))   # stops on an invalid setting

dir.create(dirname(opt$out), recursive = TRUE, showWarnings = FALSE)
if (!file.copy(tmp, opt$out, overwrite = TRUE)) stop("Could not write ", opt$out)
message("Wrote ", normalizePath(opt$out))
