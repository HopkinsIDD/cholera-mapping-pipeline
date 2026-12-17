# One HTML report per country with ALL scaling steps (cases 01-04 and deaths 05-06).
#
# Run AFTER set_parameters.R: step 7 (run_scaling.R) has already done all the scaling math and
# saved every input, intermediate and final output per config. This script only reads those
# saved files, adds the map geometry, and renders Analysis/R/scaling_full_report.Rmd once per
# country, to <output_dir>/scaling_report_<country>_<scenario>.html.
#
# Reads from --scaling_output_dir (default Analysis/output/scaling) the files
# <config file name>_<mapping hash>_<object>_<scenario>.rds written by step 7 for every yml in
# --config_dir (the configs that were run), and writes the reports to --output_dir (default
# Analysis/output/scaling_reports). The reporting scenario is the one in the configs'
# scaling: block (all configs must agree). Run it once per scenario.
#
# Assumption: all configs were run with the same number of case draws (filter_draws) and seed,
# so the input draw tables (p_u5, care-seeking, positivity, CFR, facility proportion) are the
# same in every config; the first config that has a country's rows supplies them.

library(dplyr)    # the tidyverse packages used here (tidyverse itself is not installed on Baobab)
library(tidyr)
library(purrr)
library(readr)
library(stringr)
library(tibble)
library(ggplot2)
library(sf)
library(optparse)
library(foreach)
library(rmapshaper)
library(taxdat)
library(rmarkdown)
library(knitr)
library(yaml)

opt_list <- list(
  make_option(c("-d", "--config_dir"), default = NULL,
              type = "character", help = "Directory with the config ymls that step 7 was run for (required)"),
  make_option(c("-t", "--scaling_output_dir"), default = "./Analysis/output/scaling/",
              type = "character", help = "Directory where step 7 saved its outputs"),
  make_option(c("-o", "--output_dir"), default = "./Analysis/output/scaling_reports/",
              type = "character", help = "Where the html reports are written"),
  make_option(c("-x", "--data_dir"), default = "./Analysis/data/",
              type = "character", help = "Mapping outputs (geometry, only for runs saved before admin_sf)"),
  make_option(c("-y", "--interm_dir"), default = "./Analysis/output/scaling_reports/",
              type = "character", help = "Intermediate outputs directory (geometry)"),
  make_option(c("-m", "--rmd_template"), default = "./Analysis/R/scaling_full_report.Rmd",
              type = "character", help = "Report template"),
  make_option(c("-e", "--error_handling"), default = "stop", type = "character", help = "Error handling"),
  make_option(c("-r", "--redo"), default = TRUE, type = "logical", help = "redo geometry outputs"),
  make_option(c("-i", "--redo_interm"), default = FALSE, type = "logical", help = "redo intermediate geometry"),
  make_option(c("-j", "--redo_auxilliary"), default = FALSE, type = "logical", help = "redo auxilliary files"),
  make_option(c("-v", "--verbose"), default = TRUE, type = "logical", help = "Print statements")
)
opt <- parse_args(OptionParser(option_list = opt_list))

if (is.null(opt$config_dir)) stop("Give the folder of the configs that were run: -d <config folder>")
if (!file.exists(opt$rmd_template)) stop("Report template not found: ", opt$rmd_template)
if (!dir.exists(opt$output_dir)) dir.create(opt$output_dir, recursive = TRUE)


# Read the outputs saved by step 7 --------------------------------------------------------
reporting_scenario <- attr(get_config_reporting_ratio(opt$config_dir), "scenario")
out_suffix <- make_scenario_suffix(NULL, reporting_scenario)
config_files <- list.files(opt$config_dir, pattern = "\\.ya?ml$", full.names = TRUE)
# Each config's outputs start with <config file name>_<mapping hash>; the newest run is used
prefixes <- purrr::map_chr(config_files, find_scaling_prefix, output_dir = opt$scaling_output_dir,
                           suffix = out_suffix)
if (all(is.na(prefixes))) {
  stop("No scaling outputs for scenario ", reporting_scenario, " in ", opt$scaling_output_dir,
       ". Did step 7 (run_scaling.R in set_parameters.R) run for these configs?")
}
if (any(is.na(prefixes))) {
  warning("No scaling outputs for config(s): ",
          paste(basename(config_files[is.na(prefixes)]), collapse = ", "))
}
prefixes <- prefixes[!is.na(prefixes)]

saved_file <- function(prefix, name, file_type = "rds") {
  make_std_output_name(opt$scaling_output_dir, fun_name = name, prefix = prefix,
                       suffix = out_suffix, file_type = file_type)
}

read_saved <- function(name) {
  files <- purrr::map_chr(prefixes, saved_file, name = name)
  found <- file.exists(files)
  if (!any(found)) {
    stop("No saved '", name, "' for scenario ", reporting_scenario, " in ", opt$scaling_output_dir,
         ". Did step 7 (run_scaling.R in set_parameters.R) run for these configs?")
  }
  if (!all(found)) {
    warning("Missing '", name, "' for config(s): ", paste(prefixes[!found], collapse = ", "))
  }
  purrr::map(files[found], readRDS)
}

# Case-level tables: rows of every config stacked (period columns tell them apart)
stack <- function(name) dplyr::bind_rows(read_saved(name))

# Input draw tables: the same in every config, keep one copy per country and draw
input_tbl <- function(name) {
  x <- dplyr::bind_rows(read_saved(name))
  keys <- intersect(c("country", ".draw"), names(x))
  dplyr::distinct(x, dplyr::across(dplyr::all_of(keys)), .keep_all = TRUE)
}

settings_list <- read_saved("scaling_run_settings")
run_settings <- settings_list[[1]]
for (m in grep("^missing_", names(run_settings), value = TRUE)) {
  run_settings[[m]] <- sort(unique(unlist(purrr::map(settings_list, m))))
}

chain <- list(
  mai_admin_case_draws = stack("mai_admin_case_draws"),
  med_sCh = stack("med_sCh"),
  age_severity_pieces = stack("age_severity_pieces"),
  med_mild = stack("med_mild"),
  med_severe = stack("med_severe"),
  all_mild = stack("all_mild"),
  all_severe = stack("all_severe"),
  all_sCh = stack("all_sCh"),
  all_cCh = stack("all_cCh"),
  facility_deaths = stack("facility_deaths"),
  deaths_all = stack("deaths_all"),
  deaths_summary = stack("deaths_summary"),
  p_u5_draws = input_tbl("p_u5_draws"),
  care_seek_mild = input_tbl("care_seek_mild"),
  care_seek_severe = input_tbl("care_seek_severe"),
  prop_conf_draws = input_tbl("prop_conf_draws"),
  cfr_draws = input_tbl("cfr_draws"),
  facility_prop_draws = input_tbl("facility_prop_draws"),
  run_settings = run_settings)


# Geometry for the maps ----------------------------------------------------------------------
# ADM0 borders (context on every map) and the polygons of every admin level, fetched as in the
# genquant postprocessing (cached by taxdat); lakes are optional.

geo_run <- function(fun, fun_name, ...) {
  run_all(config_dir = opt$config_dir, fun = fun, fun_name = fun_name, fun_opts = NULL,
          postprocess_fun = tidy_shapefiles, prefix = NULL, suffix = NULL,
          error_handling = opt$error_handling, redo = opt$redo, redo_interm = opt$redo_interm,
          redo_aux = opt$redo_auxilliary, output_dir = opt$output_dir, interm_dir = opt$interm_dir,
          data_dir = opt$data_dir, output_file_type = "rds", verbose = opt$verbose, ...)
}

# Step 7 saves the polygons of each config (admin_sf); older runs did not, and then they are
# read from the mapping outputs in --data_dir (needs the file_names: block in the configs).
admin_sf_files <- purrr::map_chr(prefixes, saved_file, name = "admin_sf")
if (all(file.exists(admin_sf_files))) {
  all_admin_sf <- purrr::map(admin_sf_files, readRDS) %>%
    dplyr::bind_rows() %>%
    dplyr::distinct(location_period_id, .keep_all = TRUE) %>%
    tidy_shapefiles()
  all_country_sf <- dplyr::filter(all_admin_sf, admin_level == "ADM0")
} else {
  all_country_sf <- geo_run(postprocess_adm0_sf, "adm0_sf")
  opt$redo_auxilliary <- FALSE
  get_all_admin_sf <- function(config_list, redo_aux = FALSE) {
    taxdat::get_output_sf_reload(config_list = config_list, redo = redo_aux)
  }
  all_admin_sf <- geo_run(get_all_admin_sf, "all_admin_sf")
}
lakes_sf <- tryCatch(taxdat::get_lakes(), error = function(e) NULL)


# One report per country -----------------------------------------------------------------------
purrr::walk(sort(unique(chain$mai_admin_case_draws$country)), function(cty) {
  tryCatch({
    message("Rendering scaling report for country: ", cty)
    out_file <- stringr::str_glue("scaling_report_{cty}_{reporting_scenario}.html")
    rmarkdown::render(
      input = opt$rmd_template, output_file = out_file, output_dir = opt$output_dir,
      params = c(list(country = cty, config_dir = opt$config_dir), chain,
                 list(all_admin_sf = all_admin_sf, all_country_sf = all_country_sf, lakes_sf = lakes_sf,
                      generated_at = format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z"))),
      envir = new.env(parent = globalenv()), quiet = TRUE)
    message("  -> wrote ", file.path(opt$output_dir, out_file))
  }, error = function(e) {
    warning("Report generation FAILED for country ", cty, ": ", conditionMessage(e))
  })
})
