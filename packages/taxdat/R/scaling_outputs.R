#' save_step_output
#'
#' Saves one intermediate or final output of the scaling chain (steps 01-06) and adds a
#' row to the run's manifest. Every object the chain computes or reads goes through this, so
#' the output folder holds the whole chain for a scenario, and the manifest says which step
#' each file belongs to. In pairwise mode the saved tables carry the combined draw id and the
#' lineage columns.
#'
#' File names follow make_std_output_name(): <prefix>_<name>_<suffix>.<file_type>.
#'
#' @param x the object (tibble or list)
#' @param name object name, used as the file name (e.g. "med_severe")
#' @param step the step it belongs to (e.g. "02")
#' @param description one line saying what it is
#' @param output_dir,prefix,suffix as in make_std_output_name()
#' @param manifest the manifest tibble so far (NULL to start one)
#' @param file_type "rds" or "csv"
#' @return the manifest with one row added (step, object, file, rows, columns, description)
#' @export
save_step_output <- function(x, name, step, description, output_dir, prefix = NULL, suffix = NULL,
                             manifest = NULL, file_type = "rds") {

  res_file <- make_std_output_name(output_dir, fun_name = name, prefix = prefix,
                                   suffix = suffix, file_type = file_type)
  save_file_generic(x, res_file, file_type = file_type)

  row <- tibble::tibble(
    step = step, object = name, file = basename(res_file),
    rows = if (is.data.frame(x)) nrow(x) else NA_integer_,
    columns = if (is.data.frame(x)) paste(names(x), collapse = ", ") else paste(names(x), collapse = ", "),
    description = description)

  dplyr::bind_rows(manifest, row)
}

#' write_step_manifest
#'
#' Writes the manifest built by save_step_output() as a csv next to the outputs.
#'
#' @param manifest tibble from save_step_output()
#' @param output_dir,prefix,suffix as in make_std_output_name()
#' @return the file path, invisibly
#' @export
write_step_manifest <- function(manifest, output_dir, prefix = NULL, suffix = NULL) {
  res_file <- make_std_output_name(output_dir, fun_name = "scaling_outputs_manifest", prefix = prefix,
                                   suffix = suffix, file_type = "csv")
  save_file_generic(manifest, res_file, file_type = "csv")
  invisible(res_file)
}

#' make_scaling_prefix
#'
#' Start of every scaling output file name: <config file name>_<mapping hash>. The mapping
#' hash is the first n characters of the md5 hash in the genquant file name (see
#' make_short_filename()), so two configs with the same file name but different mapping
#' settings never overwrite each other's scaling outputs. If the genquant file name has no
#' hash, the config file name alone is used (with a warning).
#'
#' @param config_file path of the config yml
#' @param genquant_file path of the genquant output the scaling read
#' @param n number of hash characters kept (default 8)
#' @return the prefix
#' @export
make_scaling_prefix <- function(config_file, genquant_file, n = 8) {
  config_name <- tools::file_path_sans_ext(basename(config_file))
  hash <- stringr::str_match(basename(genquant_file), "_([0-9a-f]{32})\\.")[, 2]
  if (is.na(hash)) {
    warning("No mapping hash in ", basename(genquant_file), ": scaling outputs are named after the config alone")
    return(config_name)
  }
  paste(config_name, substr(hash, 1, n), sep = "_")
}

#' find_scaling_prefix
#'
#' Finds the prefix (<config file name>_<mapping hash>) of the scaling outputs saved for one
#' config and scenario, by looking for its scaling_run_settings file. If the config was run
#' with several mapping settings, the most recent run is used, with a message. Outputs
#' saved before the hash was added (<config file name> alone) are found too.
#'
#' @param output_dir folder of the scaling outputs
#' @param config_file path of the config yml
#' @param suffix scenario suffix (e.g. "primary")
#' @return the prefix, or NA if no run was found
#' @export
find_scaling_prefix <- function(output_dir, config_file, suffix) {
  config_name <- tools::file_path_sans_ext(basename(config_file))
  tail_name <- paste0("_scaling_run_settings_", suffix, ".rds")
  files <- list.files(output_dir, pattern = "_scaling_run_settings_.*\\.rds$", full.names = TRUE)
  files <- files[endsWith(basename(files), tail_name)]
  prefixes <- substr(basename(files), 1, nchar(basename(files)) - nchar(tail_name))
  keep <- prefixes == config_name |
    (startsWith(prefixes, paste0(config_name, "_")) &
       grepl("^[0-9a-f]{8}$", substring(prefixes, nchar(config_name) + 2)))
  files <- files[keep]
  prefixes <- prefixes[keep]
  if (length(files) == 0) return(NA_character_)
  newest <- which.max(file.mtime(files))
  if (length(files) > 1) {
    message("Config ", config_name, " has scaling outputs from ", length(files),
            " mapping runs (", paste(prefixes, collapse = ", "), "); using the newest: ", prefixes[newest])
  }
  prefixes[newest]
}
