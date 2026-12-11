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
