#' Verify a completion marker against the latest worker and its scientific outputs
#' @param con Readable tracking connection.
#' @param contract_id Exact attempt being reconciled.
#' @param expected_execution Execution observed before scheduler accounting.
#' @param expected_restart Restart observed before scheduler accounting.
#' @return Serialized output inventory with its verified execution, or NULL for insufficient evidence.
#' @noRd
verified_worker_outputs <- function(con, contract_id, expected_execution = NULL, expected_restart = NULL) {
  evidence_fields <- c("stage", "job_manifest_path", "job_manifest_checksum", "failure_category", "contract_id")
  table_fields <- DBI::dbListFields(con, "job_tracking")
  if (!checkmate::test_string(contract_id) ||
      !all(evidence_fields %in% table_fields)) return(NULL)
  exec_col <- if ("last_execution" %in% table_fields) ", last_execution" else ", NULL AS last_execution"
  exec_col <- paste0(exec_col, if ("last_restart" %in% table_fields) ", last_restart" else ", NULL AS last_restart")
  row <- DBI::dbGetQuery(con, paste0(
    "SELECT stage, job_manifest_path, job_manifest_checksum, failure_category", exec_col,
    " FROM job_tracking WHERE contract_id=?"
  ), params = list(contract_id))
  if (!nrow(row) || !checkmate::test_file_exists(row$job_manifest_path) ||
      row$failure_category %in% c("STATUS_CONFLICT", "RECEIPT_CONFLICT") || is.na(row$job_manifest_checksum) ||
      !identical(unname(tools::md5sum(row$job_manifest_path)), row$job_manifest_checksum)) return(NULL)
  if ((!is.null(expected_execution) && !identical(as.character(row$last_execution), as.character(expected_execution))) ||
      (!is.null(expected_restart) && !identical(as.integer(row$last_restart), as.integer(expected_restart)))) return(NULL)
  manifest <- tryCatch(jsonlite::read_json(row$job_manifest_path, simplifyVector = TRUE), error = function(e) NULL)
  if (!is.list(manifest) || !identical(manifest$contract_id, contract_id) ||
      !is.list(manifest$execution) || !is.data.frame(manifest$execution$environment)) return(NULL)
  env <- as.list(setNames(manifest$execution$environment$value, manifest$execution$environment$name))
  instance <- value_or_default(row$last_execution[[1L]], character())
  if (!length(instance)) {
    # A missing status update can coexist with an intact runtime verification.
    # Multiple executions without recorded execution identity require manual review.
    paths <- setdiff(list.files(dirname(row$job_manifest_path), pattern = "^runtime-.+[.]json$"), "runtime-receipt.json")
    if (length(paths) != 1L) return(NULL)
    instance <- sub("[.]json$", "", sub("^runtime-", "", paths))
  }
  # Remember the marker identity even when the STARTED write was lost.
  # This also lets the publisher match the execution after scheduler recovery.
  verified <- function(inventory) {
    if (!is.null(inventory)) attr(inventory, "execution") <- instance
    inventory
  }
  marker <- env$complete_file
  if (checkmate::test_string(env$conversion_stage, min.chars = 1L)) {
    marker <- file.path(env$conversion_stage, contract_id, instance, "conversion_complete")
  }
  if (!checkmate::test_file_exists(marker)) return(NULL)
  lines <- tryCatch(readLines(marker, n = 3L, warn = FALSE), error = function(e) character())
  fields <- strsplit(lines, "\t", fixed = TRUE)
  if (length(fields) != 2L || length(fields[[2L]]) != 3L ||
      !identical(fields[[2L]][1:2], c(contract_id, instance))) return(NULL)
  directory <- fields[[2L]][3L]
  # A matching marker must point to this subject's output tree. Older
  # contracts may lack the stage-specific roots used by the shell scripts.
  if (!checkmate::test_string(row$stage) || !nzchar(directory)) return(NULL)
  root <- switch(row$stage,
    bids_conversion = if (checkmate::test_string(env$conversion_stage, min.chars = 1L)) {
      file.path(dirname(marker), "dataset")
    } else env$loc_bids_root,
    fmriprep = env$loc_mrproc_root, aroma = env$loc_mrproc_root, mriqc = env$loc_mriqc_root)
  if (checkmate::test_string(root, min.chars = 1L) && checkmate::test_string(env$sub_id, min.chars = 1L)) {
    expected <- file.path(root, paste0("sub-", env$sub_id))
    if (row$stage %in% c("bids_conversion", "fmriprep") && checkmate::test_string(env$ses_id, min.chars = 1L)) {
      expected <- file.path(expected, paste0("ses-", env$ses_id))
    }
    if (!dir.exists(expected) || !identical(normalizePath(directory, mustWork = FALSE),
                                           normalizePath(expected, mustWork = FALSE))) return(NULL)
  }
  if (row$stage == "postprocess" && identical(manifest$logical_work_unit$role, "sentinel")) {
    return(verified(verified_postprocess_outputs(directory, env)))
  }
  if (row$stage == "extract_rois") {
    stored <- sub("_complete$", "_outputs.json", marker)
    if (!file.exists(stored)) return(NULL)
    encoded <- paste(readLines(stored, warn = FALSE), collapse = "\n")
    content <- tryCatch(jsonlite::fromJSON(encoded), error = function(e) NULL)
    if (is.list(content) && checkmate::test_directory_exists(content$output_dir) &&
        isTRUE(content$file_count > 0) && isTRUE(content$file_count == nrow(content$files)) &&
        isTRUE(tryCatch(verify_output_manifest(content$output_dir, encoded)$verified,
                        error = function(e) FALSE))) return(verified(encoded))
    return(NULL)
  }
  pattern <- switch(row$stage, bids_conversion = "[.]nii([.]gz)?$",
    fmriprep = "desc-preproc_(bold|T1w|T2w)[.]nii([.]gz)?$",
    mriqc = "_(bold|T1w|T2w)[.]json$", aroma = "(aroma|AROMA|melodic).*[.](tsv|nii[.]gz)$",
    NULL)
  if (is.null(pattern) || !dir.exists(directory)) return(NULL)
  files <- list.files(directory, pattern, full.names = TRUE, recursive = TRUE)
  if (!length(files) || !isTRUE(all(file.size(files) > 0))) return(NULL)
  verified(as.character(capture_output_manifest(directory)))
}

#' Verify each postprocessing task's final image against the sentinel summary
#' @param directory Final directory from the matching sentinel marker.
#' @param env Sealed sentinel environment containing the stream and output label.
#' @return Serialized output inventory or NULL if task evidence is incomplete.
#' @noRd
verified_postprocess_outputs <- function(directory, env) {
  if (!identical(env$out_dir, directory) || !checkmate::test_string(env$postprocess_bids_desc)) return(NULL)
  path <- file.path(directory, paste0(".postprocess_", env$stream_name, "_array_summary.json"))
  if (!file.exists(path)) return(NULL)
  summary <- tryCatch(jsonlite::read_json(path), error = function(e) NULL)
  if (!is.list(summary) || !identical(summary$stream_name, env$stream_name) || !identical(summary$sub_id, env$sub_id) ||
      !isTRUE(summary$n_tasks > 0L) || !isTRUE(summary$failed_count == 0L) ||
      length(summary$tasks) != summary$n_tasks) return(NULL)
  for (task in summary$tasks) {
    if (!is.list(task) || !identical(task$status, "COMPLETED") || !checkmate::test_string(task$input_file)) return(NULL)
    info <- as.list(extract_bids_info(task$input_file))
    info$description <- env$postprocess_bids_desc
    info$directory <- directory
    output <- construct_bids_filename(info, full.names = TRUE)
    if (!file.exists(output) || !isTRUE(file.size(output) > 0)) return(NULL)
  }
  as.character(capture_output_manifest(directory))
}
