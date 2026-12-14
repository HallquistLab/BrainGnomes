#' Verify a completion marker against the latest worker and its scientific outputs
#' @param con Readable tracking connection, including preview overlays.
#' @param contract_id Exact attempt being reconciled.
#' @return Serialized output inventory or NULL if evidence is insufficient.
#' @noRd
verified_worker_outputs <- function(con, contract_id) {
  evidence_fields <- c("stage", "job_manifest_path", "job_manifest_checksum", "failure_category", "contract_id")
  if (!checkmate::test_string(contract_id) ||
      !all(evidence_fields %in% DBI::dbListFields(con, "job_tracking"))) return(NULL)
  row <- DBI::dbGetQuery(con, paste("SELECT stage, job_manifest_path, job_manifest_checksum, failure_category",
    "FROM job_tracking WHERE contract_id=?"), params = list(contract_id))
  if (!nrow(row) || !checkmate::test_file_exists(row$job_manifest_path) ||
      row$failure_category %in% "RECEIPT_CONFLICT" || is.na(row$job_manifest_checksum) ||
      unname(tools::md5sum(row$job_manifest_path)) != row$job_manifest_checksum) return(NULL)
  manifest <- tryCatch(jsonlite::read_json(row$job_manifest_path, simplifyVector = TRUE), error = function(e) NULL)
  if (!is.list(manifest)) return(NULL)
  env <- as.list(setNames(manifest$execution$environment$value, manifest$execution$environment$name))
  instance <- if (DBI::dbExistsTable(con, "worker_events")) {
    DBI::dbGetQuery(con, paste("SELECT instance FROM worker_events WHERE contract=? AND task='allocation' AND kind!='ACK'",
      "ORDER BY restart DESC, instance DESC LIMIT 1"), params = list(contract_id))$instance
  }
  if (!length(instance)) {
    # An unwritable event spool can coexist with an intact runtime verification.
    # Multiple executions without ordered event evidence require manual review.
    paths <- setdiff(list.files(dirname(row$job_manifest_path), pattern = "^runtime-.+[.]json$"), "runtime-receipt.json")
    if (length(paths) != 1L) return(NULL)
    instance <- sub("[.]json$", "", sub("^runtime-", "", paths))
  }
  marker <- env$complete_file
  if (checkmate::test_string(env$conversion_stage, min.chars = 1L)) {
    marker <- file.path(env$conversion_stage, contract_id, instance, "conversion_complete")
  }
  if (!checkmate::test_file_exists(marker)) return(NULL)
  fields <- strsplit(readLines(marker, warn = FALSE), "\t", fixed = TRUE)
  if (length(fields) != 2L || length(fields[[2L]]) != 3L ||
      !identical(fields[[2L]][1:2], c(contract_id, instance))) return(NULL)
  directory <- fields[[2L]][3L]
  if (row$stage == "postprocess" && identical(manifest$logical_work_unit$role, "sentinel")) {
    return(verified_postprocess_outputs(directory, env))
  }
  if (row$stage == "extract_rois") {
    stored <- sub("_complete$", "_outputs.json", marker)
    if (!file.exists(stored)) return(NULL)
    encoded <- paste(readLines(stored, warn = FALSE), collapse = "\n")
    content <- tryCatch(jsonlite::fromJSON(encoded), error = function(e) NULL)
    if (is.list(content) && isTRUE(content$file_count > 0) &&
        isTRUE(verify_output_manifest(content$output_dir, encoded)$verified)) return(encoded)
    return(NULL)
  }
  pattern <- switch(row$stage, bids_conversion = "[.]nii([.]gz)?$",
    fmriprep = "desc-preproc_(bold|T1w|T2w)[.]nii([.]gz)?$",
    mriqc = "_(bold|T1w|T2w)[.]json$", aroma = "(aroma|AROMA|melodic).*[.](tsv|nii[.]gz)$",
    NULL)
  if (is.null(pattern) || !dir.exists(directory)) return(NULL)
  files <- list.files(directory, pattern, full.names = TRUE, recursive = TRUE)
  if (!length(files) || any(file.size(files) <= 0)) return(NULL)
  as.character(capture_output_manifest(directory))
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
    if (!identical(task$status, "COMPLETED") || !checkmate::test_string(task$input_file)) return(NULL)
    info <- as.list(extract_bids_info(task$input_file))
    info$description <- env$postprocess_bids_desc
    info$directory <- directory
    output <- construct_bids_filename(info, full.names = TRUE)
    if (!file.exists(output) || !isTRUE(file.size(output) > 0)) return(NULL)
  }
  as.character(capture_output_manifest(directory))
}
