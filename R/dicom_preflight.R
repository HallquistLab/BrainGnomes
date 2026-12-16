#' Resolve opt-in DICOM screening for conversion runs
#' @param scfg Project configuration.
#' @return Screening mode. Unquoted YAML off can be parsed as FALSE.
#' @noRd
dicom_preflight_mode <- function(scfg) {
  mode <- scfg$bids_conversion$dicom_preflight
  if (is.null(mode) || isFALSE(mode)) return("off")
  checkmate::assert_choice(mode, c("off", "sample", "full"))
  mode
}

#' Determine whether the subject submission controller should inspect DICOMs
#' @param scfg Project configuration.
#' @param steps Selected stage names.
#' @return Logical flag.
#' @noRd
needs_dicom_preflight <- function(scfg, steps) {
  "bids_conversion" %in% steps && dicom_preflight_mode(scfg) != "off" && !isTRUE(scfg$debug)
}

#' Select the exact input directories used by HeuDiConv
#' @param subjects Discovered subject/session table.
#' @return Character vector with NA for BIDS-only rows.
#' @noRd
dicom_input_dirs <- function(subjects) {
  has_session <- !is.na(subjects$ses_id) & nzchar(subjects$ses_id)
  ifelse(has_session, subjects$dicom_ses_dir, subjects$dicom_sub_dir)
}

#' Run the packaged header inspector once per batch inside the conversion image
#' @param scfg Project configuration.
#' @param units Subject, session and input directory table.
#' @param mode Full inspection or sampled screening.
#' @return One sanitized result row per input, in request order.
#' @noRd
run_dicom_inspector <- function(scfg, units, mode) {
  runtime <- find_container_runtime()
  if (is.null(runtime)) stop("DICOM preflight requires Singularity or Apptainer on this node.")
  image <- scfg$compute_environment$heudiconv_container
  heuristic <- scfg$bids_conversion$heuristic_file
  checkmate::assert_file_exists(image)
  checkmate::assert_file_exists(heuristic)
  binds <- unique(c(scfg$metadata$dicom_directory, dirname(heuristic)))
  check_container_host_path(binds)
  cfg <- resolve_container_tmp_config(scfg, bind_paths = binds)
  tmp <- prepare_r_container_tmp(cfg$host_directory, cfg$mount_target,
    bind_paths = binds, invocation_label = "dicom_preflight")
  status <- 1L
  files <- c("dicom_preflight.py", "input.json", "results.json")
  host <- file.path(tmp$host_dir, files)
  on.exit({
    unlink(host)
    finish_r_container_tmp(tmp, exit_code = status)
  })
  if (!file.copy(system.file(files[1], package = "BrainGnomes", mustWork = TRUE), host[1])) {
    stop("Cannot stage the DICOM preflight helper.")
  }
  jsonlite::write_json(list(units = units, heuristic = heuristic, mode = mode,
    cli_options = heudiconv_options(scfg)), host[2], auto_unbox = TRUE, na = "null")
  args <- c("exec", "--cleanenv", "--containall", "-B", tmp$bind_spec,
    as.vector(rbind("-B", paste0(binds, ":", binds, ":ro"))),
    image, "python", "-B", file.path(tmp$mount_target, files))
  # Third-party log messages and exceptions may contain identifying header text.
  status <- system2(runtime, container_shell_words(args), env = container_command_env(tmp$env),
    stdout = FALSE, stderr = FALSE)
  if (status != 0L || !file.exists(host[3])) {
    stop("DICOM preflight could not run. Check the HeuDiConv image, heuristic and CLI options. ",
      "Input, identity and anonymization overrides are unsupported.")
  }
  result <- jsonlite::read_json(host[3], simplifyVector = TRUE)
  fields <- c("groups", "series", "issue", "line", "repeated_t1w", "t1w_series", "status")
  if (!is.data.frame(result) || nrow(result) != nrow(units) ||
      !setequal(names(result), fields) || anyNA(result) ||
      !all(vapply(result[c("groups", "series", "line")], is.numeric, logical(1))) ||
      !is.logical(result$repeated_t1w) ||
      !all(result$status %in% c("ok", "provisional", "quarantine", "warning")) ||
      !all(grepl("^[a-z_]*$", result$issue)) ||
      !all(grepl("^[0-9?,]*$", result$t1w_series))) {
    stop("Invalid DICOM preflight response.")
  }
  result
}

#' Inspect raw DICOM identities and heuristic mappings before conversion
#'
#' Run on a node with access to the configured HeuDiConv image, scratch and
#' input data. Full mode runs HeuDiConv grouping and the project heuristic
#' against a fresh, empty output directory. It checks output templates without
#' running dcm2niix or writing to BIDS. Sample mode inspects up to 64 evenly
#' spaced files per directory and skips volume-dependent mapping checks.
#' Warnings for possible repeat T1w scans require manual review.
#'
#' @param input Project directory, YAML configuration path or project configuration.
#' @param subject_filter Optional subject IDs or data frame of sub_id and ses_id.
#' @param mode Either "full" (default) or "sample".
#' @return A data frame of selected raw inputs, analyzed group and series counts,
#'   issue codes, heuristic line numbers (0 if unavailable), candidate T1w scanner
#'   series numbers and status (ok, provisional, warning or quarantine). Treat
#'   the input directory column as sensitive. No jobs are submitted.
#' @examples
#' \dontrun{
#'   report <- preflight_dicoms("my_project", subject_filter = c("01", "02"))
#'   subset(report, status != "ok")
#' }
#' @export
preflight_dicoms <- function(input = getwd(), subject_filter = NULL, mode = "full") {
  checkmate::assert_choice(mode, c("full", "sample"))
  scfg <- project_config_from_input(input)
  # Standalone screening follows the configured workflow. Scheduled screening
  # uses the actual request, which may select conversion alone.
  if (identical(preprocessing_start(scfg, enabled_project_steps(scfg)), "per_participant")) {
    attr(scfg, "per_participant") <- TRUE
  }
  subjects <- discover_project_subjects(scfg, "bids_conversion", subject_filter, allow_empty = FALSE)
  paths <- dicom_input_dirs(subjects)
  selected <- !is.na(paths) & nzchar(paths)
  if (!any(selected)) stop("No DICOM directories match the selection.")
  inspect_dicom_units(scfg, subjects[selected, , drop = FALSE], mode)
}

#' Summarize analyzed identities and highlight actionable findings
#' @param scfg Project configuration.
#' @param subjects Selected raw input rows.
#' @param mode Screening mode.
#' @return Input rows with status and diagnostics.
#' @noRd
inspect_dicom_units <- function(scfg, subjects, mode) {
  units <- subjects[c("sub_id", "ses_id")]
  units$ses_id[!nzchar(units$ses_id)] <- NA_character_
  units$input_directory <- dicom_input_dirs(subjects)
  result <- run_dicom_inspector(scfg, units, mode)
  # Separate raw directories may collapse to one target under the project regex.
  keys <- units[c("sub_id", "ses_id")]
  duplicate <- duplicated(keys) | duplicated(keys, fromLast = TRUE)
  result$status[duplicate] <- "quarantine"
  result$issue[duplicate] <- "duplicate_input_directory_identity"
  if (mode == "sample") message("Sampled DICOM results are provisional. Mapping checks require full mode.")
  for (i in which(result$status %in% c("warning", "quarantine"))) {
    message("sub-", units$sub_id[i], if (!is.na(units$ses_id[i])) paste0(" ses-", units$ses_id[i]),
      " [", result$status[i], "]", if (nzchar(result$issue[i])) paste0(" ", result$issue[i]),
      if (result$line[i] > 0) paste0(" at heuristic line ", result$line[i]),
      if (result$repeated_t1w[i]) paste0(" possible repeated T1w series ", result$t1w_series[i]))
  }
  cbind(units, mode = mode, result)
}

#' Screen pending conversions and withhold unsafe units before creating workers
#' @param scfg Project configuration.
#' @param subjects Selected input rows.
#' @param steps Named logical stages.
#' @param sequence_id Run identifier.
#' @param work_units Exact retry selection, if any.
#' @return Eligible subject/session rows for submission.
#' @noRd
screen_pending_dicoms <- function(scfg, subjects, steps, sequence_id, work_units) {
  mode <- dicom_preflight_mode(scfg)
  paths <- dicom_input_dirs(subjects)
  start <- preprocessing_start(scfg, steps)
  pending <- which(!is.na(paths) & nzchar(paths))
  pending <- pending[vapply(pending, function(i) {
    sub <- subjects$sub_id[i]
    ses <- subjects$ses_id[i]
    if (!retry_includes_unit(work_units, "bids_conversion", sub, ses)) return(FALSE)
    if (isTRUE(scfg$force)) return(TRUE)
    !is_step_complete(scfg, sub, ses, "bids_conversion")$complete
  }, logical(1))]
  if (!length(pending)) return(subjects)

  report <- inspect_dicom_units(scfg, subjects[pending, , drop = FALSE], mode)
  failed <- report$status == "quarantine"
  substitute <- rep(FALSE, length(pending))
  allowed <- scfg$bids_conversion$preflight_existing_bids
  if (identical(start, "after_all") && length(allowed) && is.null(work_units)) {
    checkmate::assert_character(allowed, any.missing = FALSE)
    bids <- ifelse(is.na(report$ses_id), subjects$bids_sub_dir[pending], subjects$bids_ses_dir[pending])
    substitute <- failed & report$sub_id %in% allowed & !is.na(bids) & dir.exists(bids) &
      report$issue != "duplicate_input_directory_identity"
    subjects[pending[substitute], c("dicom_sub_dir", "dicom_ses_dir")] <- NA_character_
    report$existing_bids_directory <- ifelse(substitute, bids, NA_character_)
  }

  # A downstream consumer can read every session of the participant.
  blocked <- pending[failed & !substitute]
  keep <- if (!is.null(start)) {
    !subjects$sub_id %in% subjects$sub_id[blocked]
  } else {
    !seq_len(nrow(subjects)) %in% blocked
  }
  report$run_id <- sequence_id
  report$route <- ifelse(!keep[pending], "withheld",
    ifelse(substitute, "existing_pending_validation", "conversion"))
  run <- file.path(scfg$metadata$log_directory, "runs", sequence_id)
  path <- file.path(run, "dicom-preflight.json")
  private <- tempfile("dicom-", tmpdir = run)
  if (!dir.create(private, mode = "0700")) stop("Cannot create private DICOM report directory.")
  on.exit(unlink(private, recursive = TRUE))
  tmp <- file.path(private, "report.json")
  jsonlite::write_json(report, tmp, na = "null", pretty = TRUE)
  if (!Sys.chmod(tmp, "0600") || !file.rename(tmp, path)) stop("Cannot save DICOM report.")
  message("DICOM preflight report saved to ", path)
  if (!any(keep)) stop("DICOM preflight withheld all selected inputs. See dicom-preflight.json.")
  subjects[keep, , drop = FALSE]
}

#' Check that selected conversion directories cannot overlap
#' @param subjects Selected participants and sessions before dispatch.
#' @param duplicates Whether to reject identical targets here. Screening can
#'   quarantine those targets first when it is enabled.
#' @return NULL invisibly, or an error for ambiguous or invalid BIDS labels.
#' @noRd
check_conversion_targets <- function(subjects, duplicates = TRUE) {
  targets <- subjects[c("sub_id", "ses_id")]
  targets$ses_id[targets$ses_id %in% ""] <- NA_character_
  session <- !is.na(targets$ses_id)
  labels <- c(as.character(targets$sub_id), as.character(targets$ses_id[session]))
  if (anyNA(labels) || any(!grepl("^[A-Za-z0-9]+$", labels))) {
    stop("BIDS participant and session labels must contain only letters and digits. Check the directory matching rules.")
  }
  if (any(targets$sub_id[session] %in% targets$sub_id[!session])) {
    stop("Cannot combine sessionless and session-specific inputs for the same BIDS participant.")
  }
  if (duplicates && anyDuplicated(targets)) {
    stop("Multiple inputs map to the same BIDS participant and session. Check the directory matching rules.")
  }
  invisible(NULL)
}
