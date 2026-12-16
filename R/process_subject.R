#' Describe incomplete upstream evidence when postprocessing inputs are available
#'
#' @param check Completion evidence returned by `is_step_complete()`.
#' @return Log level and reason for proceeding with existing inputs. Missing
#'   legacy markers alone are informational; adverse evidence remains a warning.
#' @noRd
postprocess_fmriprep_diagnostic <- function(check) {
  source <- check$verification_source
  level <- "warn"
  reason <- if (identical(source, "db_status_failed")) {
    paste("the latest fMRIPrep tracking status is", check$db_status)
  } else if (identical(source, "db_manifest_failed")) {
    "fMRIPrep output manifest verification failed"
  } else if (identical(source, "db_status_dir_missing")) {
    paste("the recorded fMRIPrep output directory is missing:", check$dir)
  } else if (identical(source, "db_query_error")) {
    # is_step_complete already issued the actionable database warning.
    level <- "info"
    "fMRIPrep completion could not be verified because the tracking database could not be read"
  } else if (file.exists(sub("_complete$", "_fail", check$complete_file))) {
    paste("the fMRIPrep failure marker is not superseded by a newer completion marker:",
      sub("_complete$", "_fail", check$complete_file))
  } else if (checkmate::test_string(check$db_status)) {
    paste("the latest fMRIPrep tracking status is", check$db_status,
      "and completion is unverified")
  } else if (!file.exists(check$complete_file)) {
    level <- "info"
    paste("no fMRIPrep completion marker is available at", check$complete_file)
  } else {
    paste("fMRIPrep completion is unverified (evidence:", source, ")")
  }
  list(level = level, reason = reason)
}

get_postprocess_stream_names <- function(scfg) {
  if (is.null(scfg$postprocess)) {
    # warning("No postprocess streams available because $postprocess is not populated")
    return(NULL)
  } else {
    # only enable: TRUE/FALSE exists as a setting at the top level of $postprocess
    # otherwise, any element of $postprocess is the name of a postprocess stream, like $postprocess$my_stream1
    return(setdiff(names(scfg$postprocess), "enable"))
  }
}

null_empty <- function(x) {
  if (is.na(x) || identical(x, character(0)) || identical(x, list()) || length(x) == 0L || x[1L] == "") {
    x <- NULL
  }
  return(x)
}

check_write_target <- function(path, label) {
  if (!checkmate::test_string(path)) {
    return(NULL)
  }

  if (file.exists(path)) {
    writable <- isTRUE(file.access(path, 2L) == 0L)
    traversable <- if (dir.exists(path)) isTRUE(file.access(path, 1L) == 0L) else TRUE
    if (writable && traversable) return(NULL)
    return(glue("{label} is not writable: {describe_path_permissions(path)}"))
  }

  parent <- normalizePath(dirname(path), winslash = "/", mustWork = FALSE)
  while (!dir.exists(parent)) {
    next_parent <- dirname(parent)
    if (identical(next_parent, parent)) break
    parent <- next_parent
  }

  if (!dir.exists(parent)) {
    return(glue("Cannot locate an existing parent directory for {label}: {path}"))
  }

  can_create <- isTRUE(file.access(parent, 2L) == 0L) && isTRUE(file.access(parent, 1L) == 0L)
  if (can_create) return(NULL)
  glue("{label} does not exist and cannot be created because parent is not writable: {describe_path_permissions(parent)}")
}

check_write_target_cached <- function(path, label, check_cache = NULL) {
  if (!checkmate::test_string(path)) return(NULL)
  if (is.null(check_cache)) return(check_write_target(path, label))
  if (!is.environment(check_cache)) stop("check_cache must be an environment when provided.")

  # Cache key is the normalized path only (label-agnostic).  We only cache
  # writable (NULL) outcomes so that failures are always rechecked with the
  # caller's label for an accurate error message.
  cache_key <- normalizePath(path, winslash = "/", mustWork = FALSE)
  if (exists(cache_key, envir = check_cache, inherits = FALSE)) {
    return(NULL)        # previously verified writable
  }

  issue <- check_write_target(path, label)
  if (is.null(issue)) {
    assign(cache_key, TRUE, envir = check_cache)
  }
  issue
}

collect_submit_permission_issues <- function(scfg, step_name, sub_id, ses_id = NULL,
                                            stdout_log = NULL, stderr_log = NULL,
                                            sqlite_db = NULL, check_cache = NULL) {
  if (!is.null(check_cache) && !is.environment(check_cache)) {
    stop("check_cache must be an environment when provided.")
  }

  issues <- c()

  if (checkmate::test_string(stdout_log)) {
    issue <- check_write_target_cached(dirname(stdout_log), "stdout log directory", check_cache)
    if (!is.null(issue)) issues <- c(issues, issue)
  }
  if (checkmate::test_string(stderr_log)) {
    issue <- check_write_target_cached(dirname(stderr_log), "stderr log directory", check_cache)
    if (!is.null(issue)) issues <- c(issues, issue)
  }
  if (checkmate::test_string(sqlite_db)) {
    issue <- check_write_target_cached(sqlite_db, "job tracking SQLite database", check_cache)
    if (!is.null(issue)) issues <- c(issues, issue)
  }

  if (step_name %in% c("fmriprep", "mriqc", "aroma", "postprocess", "extract_rois")) {
    issue <- check_write_target_cached(scfg$metadata$scratch_directory, "scratch directory", check_cache)
    if (!is.null(issue)) issues <- c(issues, issue)
  }
  if (step_name %in% c("bids_conversion", "fmriprep", "mriqc", "aroma", "postprocess")) {
    has_ctmp_base <- checkmate::test_string(validate_char(scfg$compute_environment$container_tmp_directory, empty_value = NULL)) ||
      checkmate::test_string(default_container_tmp_directory(scfg))
    if (has_ctmp_base) {
      ctmp_res <- tryCatch(
        resolve_container_tmp_config(scfg),
        error = function(e) structure(list(error = conditionMessage(e)), class = "ctmp_error")
      )
      if (inherits(ctmp_res, "ctmp_error")) {
        issues <- c(issues, ctmp_res$error)
      } else {
        issue <- check_write_target_cached(ctmp_res$host_directory, "container temporary directory", check_cache)
        if (!is.null(issue)) issues <- c(issues, issue)
      }
    }
  }
  if (step_name %in% c("fmriprep", "mriqc")) {
    issue <- check_write_target_cached(scfg$metadata$templateflow_home, "templateflow_home directory", check_cache)
    if (!is.null(issue)) issues <- c(issues, issue)
  }

  output_dir <- switch(step_name,
    bids_conversion = scfg$metadata$bids_directory,
    mriqc = scfg$metadata$mriqc_directory,
    fmriprep = scfg$metadata$fmriprep_directory,
    aroma = scfg$metadata$fmriprep_directory,
    postprocess = {
      d <- file.path(scfg$metadata$postproc_directory, glue("sub-{sub_id}"))
      if (!is.null(ses_id) && !is.na(ses_id)) d <- file.path(d, glue("ses-{ses_id}"))
      d
    },
    extract_rois = scfg$metadata$rois_directory,
    NULL
  )
  if (!is.null(output_dir)) {
    issue <- check_write_target_cached(output_dir, glue("{step_name} output directory"), check_cache)
    if (!is.null(issue)) issues <- c(issues, issue)
  }

  return(issues)
}

#' Preprocess a single subject
#' @param scfg A list of configuration settings
#' @param sub_cfg A data.frame of subject configuration settings
#' @param steps A named logical vector indicating which steps to run
#' @param postprocess_streams Optional character vector of postprocess configuration names to run. If NULL,
#'   all available streams will be run.
#' @param parent_ids An optional character vector of HPC job ids that must complete before this subject is run.
#' @param sequence_id An identifying ID for a set of jobs in a sequence used for job tracking
#' @param permission_check_cache Optional environment used to memoize write-permission checks
#'   across repeated submissions.
#' @return TRUE for ordinary dispatch, a staged conversion job ID, or the
#'   conversion IDs needed for the per-participant validation report.
#' @details
#' When postprocessing is requested without running `fmriprep`, the function verifies
#' that NIfTI inputs matching the selected streams exist. Existing inputs may be
#' used without a legacy `.complete` marker; this is logged as information.
#' For internal fMRIPrep directories, failed tracking states, invalid manifests,
#' and failure markers remain warnings with the actual cause. Input discovery
#' does not itself verify that the upstream fMRIPrep run completed successfully.
#' @importFrom glue glue
#' @importFrom checkmate assert_class assert_list assert_names assert_logical
#' @keywords internal
process_subject <- function(scfg, sub_cfg = NULL, steps = NULL, postprocess_streams = NULL, extract_streams = NULL,
                            parent_ids = NULL, sequence_id = NULL, permission_check_cache = NULL) {
  checkmate::assert_class(scfg, "bg_project_cfg")
  checkmate::assert_data_frame(sub_cfg)
  expected_fields <- c("sub_id", "ses_id", "dicom_sub_dir", "dicom_ses_dir", "bids_sub_dir", "bids_ses_dir")
  checkmate::assert_names(names(sub_cfg), must.include = expected_fields, type = "unique")
  stopifnot(length(unique(sub_cfg$sub_id)) == 1L)
  multi_session <- nrow(sub_cfg) > 1L
  if (multi_session) {
    if (any(is.na(sub_cfg$ses_id))) stop("Session IDs are required for multi-session inputs to process_subject.")
    if (any(duplicated(sub_cfg$ses_id))) stop("Duplicate session IDs found in sub_cfg. process_subject requires unique session IDs.")
  }
  checkmate::assert_logical(steps, names = "unique")
  checkmate::assert_character(postprocess_streams, null.ok = TRUE, any.missing = FALSE)
  checkmate::assert_character(extract_streams, null.ok = TRUE, any.missing = FALSE)
  if (!is.null(permission_check_cache) && !is.environment(permission_check_cache)) {
    stop("permission_check_cache must be an environment when provided.")
  }
  if (is.null(permission_check_cache)) permission_check_cache <- new.env(parent = emptyenv())
  expected <- c("bids_conversion", "mriqc", "fmriprep", "aroma", "postprocess", "extract_rois")
  for (ee in expected) if (is.na(steps[ee])) steps[ee] <- FALSE # ensure we have valid logicals for expected fields
  
  independent <- isTRUE(attr(scfg, "per_participant", exact = TRUE))
  sub_id <- sub_cfg$sub_id[1L]
  bids_sub_dir <- sub_cfg$bids_sub_dir[1L]

  # Guard: verify the subject log directory is writable *before* setting up the
  # logger, which does dir.create + file appender and would otherwise crash with
  # an opaque lgr error if the log directory is unwritable.
  sub_log_dir <- file.path(scfg$metadata$log_directory, glue("sub-{sub_id}"))
  log_dir_issue <- check_write_target_cached(sub_log_dir, "subject log directory", permission_check_cache)
  if (!is.null(log_dir_issue)) {
    warning("Skipping subject ", sub_id, " because subject log directory is not writable:\n  ",
            log_dir_issue, call. = FALSE)
    return(TRUE)
  }

  lg <- get_subject_logger(scfg, sub_id)
  preflight_state <- new.env(parent = emptyenv())
  preflight_state$failed <- FALSE
  
  bids_conversion_ids <- mriqc_id <- fmriprep_id <- aroma_id <- postprocess_ids <- extract_ids <- NULL
  retry_units <- normalize_retry_work_units(attr(scfg, "retry_work_units", exact = TRUE))
  
  # BIDS conversion, postprocessing, and ROI extraction are session-specific.
  # fmriprep, MRIQC, and AROMA are subject-level processes (sessions nested within subjects)
  
  # .*complete files should always be placed in the subject BIDS directory
  # determine status of processing -- seems like we could swap in queries from job tracker
  submit_step <- function(name, row_idx = 1L, parent_ids = NULL, pp_stream = NULL, ex_stream = NULL) {
    session_level <- name %in% c("bids_conversion", "postprocess", "extract_rois")
    name_tag <- pipeline_step_name_tag(name, pp_stream, ex_stream)
    
    sub_id <- null_empty(sub_cfg$sub_id[row_idx]) # make NULL on empty to avoid env export in submit
    # Participant-level workers cover all sessions. Passing the first session
    # would restrict their output manifest and recovery checks to that visit.
    ses_id <- if (session_level) null_empty(sub_cfg$ses_id[row_idx])
    has_ses <- !is.null(ses_id)
    # Gate before touching completion markers: streams and sessions cannot be
    # recombined just because they occur elsewhere in the retry request.
    stream <- if (!is.null(pp_stream)) pp_stream else if (!is.null(ex_stream)) ex_stream else NA_character_
    if (!retry_includes_unit(retry_units, name, sub_id,
        if (has_ses) ses_id else NA_character_, stream)) return(NULL)
    sub_str <- glue("_sub-{sub_id}") # qualifier for .complete file
    if (has_ses && session_level) sub_str <- glue("{sub_str}_ses-{ses_id}")
    sub_dir <- file.path(scfg$metadata$log_directory, glue("sub-{sub_id}"))
    complete_file <- file.path(sub_dir, glue(".{name_tag}{sub_str}_complete")) # full path to expected complete file
    file_exists <- checkmate::test_file_exists(complete_file)
    fail_file <- sub("_complete$", "_fail", complete_file)
    fail_exists <- checkmate::test_file_exists(fail_file)
    
    job_id <- NULL
    # skip out if this step is not requested or it is already complete
    if (!isTRUE(steps[[name]])) {
      to_log(lg, "debug", "Skipping {name} for {sub_id} because step is not requested.")
      return(job_id)
    }
    if (name == "bids_conversion") {
      raw <- dicom_input_dirs(sub_cfg)[row_idx]
      if (is.na(raw) || !nzchar(raw)) return(NULL)
    }
    # A requeued release controller must reuse its earlier downstream dispatch.
    generation <- attr(scfg, "bids_generation", exact = TRUE)
    if (!is.null(generation)) {
      key <- tracking_unit_key(name, stream, sub_id, if (session_level) ses_id)
      prior <- generation_allocation(scfg$metadata$sqlite_db, generation, name, key,
        if (name == "postprocess") "sentinel" else "subject")
      if (!is.null(prior)) return(prior)
    }
    # The cohort controller already checked completion for this conversion.
    # Its publisher owns the canonical markers until the replacement is complete.
    staged <- name == "bids_conversion" && !is.null(attr(scfg, "conversion_stage", exact = TRUE))
    # A previous private conversion can leave an older marker behind. Check
    # its exact publication evidence when switching to direct conversion.
    if (!staged && !isTRUE(scfg$force)) {
      complete <- if (name == "bids_conversion") {
        is_step_complete(scfg, sub_id, ses_id, name)$complete
      } else if (file_exists && !session_level) {
        # AROMA may intentionally clean files from the shared derivative tree.
        # Require the directory and check tracking without rechecking every file.
        is_step_complete(scfg, sub_id, step_name = name, verify_manifest = FALSE)$complete
      } else file_exists
      if (complete) {
        to_log(lg, "info", "Skipping completed {name_tag} for {sub_id} because force = FALSE.")
        return(job_id)
      }
    }

    # clear existing complete file if we are starting over on this step
    if (!staged && !isTRUE(scfg$debug) && file_exists) {
      to_log(lg, "info", "Removing existing .complete file: {complete_file}")
      unlink(complete_file)
    }
    if (!staged && !isTRUE(scfg$debug) && isTRUE(scfg$force) && fail_exists) {
      to_log(lg, "info", "Removing existing .fail file: {fail_file}")
      unlink(fail_file)
    }
    
    # shared components across specific jobs
    jobid_str <- ifelse(has_ses, glue("{name_tag}_sub-{sub_id}_ses-{ses_id}"), glue("{name_tag}_sub-{sub_id}"))
    
    tracking_args <- list(
      job_name = jobid_str, 
      sequence_id = sequence_id, 
      n_nodes = 1
      )
    tracking_sqlite_db <- scfg$metadata$sqlite_db
    
    log_level_value <- resolve_log_level(scfg$log_level)
    if (is.null(log_level_value)) log_level_value <- "INFO"
    env_variables <- c(
      debug_pipeline = scfg$debug,
      BG_PER_PARTICIPANT = if (independent) "1" else "0",
      pkg_dir = find.package(package = "BrainGnomes"), # location of installed R package
      R_HOME = R.home(), # populate location of R installation so that it can be used by any child R jobs
      log_file = lg$appenders$subject_logger$destination, # write to same file as subject lgr
      stdout_log = glue("{scfg$metadata$log_directory}/sub-{sub_id}/{jobid_str}_jobid-%j_{format(Sys.time(), '%d%b%Y_%H.%M.%S')}.out"),
      stderr_log = glue("{scfg$metadata$log_directory}/sub-{sub_id}/{jobid_str}_jobid-%j_{format(Sys.time(), '%d%b%Y_%H.%M.%S')}.err"),
      complete_file = complete_file,
      insert_tracked_job_path = system.file("insert_tracked_job.R", package = "BrainGnomes"),
      upd_job_status_path = system.file("upd_job_status.R", package = "BrainGnomes"),
      add_parent_path = system.file("add_parent.R", package = "BrainGnomes"),
      log_level = log_level_value
    )
    if (name %in% c("bids_conversion", "fmriprep", "mriqc", "aroma", "postprocess")) {
      ctmp_cfg <- tryCatch(resolve_container_tmp_config(scfg), error = function(e) NULL)
      if (!is.null(ctmp_cfg)) {
        env_variables["container_tmp_directory"] <- ctmp_cfg$host_directory
        env_variables["container_tmp_mount"] <- ctmp_cfg$mount_target
      }
    }

    preflight_issues <- collect_submit_permission_issues(
      scfg = scfg,
      step_name = name,
      sub_id = sub_id,
      ses_id = ses_id,
      stdout_log = unname(env_variables["stdout_log"]),
      stderr_log = unname(env_variables["stderr_log"]),
      sqlite_db = tracking_sqlite_db,
      check_cache = permission_check_cache
    )
    if (length(preflight_issues) > 0L) {
      preflight_state$failed <- TRUE
      issue_text <- paste(paste0("  - ", preflight_issues), collapse = "\n")
      to_log(
        lg, "warn",
        "Exiting process_subject for {sub_id} because preflight permission checks failed for {name_tag}:\n{issue_text}"
      )
      return(job_id)
    }
    
    sched_script <- get_job_script(scfg, name) # lookup location of HPC script to run
    sched_call <- list(
      scfg = scfg,
      job_name = name,
      jobid_str = jobid_str,
      stdout_log = unname(env_variables["stdout_log"]),
      stderr_log = unname(env_variables["stderr_log"])
    )
    if (name == "postprocess") {
      sched_call$stream <- pp_stream
      stage_cfg <- resolve_stage_job_config(scfg, "postprocess", stream = pp_stream)$merged
    } else if (name == "extract_rois") {
      sched_call$stream <- ex_stream
      stage_cfg <- resolve_stage_job_config(scfg, "extract_rois", stream = ex_stream)$merged
    } else {
      stage_cfg <- resolve_stage_job_config(scfg, name)$merged
    }
    tracking_args <- c(
      tracking_args,
      n_cpus = stage_cfg$ncores,
      wall_time = hours_to_dhms(stage_cfg$nhours),
      mem_total = stage_cfg$memgb,
      scheduler = scfg$compute_environment$scheduler
    )
    
    sched_args <- do.call(get_job_sched_args, sched_call)
    tracking_args$scheduler_options <- sched_args
    tracking_args <- enrich_job_tracking_args(
      scfg, tracking_args,
      stage = name,
      stream = if (name == "postprocess") pp_stream else if (name == "extract_rois") ex_stream else NULL,
      sub_id = sub_id,
      ses_id = if (session_level && has_ses) ses_id else NULL,
      job_role = if (name == "postprocess") "controller" else "subject",
      stdout_log = unname(env_variables["stdout_log"]),
      stderr_log = unname(env_variables["stderr_log"])
    )
    
    # determine the directory to use for the job submission
    if (session_level && has_ses) {
      # if it's a session-level process and we have a valid session-level input, use the session directory
      dir <- ifelse(name == "bids_conversion", sub_cfg$dicom_ses_dir[row_idx], sub_cfg$bids_ses_dir[row_idx])
    } else {
      # if it's a subject-level process or we don't have a valid session-level input, use the subject directory
      dir <- ifelse(name == "bids_conversion", sub_cfg$dicom_sub_dir[row_idx], sub_cfg$bids_sub_dir[row_idx])
    }
    
    # launch submission function -- these all follow the same input argument structure
    parent_txt <- if (!is.null(parent_ids) && length(parent_ids) > 0L) paste(parent_ids, collapse = ", ") else "<none>"
    to_log(lg, "debug", "submit_{name_tag} will run from {dir} with parent IDs: {parent_txt}")
    to_log(lg, "debug", "Launching submit_{name_tag} for subject: {sub_id}")
    args <- list(scfg, dir, sub_id, ses_id, env_variables, sched_script, sched_args, parent_ids, lg, tracking_sqlite_db, tracking_args)
    if (name == "postprocess") args$pp_stream <- pp_stream # populate the current postprocess config to run
    if (name == "extract_rois") args$ex_stream <- ex_stream # populate the current extract_rois config to run
    job_id <- do.call(glue("submit_{name}"), args)
    
    return(job_id)
  }

  to_log(lg, "info", "Processing subject {sub_id} with {nrow(sub_cfg)} sessions.")
  # to_log(lg, "info", "Processing steps: {glue_collapse(names(steps), sep = ', ')}")
  
  ## Handle BIDS conversion -- session-level
  n_inputs <- nrow(sub_cfg)
  
  # need unlist because NULL will be returned for jobs not submitted -- yielding a weird list of NULLs
  if (!is.null(attr(scfg, "conversion_stage", exact = TRUE))) {
    return(submit_step("bids_conversion", parent_ids = parent_ids))
  }
  # Shared preprocessing setup can proceed concurrently with direct conversion.
  conversion_parents <- if (!independent) parent_ids
  bids_conversion_ids <- unlist(lapply(seq_len(n_inputs), function(idx) {
    submit_step("bids_conversion", row_idx = idx, parent_ids = conversion_parents)
  }), use.names = FALSE)
  # A skipped downstream step must not drop an already-submitted conversion
  # from the final validation dependencies.
  result <- if (independent) as.character(bids_conversion_ids) else TRUE
  if (isTRUE(preflight_state$failed)) return(result)
  
  if (isTRUE(steps["bids_conversion"])) {
    if (!is.na(bids_sub_dir)) to_log(lg, "info", "BIDS directory: {bids_sub_dir}")

    # Use expected directory as input to subsequent steps, anticipating that conversion completes
    # and the expected directory is created. If conversion fails, the dependent jobs should automatically fail.
    bids_sub_dir <- rep(file.path(scfg$metadata$bids_directory, glue("sub-{sub_cfg$sub_id[1L]}")), n_inputs)
    bids_ses_dir <- if (multi_session) file.path(scfg$metadata$bids_directory, glue("sub-{sub_cfg$sub_id}"), glue("ses-{sub_cfg$ses_id}")) else rep(NA_character_, nrow(sub_cfg))
    
    # When bids_sub_dir and bids_ses_dir exist, do they match these expectations?
    extant_bids <- !is.na(sub_cfg$bids_sub_dir)
    if (!identical(sub_cfg$bids_sub_dir[extant_bids], bids_sub_dir[extant_bids])) {
      to_log(lg, "warn", "Exiting process_subject for {sub_id} because expected BIDS directory does not match: {bids_sub_dir}")
      return(result)
    }
    
    extant_bids_ses <- !is.na(sub_cfg$bids_ses_dir)
    if (multi_session && !identical(sub_cfg$bids_ses_dir[extant_bids_ses], bids_ses_dir[extant_bids_ses])) {
      to_log(lg, "warn", "Exiting process_subject for {sub_id} because expected BIDS session directory does not match: {bids_ses_dir[1L]}")
      return(result)
    }
    
  } else if (!checkmate::test_directory_exists(bids_sub_dir)) {
    to_log(lg, "warn", "Exiting process_subject for {sub_id} because expected BIDS directory does not exist: {bids_sub_dir}")
    return(result)
  }
  
  # N.B. Everything after BIDS conversion depends on the BIDS directory existing
  
  ## Handle MRIQC
  mriqc_id <- submit_step("mriqc", parent_ids = c(parent_ids, bids_conversion_ids))
  if (isTRUE(preflight_state$failed)) return(result)
  
  ## Handle fmriprep
  fmriprep_id <- submit_step("fmriprep", parent_ids = c(parent_ids, bids_conversion_ids))
  if (isTRUE(preflight_state$failed)) return(result)
  
  ## Handle aroma
  aroma_id <- submit_step("aroma", parent_ids = c(parent_ids, bids_conversion_ids, fmriprep_id))
  if (isTRUE(preflight_state$failed)) return(result)
  
  ## Handle postprocessing (session-level, multiple configs)
  postprocess_ids <- c()
  if (isTRUE(steps["postprocess"])) {
    # Completion evidence and input availability are different checks. Decide
    # whether to proceed before describing an exit or a missing marker.
    fmriprep_check <- NULL
    if (!isTRUE(steps["fmriprep"]) &&
        !is_external_path(scfg$metadata$fmriprep_directory, scfg$metadata$project_directory)) {
      fmriprep_check <- is_step_complete(scfg, sub_id, step_name = "fmriprep")
    }

    all_streams <- get_postprocess_stream_names(scfg)
    if (is.null(postprocess_streams)) {
      if (is.null(all_streams)) {
        stop("Cannot run postprocessing in submit_subject because no streams exist")
      } else {
        to_log(lg, "debug", "Running all postprocessing streams because postprocess_streams was NULL in process_subject")
        postprocess_streams <- all_streams # run all
      }
    }

    if (!isTRUE(steps["fmriprep"])) {
      input_dirs <- if (multi_session) {
        vapply(seq_len(n_inputs), function(idx) {
          ses_id <- sub_cfg$ses_id[idx]
          dir <- file.path(scfg$metadata$fmriprep_directory, glue("sub-{sub_id}"))
          if (!is.na(ses_id)) dir <- file.path(dir, glue("ses-{ses_id}"))
          dir
        }, character(1))
      } else {
        file.path(scfg$metadata$fmriprep_directory, glue("sub-{sub_id}"))
      }
      input_dirs <- unique(input_dirs[!is.na(input_dirs)])

      input_regexes <- vapply(postprocess_streams, function(pp_nm) {
        rx <- scfg$postprocess[[pp_nm]]$input_regex
        if (is.null(rx) || is.na(rx) || rx == "") {
          "desc:preproc suffix:bold"
        } else {
          rx
        }
      }, character(1), USE.NAMES = FALSE)

      has_inputs <- FALSE
      if (length(postprocess_streams) > 0L && length(input_dirs) > 0L) {
        for (dir in input_dirs) {
          if (!dir.exists(dir)) next
          for (rx in unique(input_regexes)) {
            pattern <- tryCatch(construct_bids_regex(rx), error = function(e) NULL)
            if (is.null(pattern)) {
              to_log(lg, "warn", "Invalid postprocess input_regex: {rx}")
              next
            }
            if (length(list.files(path = dir, pattern = pattern, recursive = TRUE, full.names = TRUE)) > 0L) {
              has_inputs <- TRUE
              break
            }
          }
          if (has_inputs) break
        }
      }

      if (!has_inputs) {
        input_dirs_txt <- if (length(input_dirs) > 0L) paste(input_dirs, collapse = ", ") else "<none>"
        rx_label <- paste(unique(input_regexes), collapse = "; ")
        to_log(lg, "warn", "Skipping postprocessing for {sub_id}: no fmriprep NIfTI inputs matched expected patterns in {input_dirs_txt} (patterns: {rx_label})")
      }

      if (!has_inputs) return(result)
      if (!is.null(fmriprep_check) && !isTRUE(fmriprep_check$complete)) {
        diagnostic <- postprocess_fmriprep_diagnostic(fmriprep_check)
        to_log(lg, diagnostic$level,
          "Proceeding with postprocessing for {sub_id} using matching NIfTI inputs; {diagnostic$reason}. Input availability does not establish successful fMRIPrep completion.")
      }
    }
    # loop over inputs and processing streams
    postprocess_ids <- unlist(lapply(seq_len(n_inputs), function(idx) {
      unlist(lapply(postprocess_streams, function(pp_nm) {
        submit_step("postprocess", row_idx = idx, parent_ids = c(parent_ids, bids_conversion_ids, fmriprep_id, aroma_id), pp_stream = pp_nm)
      }))
    }))
    if (isTRUE(preflight_state$failed)) return(result)
  }
  
  if (isTRUE(steps["extract_rois"])) {
    all_extract_streams <- get_extract_stream_names(scfg)
    if (is.null(extract_streams)) {
      if (is.null(all_extract_streams)) {
        stop("Cannot run ROI extraction in submit_subject because no extraction streams exist")
      } else {
        to_log(lg, "debug", "Running all ROI extraction streams because extract_streams was NULL in process_subject")
        extract_streams <- all_extract_streams # run all
      }
    }
    
    # loop over inputs and extraction streams
    extract_ids <- unlist(lapply(seq_len(n_inputs), function(idx) {
      unlist(lapply(extract_streams, function(ex_nm) {
        submit_step("extract_rois", row_idx = idx, parent_ids = c(parent_ids, bids_conversion_ids, fmriprep_id, aroma_id, postprocess_ids), ex_stream = ex_nm)
      }))
    }))
    
  }
  
  invisible(result)
}


#' Build shared HeuDiConv CLI options for preflight and conversion
#' @param scfg Project configuration.
#' @return Single command-line option string.
#' @noRd
heudiconv_options <- function(scfg) {
  options <- scfg$bids_conversion$cli_options
  options <- as.character(options)
  options <- options[!is.na(options) & nzchar(trimws(options))]
  # A second bare --bids overrides --bids notop in HeuDiConv. Preserve an
  # explicit BIDS option so workers can leave curated dataset metadata alone.
  if (isTRUE(attr(scfg, "per_participant", exact = TRUE))) {
    # Normalize old hand-written flags before adding the managed option once.
    options <- gsub("(^|[[:space:]])(-b|--bids)([[:space:]=]+notop)?(?=[[:space:]]|$)",
      " ", paste(options, collapse = " "), perl = TRUE)
    options <- trimws(gsub("[[:space:]]+", " ", options))
    options <- c(options[nzchar(options)], "--bids notop")
  } else if (!any(grepl("(^|[[:space:]])(-b|--bids)([[:space:]=]|$)", options))) {
    options <- c(options, "--bids")
  }
  if (isTRUE(scfg$bids_conversion$overwrite)) {
    return(set_cli_options(options, "--overwrite", collapse = TRUE))
  }
  paste(options, collapse = " ")
}

submit_bids_conversion <- function(scfg, sub_dir = NULL, sub_id = NULL, ses_id = NULL, env_variables = NULL, sched_script = NULL, sched_args = NULL, parent_ids = NULL, lg = NULL, tracking_sqlite_db = NULL, tracking_args = NULL) {
  # heudiconv  --files dicom/219/itbs/*/*.dcm -o Nifti -f Nifti/code/heuristic1.py -s 219 -ss itbs -c dcm2niix -b --minmeta --overwrite

  env_variables <- ensure_container_tmp_env(scfg, env_variables)
  env_variables <- c(
    env_variables,
    conversion_stage = attr(scfg, "conversion_stage", exact = TRUE),
    reuse_conversion = if (isTRUE(scfg$force) && is.null(attr(scfg, "retry_work_units"))) "0" else "1",
    heudiconv_container = scfg$compute_environment$heudiconv_container,
    loc_sub_dicoms = sub_dir,
    loc_bids_root = scfg$metadata$bids_directory,
    generation_evidence = attr(scfg, "validation_evidence", exact = TRUE),
    generation_id = attr(scfg, "bids_generation", exact = TRUE),
    heudiconv_heuristic = scfg$bids_conversion$heuristic_file,
    sub_id = sub_id,
    ses_id = ses_id
  )

  cli_options <- heudiconv_options(scfg)

  env_variables <- c(env_variables,
    cli_options = cli_options,
    heudiconv_clear_cache = if (isTRUE(scfg$bids_conversion$clear_cache)) "1" else "0"
  )

  job_id <- cluster_job_submit(sched_script,
    scheduler = scfg$compute_environment$scheduler,
    sched_args = sched_args, env_variables = env_variables,
    wait_jobs = parent_ids, echo = FALSE, 
    tracking_sqlite_db = tracking_sqlite_db, tracking_args = tracking_args
  )

  log_submission_command(lg, job_id, "bids_conversion job")

  return(job_id)

}

resolve_bids_validation_outfile <- function(outfile, log_directory) {
  checkmate::assert_string(outfile)
  checkmate::assert_string(log_directory)

  if (grepl("\\{\\{sub_id\\}\\}|\\{\\{ses_id\\}\\}", outfile)) {
    stop("bids_validation outfile no longer supports {{sub_id}} or {{ses_id}} placeholders.")
  }

  resolved <- outfile
  if (grepl("^~", resolved)) {
    resolved <- path.expand(resolved)
  }
  if (!grepl("^(/|[A-Za-z]:[\\\\/])", resolved)) {
    resolved <- file.path(log_directory, resolved)
  }

  normalizePath(resolved, winslash = "/", mustWork = FALSE)
}

submit_bids_validation <- function(scfg, sub_dir = NULL, outfile = NULL, env_variables = NULL, sched_script = NULL, sched_args = NULL, parent_ids = NULL, lg = NULL, tracking_sqlite_db = NULL, tracking_args = NULL) {
  resolved_outfile <- if (is.null(outfile)) scfg$bids_validation$outfile else outfile
  log_directory <- scfg$metadata$log_directory
  if (!checkmate::test_string(log_directory)) {
    stop("Cannot run BIDS validation without a valid metadata$log_directory.")
  }
  resolved_outfile <- resolve_bids_validation_outfile(
    outfile = resolved_outfile,
    log_directory = log_directory
  )
  out_dir <- dirname(resolved_outfile)
  if (!checkmate::test_directory_exists(out_dir)) {
    dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  }
  
  env_variables <- c(
    env_variables,
    BG_VALIDATION_REPORT_ONLY = if (isTRUE(attr(scfg, "per_participant"))) "1" else "0",
    complete_file = if (isTRUE(attr(scfg, "per_participant"))) paste0(resolved_outfile, "_complete"),
    bids_validator = scfg$compute_environment$bids_validator,
    bids_dir = sub_dir,
    outfile = resolved_outfile
  )

  job_id <- cluster_job_submit(sched_script,
    scheduler = scfg$compute_environment$scheduler,
    sched_args = sched_args, env_variables = env_variables,
    wait_jobs = parent_ids, echo = FALSE,
    wait_signal = if (isTRUE(attr(scfg, "per_participant"))) "afterany" else "afterok",
    tracking_sqlite_db = tracking_sqlite_db, tracking_args = tracking_args
  )

  log_submission_command(lg, job_id, "bids_validation job")

  return(job_id)
}

submit_fmriprep <- function(scfg, sub_dir = NULL, sub_id = NULL, ses_id = NULL, env_variables = NULL, sched_script = NULL, sched_args = NULL, parent_ids = NULL, lg = NULL, tracking_sqlite_db = NULL, tracking_args = NULL) {
  checkmate::assert_list(scfg)
  checkmate::assert_character(parent_ids, null.ok = TRUE)

  if (!validate_exists(scfg$compute_environment$fmriprep_container)) {
    #to_log(lg, "debug", "Unable to submit fmriprep for {sub_dir} because $compute_environment$fmriprep_container is missing.")
    warning("Unable to submit fmriprep for {sub_dir} because $compute_environment$fmriprep_container is missing.")
    return(NULL)
  }

  scfg <- ensure_aroma_output_space(scfg, require_aroma = isTRUE(scfg$aroma$enable), verbose = FALSE)

  # for the mem request, have fmriprep request a bit less than the job gets itself
  # https://neurostars.org/t/fmriprep-failing-on-hpc-via-singularity/26342/27
  cli_options <- set_cli_options(scfg$fmriprep$cli_options, c(
    if (isTRUE(attr(scfg, "per_participant")) ||
        !is.null(attr(scfg, "validation_evidence", exact = TRUE))) "--skip-bids-validation",
    glue("--nthreads {scfg$fmriprep$ncores}"),
    glue("--omp-nthreads {scfg$fmriprep$ncores}"),
    glue("--participant_label {sub_id}"),
    glue("-w {scfg$metadata$scratch_directory}"),
    glue("--fs-license-file {scfg$fmriprep$fs_license_file}"),
    glue("--output-spaces {trimws(scfg$fmriprep$output_spaces)}"),
    glue("--mem {format(max(4, scfg$fmriprep$memgb - 4)*1000, scientific=FALSE)}") # convert to MB
  ), collapse = TRUE)

  if (!checkmate::test_directory_exists(scfg$metadata$templateflow_home)) {
    to_log(lg, "debug", "Creating missing templateflow_home directory: {scfg$metadata$templateflow_home}")
    dir.create(scfg$metadata$templateflow_home, showWarnings = FALSE, recursive = TRUE)
  }

  env_variables <- ensure_container_tmp_env(scfg, env_variables)
  env_variables <- c(
    env_variables,
    fmriprep_container = scfg$compute_environment$fmriprep_container,
    sub_id = sub_id,
    ses_id = ses_id,
    loc_bids_root = scfg$metadata$bids_directory,
    generation_evidence = attr(scfg, "validation_evidence", exact = TRUE),
    generation_id = attr(scfg, "bids_generation", exact = TRUE),
    loc_mrproc_root = scfg$metadata$fmriprep_directory,
    loc_scratch = scfg$metadata$scratch_directory,
    templateflow_home = normalizePath(scfg$metadata$templateflow_home),
    fs_license_file = scfg$fmriprep$fs_license_file,
    cli_options = cli_options
  )

  job_id <- cluster_job_submit(sched_script,
    scheduler = scfg$compute_environment$scheduler,
    sched_args = sched_args, env_variables = env_variables,
    wait_jobs = parent_ids, echo = FALSE,
    tracking_sqlite_db = tracking_sqlite_db, tracking_args = tracking_args
  )

  log_submission_command(lg, job_id, "fmriprep job")

  return(job_id)
}


submit_mriqc <- function(scfg, sub_dir = NULL, sub_id = NULL, ses_id = NULL, env_variables = NULL, sched_script = NULL, sched_args = NULL, parent_ids = NULL, lg = NULL, tracking_sqlite_db = NULL, tracking_args = NULL) {
   if (!validate_exists(scfg$compute_environment$mriqc_container)) {
    message(glue("Skipping MRIQC in {sub_dir} because could not find MRIQC container {scfg$compute_environment$mriqc_container}"))
    return(NULL)
  }

  cli_options <- set_cli_options(scfg$mriqc$cli_options, c(
    glue("--nprocs {scfg$mriqc$ncores}"),
    glue("--omp-nthreads {scfg$mriqc$ncores}"),
    glue("--participant_label {sub_id}"),
    glue("-w {scfg$metadata$scratch_directory}"),
    glue("--mem-gb {scfg$mriqc$memgb}")
  ), collapse=TRUE)

  if (!checkmate::test_directory_exists(scfg$metadata$templateflow_home)) {
    to_log(lg, "debug", "Creating missing templateflow_home directory for MRIQC: {scfg$metadata$templateflow_home}")
    dir.create(scfg$metadata$templateflow_home, showWarnings = FALSE, recursive = TRUE)
  }

  env_variables <- ensure_container_tmp_env(scfg, env_variables)
  env_variables <- c(
    env_variables,
    mriqc_container = scfg$compute_environment$mriqc_container,
    sub_id = sub_id,
    ses_id = ses_id,
    loc_bids_root = scfg$metadata$bids_directory,
    generation_evidence = attr(scfg, "validation_evidence", exact = TRUE),
    generation_id = attr(scfg, "bids_generation", exact = TRUE),
    loc_mriqc_root = scfg$metadata$mriqc_directory,
    loc_scratch = scfg$metadata$scratch_directory,
    templateflow_home = normalizePath(scfg$metadata$templateflow_home),
    cli_options = cli_options
  )

  job_id <- cluster_job_submit(sched_script,
    scheduler = scfg$compute_environment$scheduler,
    sched_args = sched_args, env_variables = env_variables,
    wait_jobs = parent_ids, echo = FALSE,
    tracking_sqlite_db = tracking_sqlite_db, tracking_args = tracking_args
  )

  log_submission_command(lg, job_id, "mriqc job")

  return(job_id)
}

submit_aroma <- function(scfg, sub_dir = NULL, sub_id = NULL, ses_id = NULL, env_variables = NULL, sched_script = NULL, sched_args = NULL, parent_ids = NULL, lg = NULL, tracking_sqlite_db = NULL, tracking_args = NULL) {
   if (!validate_exists(scfg$compute_environment$aroma_container)) {
    message(glue("Skipping AROMA in {sub_dir} because could not find AROMA container {scfg$compute_environment$aroma_container}"))
    return(NULL)
  }

  if (!isTRUE(scfg$aroma$enable)) {
    message(glue("Skipping AROMA in {sub_dir} because AROMA is disabled"))
    return(NULL)
  }

  # for now, inherit key options from fmriprep rather than asking user to respecify
  # https://fmripost-aroma.readthedocs.io/latest/usage.html

  cli_options <- set_cli_options(scfg$aroma$cli_options, c(
    glue("--nthreads {scfg$aroma$ncores}"),
    glue("--omp-nthreads {scfg$aroma$ncores}"),
    glue("--participant_label {sub_id}"),
    glue("-w {scfg$metadata$scratch_directory}"),
    glue("--mem {scfg$aroma$memgb*1000}"), # convert to MB
    glue("--derivatives fmriprep={scfg$metadata$fmriprep_directory}")
  ), collapse = TRUE)

  cleanup <- isTRUE(scfg$aroma$cleanup)
  auto_added_aroma <- isTRUE(scfg$fmriprep$auto_added_aroma_space)
  if (cleanup && !auto_added_aroma && !is.null(scfg$fmriprep$output_spaces) &&
      grepl("MNI152NLin6Asym:res-2", scfg$fmriprep$output_spaces, fixed = TRUE)) {
    msg <- "AROMA cleanup requested but will not occur because MNI152NLin6Asym:res-2 is in fmriprep --output-spaces."
    if (!is.null(lg)) to_log(lg, "warn", msg) else warning(msg)
    cleanup <- FALSE
  }

  env_variables <- ensure_container_tmp_env(scfg, env_variables)
  env_variables <- c(
    env_variables,
    aroma_container = scfg$compute_environment$aroma_container,
    sub_id = sub_id,
    ses_id = ses_id,
    loc_bids_root = scfg$metadata$bids_directory,
    generation_evidence = attr(scfg, "validation_evidence", exact = TRUE),
    generation_id = attr(scfg, "bids_generation", exact = TRUE),
    loc_mrproc_root = scfg$metadata$fmriprep_directory,
    loc_scratch = scfg$metadata$scratch_directory,
    cli_options = cli_options,
    aroma_cleanup = as.integer(cleanup)
  )

  job_id <- cluster_job_submit(sched_script,
    scheduler = scfg$compute_environment$scheduler,
    sched_args = sched_args, env_variables = env_variables,
    wait_jobs = parent_ids, echo = FALSE,
    tracking_sqlite_db = tracking_sqlite_db, tracking_args = tracking_args
  )

  log_submission_command(lg, job_id, "aroma job")

  return(job_id)
}

submit_postprocess <- function(scfg, sub_dir = NULL, sub_id = NULL, ses_id = NULL, env_variables = NULL, 
sched_script = NULL, sched_args = NULL, parent_ids = NULL, lg = NULL, pp_stream = NULL, tracking_sqlite_db = NULL, tracking_args = NULL) {
  if (is.null(pp_stream)) stop("Cannot submit a postprocessing job without specifying a pp_stream")

  postprocess_rscript <- system.file("postprocess_cli.R", package = "BrainGnomes")
  postprocess_image_sched_script <- get_job_script(scfg, "postprocess_image")
  postprocess_sentinel_sched_script <- get_job_script(scfg, "postprocess_sentinel", subject_suffix = FALSE)

  # postprocessing
  input_dir <- file.path(scfg$metadata$fmriprep_directory, glue("sub-{sub_id}")) # populate the location of this sub/ses dir into the config to pass on as CLI
  if (!is.null(ses_id) && !is.na(ses_id)) input_dir <- file.path(input_dir, glue("ses-{ses_id}")) # add session subdir if relevant
  out_dir <- file.path(scfg$metadata$postproc_directory, glue("sub-{sub_id}"))
  if (!is.null(ses_id) && !is.na(ses_id)) out_dir <- file.path(out_dir, glue("ses-{ses_id}"))

  # pull the requested postprocessing stream from the broader list
  pp_job_cfg <- scfg$postprocess[[pp_stream]]
  pp_cfg <- pp_job_cfg
  pp_scfg <- scfg
  pp_scfg$postprocess <- pp_job_cfg
  # Concurrency limit for per-subject image array jobs (default 4)
  max_concurrent_images <- pp_cfg$max_concurrent_images
  if (is.null(max_concurrent_images) || !is.numeric(max_concurrent_images) || max_concurrent_images < 1) {
    max_concurrent_images <- 4L
  }
  if (isTRUE(scfg$force)) pp_cfg$overwrite <- TRUE # overwrite existing postprocessed files
  pp_cfg$fsl_img <- scfg$compute_environment$fsl_container
  pp_cfg$input_regex <- construct_bids_regex(pp_cfg$input_regex)
  pp_cfg$output_dir <- out_dir
  pp_cfg$scratch_directory <- scfg$metadata$scratch_directory
  pp_cfg$project_name <- scfg$metadata$project_name
  # drop postproc scheduling arguments from fields before converting to cli argument string for postprocess_cli.R
  pp_cfg$nhours <- pp_cfg$ncores <- pp_cfg$cli_options <- pp_cfg$sched_args <- pp_cfg$sched_args <- NULL
  postprocess_cli <- nested_list_to_args(pp_cfg, collapse = TRUE) # create command line for calling postprocessing R script

  env_variables <- ensure_container_tmp_env(scfg, env_variables)
  env_variables <- c(
    env_variables,
    sub_id = sub_id,
    ses_id = ses_id,
    postprocess_cli = postprocess_cli,
    postprocess_rscript = postprocess_rscript,
    input_dir = input_dir, # postprocess_subject.sbatch will figure out files to postprocess using input and input_regex
    input_regex = pp_cfg$input_regex,
    postprocess_image_sched_script = postprocess_image_sched_script,
    max_concurrent_images = as.character(max_concurrent_images),
    sched_args = sched_args, # pass through to child processes
    stream_name = pp_stream,
    out_dir = out_dir
  )

  generation <- attr(scfg, "bids_generation", exact = TRUE)
  parent_jid <- if (!is.null(generation)) generation_allocation(tracking_sqlite_db, generation,
    "postprocess", tracking_args$unit_key, "controller")
  if (is.null(parent_jid)) parent_jid <- cluster_job_submit(sched_script,
    scheduler = scfg$compute_environment$scheduler,
    sched_args = sched_args, env_variables = env_variables,
    wait_jobs = parent_ids, echo = FALSE,
    tracking_sqlite_db = tracking_sqlite_db, tracking_args = tracking_args
  )

  log_submission_command(lg, parent_jid, glue("postprocess stream {pp_stream} parent job"))

  # Submit sentinel from R so its job ID is available for downstream dependencies.
  # The sentinel initially depends on afterany:parent_jid (safety net if parent crashes
  # before submitting the array). The parent shell script will update the sentinel's
  # dependency to afterany:array_jid via scontrol update / qalter once the array is submitted.
  if (checkmate::test_string(parent_jid) && nzchar(parent_jid)) {
    sentinel_cfg <- resolve_stage_job_config(scfg, "postprocess_sentinel", stream = pp_stream)$merged
    sentinel_stdout <- as.character(glue("{scfg$metadata$log_directory}/sub-{sub_id}/postprocess_{pp_stream}_sentinel_jobid-%j.out"))
    sentinel_stderr <- as.character(glue("{scfg$metadata$log_directory}/sub-{sub_id}/postprocess_{pp_stream}_sentinel_jobid-%j.err"))

    sentinel_sched_args <- get_job_sched_args(
      scfg,
      job_name = "postprocess_sentinel",
      stream = pp_stream,
      jobid_str = as.character(glue("postprocess_{pp_stream}_sentinel")),
      stdout_log = sentinel_stdout,
      stderr_log = sentinel_stderr
    )

    sentinel_env <- c(
      env_variables[names(env_variables) != "sched_args"],
      postprocess_bids_desc = pp_cfg$bids_desc,
      parent_job_id = parent_jid
    )

    sentinel_tracking_args <- tracking_args
    sentinel_tracking_args$job_name <- glue("postprocess_{pp_stream}_sentinel")
    sentinel_tracking_args$n_cpus <- sentinel_cfg$ncores
    sentinel_tracking_args$wall_time <- hours_to_dhms(sentinel_cfg$nhours)
    sentinel_tracking_args$mem_total <- sentinel_cfg$memgb
    sentinel_tracking_args$scheduler <- scfg$compute_environment$scheduler
    sentinel_tracking_args$scheduler_options <- sentinel_sched_args
    sentinel_tracking_args <- enrich_job_tracking_args(
      scfg, sentinel_tracking_args,
      stage = "postprocess", stream = pp_stream,
      sub_id = sub_id,
      ses_id = if (!is.null(ses_id) && !is.na(ses_id)) ses_id else NULL,
      job_role = "sentinel",
      stdout_log = sentinel_stdout,
      stderr_log = sentinel_stderr
    )

    sentinel_jid <- cluster_job_submit(
      postprocess_sentinel_sched_script,
      scheduler = scfg$compute_environment$scheduler,
      sched_args = sentinel_sched_args,
      env_variables = sentinel_env,
      wait_jobs = parent_jid,
      wait_signal = "afterany",
      echo = FALSE,
      tracking_sqlite_db = tracking_sqlite_db,
      tracking_args = sentinel_tracking_args
    )

    log_submission_command(lg, sentinel_jid, glue("postprocess stream {pp_stream} sentinel job"))

    if (checkmate::test_string(sentinel_jid) && nzchar(sentinel_jid)) {
      ses_suffix <- if (!is.null(ses_id) && !is.na(ses_id)) glue("_ses-{ses_id}") else ""
      # Pass sentinel_jid back to the parent shell script via a known file path
      # so the parent can update the sentinel's dependency after submitting the array.
      sentinel_jid_file <- file.path(
        scfg$metadata$log_directory, glue("sub-{sub_id}"),
        glue(".postprocess_{pp_stream}{ses_suffix}_sentinel_jid")
      )
      writeLines(sentinel_jid, sentinel_jid_file)

      # Return sentinel_jid — downstream steps depend on the sentinel, not the parent
      return(sentinel_jid)
    }
  }

  # Fallback: if sentinel submission failed, return parent_jid
  return(parent_jid)
}


submit_extract_rois <- function(
    scfg, sub_dir = NULL, sub_id = NULL, ses_id = NULL, env_variables = NULL,
    sched_script = NULL, sched_args = NULL, parent_ids = NULL, lg = NULL, ex_stream = NULL,
    tracking_sqlite_db = NULL, tracking_args = NULL) {
  
  if (is.null(ex_stream)) stop("Cannot submit an ROI extraction job without specifying an ex_stream")

  extract_rscript <- system.file("extract_cli.R", package = "BrainGnomes")
  extract_sched_script <- get_job_script(scfg, "extract_rois")

  input_dir <- file.path(scfg$metadata$postproc_directory, glue("sub-{sub_id}")) # populate the location of this sub/ses dir into the config to pass on as CLI
  if (!is.null(ses_id) && !is.na(ses_id)) input_dir <- file.path(input_dir, glue("ses-{ses_id}")) # add session subdir if relevant

  # pull the requested extraction stream from the broader list
  ex_cfg <- scfg$extract_rois[[ex_stream]]
  if (!is.null(ex_cfg$input_regex)) {
    msg <- "extract_rois/input_regex is ignored by run_project; inputs are derived from postprocess streams."
    if (!is.null(lg)) {
      to_log(lg, "warn", msg)
    } else {
      warning(msg, call. = FALSE)
    }
  }
  if (isTRUE(scfg$force)) ex_cfg$overwrite <- TRUE # enable overwrite of ROIs if force=TRUE

  # Every extraction stream can pull from one or more postprocessing streams.
  # Flatten the sources into aligned vectors, repeating a stream's output
  # description if that stream supplies more than one input specification.
  input_sources <- lapply(ex_cfg$input_streams, function(stream) {
    stream_cfg <- scfg$postprocess[[stream]]
    if (is.null(stream_cfg)) {
      stop("Cannot find postprocessing input stream: ", stream, call. = FALSE)
    }
    input_regex <- stream_cfg$input_regex
    if (is.null(input_regex)) input_regex <- "desc:preproc suffix:bold"
    if (!checkmate::test_character(input_regex, min.len = 1L, any.missing = FALSE)) {
      stop("Postprocessing stream '", stream, "' has an invalid input_regex.", call. = FALSE)
    }
    if (!checkmate::test_string(stream_cfg$bids_desc)) {
      stop("Postprocessing stream '", stream, "' has an invalid bids_desc.", call. = FALSE)
    }

    list(
      input_regex = input_regex,
      bids_desc = rep(stream_cfg$bids_desc, length(input_regex))
    )
  })
  ex_cfg$input_regex <- unlist(
    lapply(input_sources, `[[`, "input_regex"),
    use.names = FALSE
  )
  ex_cfg$bids_desc <- unlist(
    lapply(input_sources, `[[`, "bids_desc"),
    use.names = FALSE
  )

  # drop extraction scheduling arguments from fields before converting to cli argument string for extract_cli.R
  ex_cfg$nhours <- ex_cfg$ncores <- ex_cfg$cli_options <- ex_cfg$sched_args <- ex_cfg$memgb <- NULL
  ex_cfg$input <- input_dir
  ex_cfg$out_dir <- scfg$metadata$rois_directory
  extract_cli <- nested_list_to_args(ex_cfg, collapse = TRUE) # create command line for calling extraction R script

  env_variables <- c(
    env_variables,
    loc_postproc_root = scfg$metadata$postproc_directory,
    sub_id = sub_id,
    ses_id = ses_id,
    extract_cli = extract_cli,
    extract_rscript = extract_rscript,
    extract_sched_script = extract_sched_script,
    stream_name = ex_stream
  )

  job_id <- cluster_job_submit(sched_script,
    scheduler = scfg$compute_environment$scheduler,
    sched_args = sched_args, env_variables = env_variables,
    wait_jobs = parent_ids, echo = FALSE,
    tracking_sqlite_db = tracking_sqlite_db, tracking_args = tracking_args
  )

  log_submission_command(lg, job_id, glue("ROI extraction stream {ex_stream} job"))

  return(job_id)
}
