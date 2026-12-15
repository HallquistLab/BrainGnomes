#' Determine whether selected conversions feed a validated generation
#' @param steps Selected stage names or named logical pipeline stages.
#' @return Whether a downstream consumer was requested with conversion.
#' @noRd
needs_bids_gate <- function(steps) {
  if (is.logical(steps)) steps <- names(steps)[steps]
  "bids_conversion" %in% steps &&
    any(steps %in% c("mriqc", "fmriprep", "aroma", "postprocess", "extract_rois"))
}

#' List active stages for setup and whole-configuration validation
#' @param scfg Project configuration.
#' @return Enabled pipeline stage names, possibly empty.
#' @noRd
enabled_project_steps <- function(scfg) {
  stages <- supported_project_steps()
  stages[vapply(stages, function(stage) isTRUE(scfg[[stage]]$enable), logical(1))]
}

#' Resolve when preprocessing starts for this request
#' @param scfg Project configuration.
#' @param steps Selected stage names or named logical pipeline stages.
#' @return Start policy for combined runs, or NULL for standalone stages.
#' @noRd
preprocessing_start <- function(scfg, steps) {
  if (!needs_bids_gate(steps)) return(NULL)
  start <- scfg$bids_conversion$preprocessing_start
  legacy <- scfg$bids_conversion$cohort_publication
  checkmate::assert_flag(legacy, null.ok = TRUE)
  if (!is.null(start)) {
    checkmate::assert_choice(start, c("after_all", "per_participant"))
    if (!is.null(legacy)) {
      stop("Remove bids_conversion.cohort_publication when setting bids_conversion.preprocessing_start.",
        call. = FALSE)
    }
    return(start)
  }
  # Never turn an old explicit opt-out into permission for concurrent writes.
  if (isFALSE(legacy)) "legacy" else "after_all"
}

#' Resolve private staging for the actual request, including partial runs and retries
#' @param scfg Project configuration.
#' @param steps Selected stage names or named logical pipeline stages.
#' @return Whether this request should stage and publish conversions together.
#' @noRd
uses_cohort_publication <- function(scfg, steps) {
  if (is.logical(steps)) steps <- names(steps)[steps]
  if (!"bids_conversion" %in% steps) return(FALSE)
  if (needs_bids_gate(steps)) return(identical(preprocessing_start(scfg, steps), "after_all"))
  isTRUE(scfg$bids_conversion$cohort_publication)
}

#' Describe the preprocessing schedule in setup and run previews
#' @param start Resolved preprocessing start policy.
#' @return One user-facing explanation, or NULL for standalone stages.
#' @noRd
preprocessing_start_summary <- function(start) {
  if (is.null(start)) return(NULL)
  switch(start,
    after_all = "Preprocessing waits for all conversions to finish and the combined BIDS dataset to pass validation.",
    per_participant = paste("Preprocessing starts when each participant's selected sessions are ready.",
      "Shared metadata stays unchanged. Validation runs after all conversions and does not block preprocessing."),
    legacy = "This project uses an older setting that locks the BIDS dataset during each conversion."
  )
}

#' Check that independent conversions have a prepared dataset description
#' @param scfg Project configuration.
#' @return NULL invisibly, or an actionable error before scheduling work.
#' @noRd
check_prepared_bids <- function(scfg) {
  path <- file.path(scfg$metadata$bids_directory, "dataset_description.json")
  description <- if (checkmate::test_file_exists(path, access = "r")) {
    tryCatch(jsonlite::read_json(path), error = function(e) NULL)
  }
  if (!is.list(description) || !all(vapply(c("Name", "BIDSVersion"), function(key) {
    value <- description[[key]]
    checkmate::test_string(value) && nzchar(trimws(value))
  }, logical(1)))) {
    stop("Starting preprocessing per participant requires an existing BIDS dataset. ",
      "Supply a readable dataset_description.json with Name and BIDSVersion, ",
      "or choose preprocessing_start = 'after_all' to build the dataset first.", call. = FALSE)
  }
  invisible(NULL)
}

#' Verify Python runtime required by cohort BIDS publication
#'
#' Checks that `python3` is available on `PATH` and meets the minimum version
#' required by `inst/bids_generation.py`.
#'
#' @param min_version Character scalar minimum Python version (default `"3.9"`).
#' @return Detected Python version string, invisibly. Errors if `python3` is
#'   missing, cannot run, or is older than `min_version`.
#' @noRd
check_cohort_python_runtime <- function(min_version = "3.9") {
  py <- unname(Sys.which("python3"))
  if (!nzchar(py)) {
    stop("Waiting for all conversions requires python3 (>= ", min_version, ") on PATH.", call. = FALSE)
  }
  out <- suppressWarnings(tryCatch(
    system2(
      py,
      c("-c", shQuote("import fcntl, platform; print(platform.python_version())")),
      stdout = TRUE, stderr = TRUE
    ),
    error = function(e) structure(conditionMessage(e), status = 1L)
  ))
  status <- attr(out, "status")
  version <- if (length(out) >= 1L) trimws(out[[1L]]) else ""
  if ((!is.null(status) && status != 0L) || !grepl("^[0-9]+\\.[0-9]+", version)) {
    stop(
      "Waiting for all conversions requires POSIX fcntl and python3 (>= ",
      min_version, "): ", paste(out, collapse = " "),
      call. = FALSE
    )
  }
  if (utils::compareVersion(version, min_version) < 0L) {
    stop(
      "Waiting for all conversions requires python3 >= ", min_version,
      " (found ", version, " at ", py, ").",
      call. = FALSE
    )
  }
  invisible(version)
}

#' Find the previously dispatched controller for a generation after a requeue
#' @param db Tracking database.
#' @param generation Run identity.
#' @param stage Controller or validator stage.
#' @param unit_key Optional exact unit for a downstream submission.
#' @param role Optional downstream job role.
#' @param with_contract Attach the durable contract ID when recovering a staged conversion.
#' @return Accepted allocation ID, or NULL when this stage has not been dispatched.
#' @noRd
generation_allocation <- function(db, generation, stage, unit_key = NULL, role = NULL, with_contract = FALSE) {
  if (!checkmate::test_file_exists(db)) return(NULL)
  con <- tracking_db_connect(db)
  on.exit(DBI::dbDisconnect(con))
  if (!DBI::dbExistsTable(con, "job_submission_attempts")) return(NULL)
  rows <- DBI::dbGetQuery(con, paste("SELECT submission_state, scheduler_job_id, contract_id FROM job_submission_attempts",
    "WHERE run_id=? AND json_extract(tracking_metadata,'$.stage')=?",
    "AND submission_state IN ('ACCEPTED','UNKNOWN','SUBMITTING')",
    if (!is.null(unit_key)) "AND unit_key=? AND job_role=?"), params = c(list(generation, stage),
      if (!is.null(unit_key)) list(unit_key, role)))
  if (!nrow(rows)) return(NULL)
  if (nrow(rows) != 1L || rows$submission_state != "ACCEPTED") {
    stop("Unconfirmed ", stage, " submission for generation ", generation)
  }
  if (with_contract) return(structure(rows$scheduler_job_id, contract_id = rows$contract_id))
  rows$scheduler_job_id
}

#' Submit a run-scoped generation controller
#' @param plan Frozen submission plan.
#' @param phase Publication or downstream release.
#' @param parents Scheduler allocations which must have settled.
#' @return Scheduler allocation ID.
#' @noRd
submit_generation_controller <- function(plan, phase, parents) {
  scfg <- plan$scfg
  existing <- generation_allocation(scfg$metadata$sqlite_db, plan$generation, phase)
  if (!is.null(existing)) return(existing)
  phase_cfg <- resolve_stage_job_config(scfg, phase)$merged
  stdout <- file.path(plan$run, paste0(phase, "-%j.out"))
  stderr <- file.path(plan$run, paste0(phase, "-%j.err"))
  args <- get_job_sched_args(scfg, phase, stdout_log = stdout, stderr_log = stderr)
  tracking <- enrich_job_tracking_args(scfg, list(
    sequence_id = plan$generation,
    job_name = paste(phase, plan$generation, sep = "_"),
    cohort_subjects = paste(unique(plan$subjects$sub_id), collapse = ","),
    n_nodes = 1L,
    n_cpus = phase_cfg$ncores,
    wall_time = hours_to_dhms(phase_cfg$nhours),
    mem_total = phase_cfg$memgb,
    scheduler = scfg$compute_environment$scheduler,
    scheduler_options = args
  ), phase, job_role = "controller", stdout_log = stdout, stderr_log = stderr)
  cluster_job_submit(system.file("bids_generation_controller.R", package = "BrainGnomes"),
    scheduler = scfg$compute_environment$scheduler, sched_args = args, wait_jobs = parents,
    wait_signal = "afterany", echo = FALSE, fail_on_error = TRUE,
    env_variables = c(generation_plan = plan$path, generation_phase = phase),
    tracking_sqlite_db = scfg$metadata$sqlite_db, tracking_args = tracking)
}

#' Submit selected raw conversions and freeze the evidence needed by the publisher
#'
#' @details Cohort publication builds read-only generation views and reuses
#'   staged conversions using same-filesystem hard links rather than copying
#'   canonical imaging files. External writers must replace files by rename
#'   under the canonical BIDS lock or write to a separate BIDS root.
#' @param scfg Project configuration.
#' @param subjects Selected raw and BIDS rows.
#' @param steps Requested stages.
#' @param sequence_id Run identity.
#' @param parent_ids Shared downstream prerequisites.
#' @param postprocess_streams Requested postprocessing streams.
#' @param extract_streams Requested extraction streams.
#' @param permission_check_cache Shared preflight memoization environment.
#' @return Selected subjects invisibly.
#' @noRd
submit_bids_generation <- function(scfg, subjects, steps, sequence_id, parent_ids,
                                   postprocess_streams, extract_streams, permission_check_cache) {
  if (is.null(sequence_id)) sequence_id <- uuid::UUIDgenerate()
  root <- normalizePath(scfg$metadata$bids_directory, mustWork = TRUE)
  state <- file.path(dirname(root), paste0(".", basename(root), ".braingnomes"))
  run <- file.path(scfg$metadata$log_directory, "runs", sequence_id)
  dir.create(run, recursive = TRUE, showWarnings = FALSE)
  path <- file.path(run, "bids-generation.rds")
  db <- scfg$metadata$sqlite_db
  reconcile_worker_status(db, run_id = sequence_id)
  if (file.exists(path)) {
    prior <- readRDS(path)
    if (!identical(prior$subjects, subjects) || !identical(prior$steps, steps) ||
        !identical(prior$root, root)) stop("Conflicting selection for existing generation ", sequence_id)
    parents <- unlist(lapply(prior$units, "[[", "job"), use.names = FALSE)
    submit_generation_controller(prior, "bids_publication", parents)
    return(invisible(subjects))
  }
  stage <- file.path(state, sequence_id, "conversions")
  if (!dir.exists(stage) && !dir.create(stage, recursive = TRUE)) stop("Cannot create BIDS staging directory")
  attr(scfg, "conversion_stage") <- stage
  only_conversion <- steps
  only_conversion[] <- names(steps) == "bids_conversion"
  retry <- attr(scfg, "retry_work_units", exact = TRUE)
  parents <- NULL
  units <- vector("list", nrow(subjects))
  for (i in seq_len(nrow(subjects))) {
    row <- subjects[i, , drop = FALSE]
    has_session <- !is.na(row$ses_id) && nzchar(row$ses_id)
    suffix <- if (has_session) paste0("_ses-", row$ses_id) else ""
    raw <- if (has_session) row$dicom_ses_dir else row$dicom_sub_dir
    marker <- file.path(scfg$metadata$log_directory, paste0("sub-", row$sub_id),
      paste0(".bids_conversion_sub-", row$sub_id, suffix, "_complete"))
    info <- list(sub_id = row$sub_id, ses_id = if (has_session) row$ses_id else NULL,
      marker = marker, route = "existing")
    selected <- retry_includes_unit(retry, "bids_conversion", row$sub_id, row$ses_id, NA_character_)
    has_raw <- selected && !is.na(raw) && nzchar(raw)
    key <- tracking_unit_key("bids_conversion", sub_id = row$sub_id, ses_id = row$ses_id)
    job <- if (has_raw) generation_allocation(db, sequence_id, "bids_conversion", key,
      "subject", with_contract = TRUE)
    if (has_raw && (!is.null(job) || isTRUE(scfg$force) ||
        !is_step_complete(scfg, row$sub_id, row$ses_id, "bids_conversion")$complete)) {
      info$route <- "conversion"
      if (is.null(job)) job <- process_subject(scfg, row, only_conversion, sequence_id = sequence_id,
        permission_check_cache = permission_check_cache)
      if (is.character(job) && length(job) == 1L && !is.null(attr(job, "contract_id"))) {
        info$job <- as.character(job)
        info$attempt <- attr(job, "contract_id")
        parents <- c(parents, info$job)
      }
    }
    units[[i]] <- info
  }
  plan <- list(scfg = scfg, subjects = subjects, steps = steps, generation = sequence_id,
    run = run, path = path, root = root, stage = stage,
    units = units, parent_ids = parent_ids, postprocess_streams = postprocess_streams,
    extract_streams = extract_streams, gated = needs_bids_gate(steps))
  assert_provenance_metadata(plan, "BIDS generation plan")
  tmp <- tempfile(".bids-generation-", tmpdir = run)
  on.exit(unlink(tmp), add = TRUE)
  saveRDS(plan, tmp)
  if (!file.link(tmp, path) && !identical(readRDS(path)$units, units)) {
    stop("Conflicting conversion attempts for existing generation ", sequence_id)
  }
  submit_generation_controller(plan, "bids_publication", parents)
  invisible(subjects)
}

#' Publish a settled run or dispatch consumers of its validated snapshot
#' @param plan Frozen run configuration, exact input units and scheduler attempts.
#' @param phase Controller stage.
#' @return NULL invisibly.
#' @noRd
run_generation_controller <- function(plan, phase) {
  scfg <- plan$scfg
  db <- scfg$metadata$sqlite_db
  debug_mode <- isTRUE(scfg$debug)
  validation <- file.path(plan$run, "bids-validated")
  if (!debug_mode) reconcile_worker_status(db, run_id = plan$generation)
  if (phase == "bids_publication") {
    if (debug_mode) {
      # Debug runs must never mutate canonical BIDS or write completion markers.
      message("Running bids_publication in debug mode; skipping canonical BIDS publication.")
      eligible <- unique(as.character(plan$subjects$sub_id))
      eligible <- eligible[!is.na(eligible) & nzchar(eligible)]
      write_json_atomic(list(
        generation = plan$generation,
        dataset = plan$root,
        eligible = I(eligible),
        rejected = setNames(list(), character()),
        debug = TRUE
      ), file.path(plan$run, "publication.json"))
    } else {
      con <- tracking_db_connect(db)
      on.exit(DBI::dbDisconnect(con))
      attempts <- vapply(plan$units, function(unit) value_or_default(unit$attempt, NA_character_), "")
      if (DBI::dbExistsTable(con, "job_tracking")) {
        # Scope both queries by generation so a large selection cannot exceed
        # SQLite's bound parameter limit. Only exact frozen attempts are eligible.
        identity <- intersect(c("last_restart", "last_execution"), DBI::dbListFields(con, "job_tracking"))
        rows <- DBI::dbGetQuery(con, paste(
          "SELECT job_id, contract_id, unit_key, job_role, scheduler, status, scheduler_terminal_state",
          if (length(identity)) paste(",", paste(identity, collapse = ", ")) else "",
          "FROM job_tracking WHERE sequence_id=? AND stage='bids_conversion'"
        ), params = list(plan$generation))
        pending <- rows[!is.na(rows$contract_id) & rows$contract_id %in% attempts & pending_tracked_job_rows(rows), , drop = FALSE]
        if (nrow(pending)) reconcile_tracked_jobs(db, dry_run = FALSE, jobs = pending)
        has_exec <- "last_execution" %in% DBI::dbListFields(con, "job_tracking")
        instance_sql <- if (has_exec) "j.last_execution" else "NULL"
        completed <- DBI::dbGetQuery(con, paste(
          "SELECT j.contract_id,", instance_sql, "AS instance FROM job_tracking j",
          "WHERE j.sequence_id=? AND j.stage='bids_conversion' AND j.status='COMPLETED'"
        ), params = list(plan$generation))
        matched <- match(attempts, completed$contract_id)
        for (i in which(!is.na(attempts) & !is.na(matched))) {
          unit <- plan$units[[i]]
          instance <- completed$instance[matched[i]]
          # An orphaned directory may belong to an earlier restart. Only
          # a committed worker update or verified recovery selects a stage.
          if (!checkmate::test_string(instance, min.chars = 1L)) next
          plan$units[[i]]$execution <- instance
          plan$units[[i]]$successful <- TRUE
          plan$units[[i]]$stage <- file.path(plan$stage, unit$attempt, instance)
        }
      }
      input <- file.path(plan$run, "publish-input.json")
      jsonlite::write_json(list(root = plan$root, generation = plan$generation,
        overwrite = isTRUE(scfg$bids_conversion$overwrite), gated = plan$gated, units = plan$units),
        input, auto_unbox = TRUE, null = "null")
      tool <- system.file("bids_generation.py", package = "BrainGnomes")
      status <- system2("python3", c(shQuote(tool), "publish", shQuote(input)))
      if (status != 0L) stop("BIDS publication failed. See publisher log and journal.")
    }
  }
  result <- jsonlite::read_json(file.path(plan$run, "publication.json"), simplifyVector = TRUE)
  if (!identical(result$generation, plan$generation)) stop("Unexpected BIDS generation")
  if (!debug_mode && isTRUE(result$debug)) {
    stop("Debug publication cannot authorize non-debug generation ", plan$generation)
  }
  if (length(result$rejected)) warning("BIDS inputs quarantined for sub-",
    paste(names(result$rejected), collapse = ", sub-"), ". See publication.json.", call. = FALSE)
  if (!length(result$eligible)) stop("No selected participants were eligible for publication")
  if (!plan$gated) return(invisible(NULL))
  scfg$metadata$bids_directory <- result$dataset
  attr(scfg, "conversion_stage") <- NULL
  attr(scfg, "bids_generation") <- plan$generation
  attr(scfg, "cohort_subjects") <- paste(result$eligible, collapse = ",")
  attr(scfg, "validation_evidence") <- validation
  if (phase == "bids_publication") {
    validator <- generation_allocation(db, plan$generation, "bids_validation")
    if (is.null(validator)) {
      validator <- run_bids_validation(scfg, file.path(plan$run, "bids-validation.html"),
        sequence_id = plan$generation)
    }
    submit_generation_controller(plan, "bids_release", as.character(validator))
  } else if (phase == "bids_release") {
    if (!debug_mode) {
      if (!file.exists(validation) || !identical(readLines(validation), plan$generation)) {
        stop("Validation did not authorize generation ", plan$generation)
      }
    } else if (!isTRUE(result$debug)) {
      stop("Debug release requires a debug publication record for generation ", plan$generation)
    }
    validator <- generation_allocation(db, plan$generation, "bids_validation")
    if (is.null(validator) || !identical(get_tracked_job_status(validator, sqlite_db = db)$status, "COMPLETED")) {
      stop("Validator allocation did not complete successfully for generation ", plan$generation)
    }
    subjects <- plan$subjects[plan$subjects$sub_id %in% result$eligible, , drop = FALSE]
    subjects$bids_sub_dir <- file.path(result$dataset, paste0("sub-", subjects$sub_id))
    has_session <- !is.na(subjects$ses_id) & nzchar(subjects$ses_id)
    subjects$bids_ses_dir[has_session] <- file.path(subjects$bids_sub_dir[has_session],
      paste0("ses-", subjects$ses_id[has_session]))
    plan$steps["bids_conversion"] <- FALSE
    submit_subjects(scfg, plan$steps, resolved_subjects = subjects, parent_ids = plan$parent_ids,
      sequence_id = plan$generation, postprocess_streams = plan$postprocess_streams,
      extract_streams = plan$extract_streams, preflight_checked = TRUE)
  } else stop("Unknown BIDS generation phase")
  invisible(NULL)
}
