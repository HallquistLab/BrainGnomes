#' Locate the project-level emergency fallback directory beside a tracking database
#' @param sqlite_db Tracking database path.
#' @return Path to the emergency fallback directory, or empty string if unset.
#' @noRd
worker_fallback_dir <- function(sqlite_db) {
  if (!checkmate::test_string(sqlite_db) || !nzchar(sqlite_db)) return("")
  paste0(sqlite_db, ".fallback")
}

#' Compare two tracking database paths after filesystem normalization
#' @param a First path.
#' @param b Second path.
#' @return Logical scalar indicating whether both refer to the same file.
#' @noRd
same_tracking_db_path <- function(a, b) {
  if (!checkmate::test_string(a) || !nzchar(a) ||
      !checkmate::test_string(b) || !nzchar(b)) {
    return(FALSE)
  }
  if (identical(a, b)) return(TRUE)
  identical(
    normalizePath(a, winslash = "/", mustWork = FALSE),
    normalizePath(b, winslash = "/", mustWork = FALSE)
  )
}

#' Read runtime verification metadata outside any SQLite transaction
#' @param receipt_path Path to a runtime-<execution>.json file.
#' @return Named list with path, checksum, host, and contract_status, or NULL.
#' @noRd
read_runtime_receipt_info <- function(receipt_path) {
  if (!checkmate::test_string(receipt_path) || !nzchar(receipt_path) ||
      !file.exists(receipt_path)) {
    return(NULL)
  }
  verified <- tryCatch(jsonlite::read_json(receipt_path), error = function(e) NULL)
  if (!is.list(verified)) return(NULL)
  checksum <- tryCatch(unname(tools::md5sum(receipt_path)), error = function(e) NA_character_)
  if (!checkmate::test_string(checksum)) checksum <- NA_character_
  host <- value_or_default(verified$runtime$system$nodename, NA_character_)
  if (!checkmate::test_string(host)) host <- NA_character_
  status <- value_or_default(verified$verification_status, NA_character_)
  status <- if (checkmate::test_string(status) && nzchar(status)) toupper(status) else NA_character_
  list(path = receipt_path, checksum = checksum, host = host, contract_status = status)
}

#' Normalize a raw output manifest scalar
#' @param output_manifest Optional serialized JSON output manifest.
#' @return Single valid JSON string or NA_character_.
#' @noRd
normalize_worker_output_manifest <- function(output_manifest) {
  if (is.null(output_manifest) || length(output_manifest) == 0L) return(NA_character_)
  value <- as.character(output_manifest[[1L]])
  if (is.na(value) || !nzchar(trimws(value))) return(NA_character_)
  if (!jsonlite::validate(value)) stop("Invalid worker output manifest", call. = FALSE)
  value
}

#' Canonicalize a scheduler job or array allocation identifier
#' @param id Raw scheduler ID.
#' @return Canonicalized ID string, validated against scheduler ID syntax.
#' @noRd
canonical_worker_job_id <- function(id) {
  if (!checkmate::test_string(id) || !nzchar(id)) {
    stop("Malformed worker job ID", call. = FALSE)
  }
  canonical <- sub("\\[[0-9]+\\]", "[]", id)
  if (!identical(parse_job_submission_id(canonical, "qsub"), canonical)) {
    stop("Malformed worker job ID: ", id, call. = FALSE)
  }
  canonical
}

#' Map a worker update kind and exit code to a lifecycle status
#' @param kind Update kind (STARTED, COMPLETED, FAILED, EXIT, BOOTSTRAP, ...).
#' @param exit_code Integer exit code or NA_integer_.
#' @return Lifecycle status string or NA_character_ for non-terminal kinds.
#' @noRd
worker_terminal_status <- function(kind, exit_code = NA_integer_) {
  if (kind %in% c("EXIT", "BOOTSTRAP")) {
    if (!is.na(exit_code) && exit_code == 0L) return("COMPLETED")
    return("FAILED")
  }
  if (kind %in% c("COMPLETED", "FAILED", "CANCELLED", "FAILED_BY_EXT")) return(kind)
  NA_character_
}

#' Compare two (restart, execution) pairs
#' @param r1 First restart integer.
#' @param e1 First execution string.
#' @param r2 Second restart integer (may be NA).
#' @param e2 Second execution string (may be NA).
#' @return 1L if (r1,e1) > (r2,e2), -1L if <, 0L if equal.
#' @noRd
compare_worker_execution <- function(r1, e1, r2, e2) {
  if (is.na(r2)) return(1L)
  if (r1 > r2) return(1L)
  if (r1 < r2) return(-1L)
  if (is.na(e2) || !nzchar(e2)) return(1L)
  if (identical(e1, e2)) return(0L)
  if (e1 > e2) 1L else -1L
}

#' Commit a worker status transition directly to SQLite with bounded jittered retries
#'
#' Falls back to writing one atomic JSON file under BG_FALLBACK_DIR only if
#' SQLite delivery fails after exhausting its retry budget.
#'
#' @param job_id Allocation being reported, including sentinel targets.
#' @param status Lifecycle transition or wrapper exit.
#' @param output_manifest Optional serialized JSON output inventory.
#' @param cascade Whether a failure blocks descendants.
#' @param code Wrapper exit code, or "-" for status helpers.
#' @param signal Terminating signal name, or "-".
#' @param runtime_info Pre-read runtime receipt metadata (computed outside SQLite lock).
#' @return NULL invisibly. Reporting errors never change the payload exit code.
#' @noRd
write_worker_status <- function(job_id, status, output_manifest = NULL, cascade = FALSE,
                                code = "-", signal = "-", runtime_info = NULL) {
  db <- Sys.getenv("sqlite_db")
  if (!nzchar(db)) return(invisible(NULL))
  fallback_dir <- Sys.getenv("BG_FALLBACK_DIR", unset = "")
  if (!nzchar(fallback_dir)) fallback_dir <- worker_fallback_dir(db)
  tryCatch({
    contract_id <- Sys.getenv("BG_ATTEMPT_ID")
    worker_job <- canonical_worker_job_id(Sys.getenv("BG_WORKER_JOB_ID"))
    task_id <- Sys.getenv("BG_TASK_ID", "allocation")
    execution <- Sys.getenv("BG_EXECUTION")
    restart <- suppressWarnings(as.integer(Sys.getenv("BG_RESTART", "0")))
    kind <- toupper(as.character(status))
    exit_code <- if (identical(code, "-") || is.null(code) || is.na(code)) NA_integer_ else suppressWarnings(as.integer(code))
    signal_val <- if (checkmate::test_string(signal) && nzchar(signal)) signal else "-"
    stamp <- format(Sys.time(), "%Y-%m-%dT%H:%M:%OS6Z", tz = "UTC")
    raw_target <- if (is.numeric(job_id)) as.character(job_id) else as.character(job_id)
    target_job <- if (task_id != "allocation" || identical(raw_target, Sys.getenv("BG_WORKER_JOB_ID"))) {
      worker_job
    } else {
      canonical_worker_job_id(raw_target)
    }
    manifest <- normalize_worker_output_manifest(output_manifest)
    if (!checkmate::test_string(contract_id) || !nzchar(contract_id) ||
        !checkmate::test_string(execution) || !nzchar(execution) ||
        is.na(restart) || restart < 0L ||
        !kind %in% c("STARTED", "EXIT", "BOOTSTRAP", "FAILED", "FAILED_BY_EXT",
                     "CANCELLED", "COMPLETED", "QUEUED") ||
        (kind %in% c("EXIT", "BOOTSTRAP") && is.na(exit_code))) {
      stop("Invalid worker status update", call. = FALSE)
    }
    update <- list(
      schema_version = "brain-gnomes-worker-status-v1",
      contract_id = contract_id,
      job_id = worker_job,
      target_job_id = target_job,
      task_id = task_id,
      execution = execution,
      restart = restart,
      kind = kind,
      exit_code = exit_code,
      signal = signal_val,
      timestamp = stamp,
      cascade = isTRUE(cascade),
      output_manifest = manifest,
      runtime_info = runtime_info,
      stage = value_or_default(utils::URLdecode(Sys.getenv("BG_EVENT_STAGE", "-")), "-"),
      unit_key = value_or_default(utils::URLdecode(Sys.getenv("BG_EVENT_UNIT", "-")), "-")
    )
    timeout <- suppressWarnings(as.numeric(Sys.getenv("BG_SQLITE_RETRY_SECONDS", "40")))
    if (!is.finite(timeout) || timeout < 0 || timeout > 40) timeout <- 40
    # During signal termination (e.g. Slurm KillWait grace period), cap the retry
    # budget so the emergency fallback file finishes well before SIGKILL.
    if (!identical(signal_val, "-")) timeout <- min(timeout, 5)
    tryCatch({
      job_submission_transaction(db, function(con) {
        apply_worker_status_update(con, update)
      }, timeout = timeout)
    }, error = function(e) {
      message("BrainGnomes SQLite status update failed for ", target_job, " (", kind,
              "), saving fallback: ", conditionMessage(e))
      write_worker_fallback_file(fallback_dir, update)
    })
  }, error = function(e) message("BrainGnomes worker status unavailable: ", conditionMessage(e)))
  invisible(NULL)
}

#' Atomically write one emergency JSON fallback update file
#' @param fallback_dir Directory holding pending fallback updates.
#' @param update Normalized worker status update list.
#' @return Published file path invisibly.
#' @noRd
write_worker_fallback_file <- function(fallback_dir, update) {
  if (!checkmate::test_string(fallback_dir) || !nzchar(fallback_dir)) {
    stop("Missing worker fallback directory", call. = FALSE)
  }
  if (!dir.exists(fallback_dir) && !dir.create(fallback_dir, mode = "0700", recursive = TRUE, showWarnings = FALSE) &&
      !dir.exists(fallback_dir)) {
    stop("Cannot create worker fallback directory: ", fallback_dir, call. = FALSE)
  }
  key <- uuid::UUIDgenerate()
  payload <- update
  if (is.na(payload$exit_code)) payload$exit_code <- NULL
  if (is.na(payload$output_manifest)) payload$output_manifest <- NULL
  tmp <- tempfile(".fb-", tmpdir = fallback_dir)
  on.exit(if (file.exists(tmp)) unlink(tmp), add = TRUE)
  writeLines(as.character(jsonlite::toJSON(payload, auto_unbox = TRUE, null = "null")), tmp)
  dest <- file.path(fallback_dir, paste0(update$contract_id, "-", key, ".json"))
  if (!file.rename(tmp, dest)) stop("Cannot publish worker fallback file: ", dest, call. = FALSE)
  invisible(dest)
}

#' Apply one worker status transition directly to job_tracking inside a transaction
#'
#' Performs zero filesystem I/O while holding SQLite's write lock. Any runtime
#' receipt metadata must be read beforehand and supplied in update$runtime_info.
#'
#' @param con Open SQLite transaction connection.
#' @param update Normalized worker status update list.
#' @return NULL invisibly.
#' @noRd
apply_worker_status_update <- function(con, update) {
  bind_submission_row(con, update$contract_id, update$job_id)
  if (identical(update$kind, "ACK")) return(invisible(NULL))

  is_sentinel_target <- !identical(update$target_job_id, update$job_id)
  if (is_sentinel_target) {
    related <- DBI::dbGetQuery(con, paste(
      "SELECT 1 FROM job_submission_attempts a JOIN job_tracking j",
      "ON j.sequence_id = a.run_id AND j.unit_key = a.unit_key",
      "WHERE a.contract_id = ? AND j.job_id = ? AND a.job_role = 'sentinel'",
      "AND j.job_role IN ('controller', 'array') AND j.stage = 'postprocess'"
    ), params = list(update$contract_id, update$target_job_id))
    if (!nrow(related)) {
      stop("Invalid sentinel target: ", update$target_job_id, call. = FALSE)
    }
  }

  fields <- DBI::dbListFields(con, "job_tracking")
  has_exec_cols <- all(c("last_restart", "last_execution") %in% fields)
  select_cols <- c(
    "contract_id", "sequence_id", "unit_key", "job_role", "stage",
    "status", "time_started", "time_ended", "exit_code",
    "failure_category", "output_manifest", "scheduler_terminal_state",
    "runtime_receipt_path", "runtime_receipt_checksum", "runtime_host", "contract_status"
  )
  if (has_exec_cols) select_cols <- c(select_cols, "last_restart", "last_execution")
  selected <- ifelse(select_cols %in% fields, select_cols, paste("NULL AS", select_cols))
  row <- DBI::dbGetQuery(con, paste(
    "SELECT", paste(selected, collapse = ", "), "FROM job_tracking WHERE job_id = ?"
  ), params = list(update$target_job_id))
  if (!nrow(row)) {
    stop("Missing target allocation for worker status update: ", update$target_job_id, call. = FALSE)
  }

  # Preserve verified RECOVERED completion against delayed worker updates.
  if (identical(row$status[[1L]], "COMPLETED") &&
      identical(row$failure_category[[1L]], "RECOVERED")) {
    return(invisible(NULL))
  }

  if (identical(update$kind, "BOOTSTRAP") &&
      checkmate::test_string(update$bootstrap_path) && nzchar(update$bootstrap_path)) {
    DBI::dbExecute(con, paste(
      "UPDATE job_submission_attempts SET bootstrap_failure_path =",
      "COALESCE(bootstrap_failure_path, ?) WHERE contract_id = ?"
    ), params = list(update$bootstrap_path, update$contract_id))
  }

  # Individual array tasks never finalize the array allocation; only STARTED
  # advances a queued array, and once started, later tasks skip redundant writes.
  if (!is_sentinel_target && !identical(update$task_id, "allocation")) {
    if (!identical(update$kind, "STARTED")) return(invisible(NULL))
    cur_status <- value_or_default(row$status[[1L]], NA_character_)
    sched_term <- value_or_default(row$scheduler_terminal_state[[1L]], NA_character_)
    if (cur_status %in% c("COMPLETED", "FAILED", "CANCELLED", "FAILED_BY_EXT") ||
        sched_term %in% c("COMPLETED", "FAILED", "CANCELLED")) {
      return(invisible(NULL))
    }
    already_started <- identical(cur_status, "STARTED") && !is.na(row$time_started[[1L]])
    has_runtime <- !is.na(row$runtime_receipt_path[[1L]]) && nzchar(row$runtime_receipt_path[[1L]])
    if (already_started && (has_runtime || is.null(update$runtime_info))) {
      return(invisible(NULL))
    }
    rt <- update$runtime_info
    time_started <- if (is.na(row$time_started[[1L]])) update$timestamp else min(row$time_started[[1L]], update$timestamp)
    if (!has_runtime && !is.null(rt)) {
      DBI::dbExecute(con, paste(
        "UPDATE job_tracking SET status = 'STARTED', time_started = ?,",
        "runtime_receipt_path = ?, runtime_receipt_checksum = ?, runtime_host = ?, contract_status = ?",
        if (has_exec_cols) ", last_restart = COALESCE(last_restart, ?), last_execution = COALESCE(last_execution, ?)" else "",
        "WHERE job_id = ?"
      ), params = c(
        list(time_started, rt$path, rt$checksum, rt$host, rt$contract_status),
        if (has_exec_cols) list(update$restart, update$execution),
        list(update$target_job_id)
      ))
    } else {
      DBI::dbExecute(con, paste(
        "UPDATE job_tracking SET status = 'STARTED', time_started = ? WHERE job_id = ?"
      ), params = list(time_started, update$target_job_id))
    }
    return(invisible(NULL))
  }

  mapped_terminal <- worker_terminal_status(update$kind, update$exit_code)

  # Sentinel cross-allocation update owns the aggregate outcome of its controller
  # or array target while preserving the target's own execution metadata.
  if (is_sentinel_target) {
    if (is.na(mapped_terminal)) return(invisible(NULL))
    manifest_val <- if (!is.na(update$output_manifest)) update$output_manifest else row$output_manifest[[1L]]
    DBI::dbExecute(con, paste(
      "UPDATE job_tracking SET status = ?, time_ended = ?, output_manifest = ?, failure_category = NULL",
      "WHERE job_id = ?"
    ), params = list(mapped_terminal, update$timestamp, manifest_val, update$target_job_id))
    if (mapped_terminal %in% c("FAILED", "FAILED_BY_EXT") && isTRUE(update$cascade)) {
      cascade_tracked_job_failure(NULL, update$target_job_id, connection = con)
    }
    return(invisible(NULL))
  }

  # Allocation-owned transition: enforce monotonic (restart, execution) ordering.
  cur_restart <- if (has_exec_cols) suppressWarnings(as.integer(row$last_restart[[1L]])) else NA_integer_
  cur_exec <- if (has_exec_cols) as.character(row$last_execution[[1L]]) else NA_character_
  cmp <- compare_worker_execution(update$restart, update$execution, cur_restart, cur_exec)
  if (cmp < 0L) {
    # Stale update from an older superseded execution.
    return(invisible(NULL))
  }

  is_requeue <- cmp > 0L && !is.na(cur_exec) && nzchar(cur_exec) && !identical(cur_exec, update$execution)
  cur_status <- if (is_requeue) NA_character_ else value_or_default(row$status[[1L]], NA_character_)
  cur_started <- if (is_requeue) NA_character_ else value_or_default(row$time_started[[1L]], NA_character_)
  cur_ended <- if (is_requeue) NA_character_ else value_or_default(row$time_ended[[1L]], NA_character_)
  cur_exit <- if (is_requeue) NA_integer_ else suppressWarnings(as.integer(row$exit_code[[1L]]))
  cur_category <- if (is_requeue) NA_character_ else value_or_default(row$failure_category[[1L]], NA_character_)
  cur_manifest <- if (is_requeue) NA_character_ else value_or_default(row$output_manifest[[1L]], NA_character_)
  sched_term <- if (is_requeue) NA_character_ else value_or_default(row$scheduler_terminal_state[[1L]], NA_character_)

  # If a postprocess sentinel already finalized this controller, a delayed exit
  # from the controller may fill exit_code without overwriting sentinel status.
  if (!is_requeue && identical(row$stage[[1L]], "postprocess") &&
      identical(row$job_role[[1L]], "controller") &&
      cur_status %in% c("COMPLETED", "FAILED", "FAILED_BY_EXT", "CANCELLED") &&
      identical(update$kind, "EXIT")) {
    sentinel_done <- DBI::dbGetQuery(con, paste(
      "SELECT 1 FROM job_tracking WHERE sequence_id = ? AND unit_key = ?",
      "AND job_role = 'sentinel' AND status IN ('COMPLETED', 'FAILED', 'FAILED_BY_EXT', 'CANCELLED') LIMIT 1"
    ), params = list(row$sequence_id[[1L]], row$unit_key[[1L]]))
    if (nrow(sentinel_done)) {
      if (is.na(cur_exit) && !is.na(update$exit_code)) {
        DBI::dbExecute(con, "UPDATE job_tracking SET exit_code = ? WHERE job_id = ?",
          params = list(update$exit_code, update$target_job_id))
      }
      return(invisible(NULL))
    }
  }

  new_status <- cur_status
  new_started <- cur_started
  new_ended <- cur_ended
  new_exit <- if (!is.na(update$exit_code)) update$exit_code else cur_exit
  new_category <- cur_category
  new_manifest <- if (!is.na(update$output_manifest)) update$output_manifest else cur_manifest

  if (!is.na(mapped_terminal)) {
    if (identical(cur_category, "STATUS_CONFLICT") || identical(cur_category, "RECEIPT_CONFLICT")) {
      new_status <- "UNKNOWN"
      new_category <- "STATUS_CONFLICT"
    } else if (!is.na(cur_status) &&
               cur_status %in% c("COMPLETED", "FAILED", "CANCELLED", "FAILED_BY_EXT") &&
               !identical(cur_status, mapped_terminal)) {
      new_status <- "UNKNOWN"
      new_category <- "STATUS_CONFLICT"
    } else {
      new_status <- mapped_terminal
      if (identical(update$kind, "BOOTSTRAP")) {
        new_category <- "BOOTSTRAP"
      }
    }
    new_ended <- if (is.na(cur_ended)) update$timestamp else max(cur_ended, update$timestamp)
  } else if (identical(update$kind, "STARTED")) {
    new_started <- if (is.na(cur_started)) update$timestamp else min(cur_started, update$timestamp)
    if (!(cur_status %in% c("COMPLETED", "FAILED", "CANCELLED", "FAILED_BY_EXT") ||
          identical(cur_category, "STATUS_CONFLICT") ||
          identical(cur_category, "RECEIPT_CONFLICT") ||
          sched_term %in% c("COMPLETED", "FAILED", "CANCELLED"))) {
      new_status <- "STARTED"
    }
  } else if (identical(update$kind, "QUEUED")) {
    if (is.na(cur_status) || cur_status %in% c("QUEUED", "UNKNOWN")) {
      if (!(sched_term %in% c("COMPLETED", "FAILED", "CANCELLED"))) {
        new_status <- "QUEUED"
      }
    }
  }

  if (is.na(new_status)) new_status <- "QUEUED"

  rt <- update$runtime_info
  cur_rt_path <- if (is_requeue) NA_character_ else value_or_default(row$runtime_receipt_path[[1L]], NA_character_)
  cur_rt_md5 <- if (is_requeue) NA_character_ else value_or_default(row$runtime_receipt_checksum[[1L]], NA_character_)
  cur_rt_host <- if (is_requeue) NA_character_ else value_or_default(row$runtime_host[[1L]], NA_character_)
  cur_rt_status <- if (is_requeue) NA_character_ else value_or_default(row$contract_status[[1L]], NA_character_)

  if (!is.null(rt) && (is_requeue || is.na(cur_rt_path) || !nzchar(cur_rt_path))) {
    cur_rt_path <- rt$path
    cur_rt_md5 <- rt$checksum
    cur_rt_host <- rt$host
    cur_rt_status <- rt$contract_status
  }

  set_clauses <- c(
    "status = ?", "time_started = ?", "time_ended = ?", "exit_code = ?",
    "failure_category = ?", "output_manifest = ?",
    "runtime_receipt_path = ?", "runtime_receipt_checksum = ?",
    "runtime_host = ?", "contract_status = ?"
  )
  params <- list(
    new_status, new_started, new_ended, new_exit,
    new_category, new_manifest,
    cur_rt_path, cur_rt_md5, cur_rt_host, cur_rt_status
  )
  if (has_exec_cols) {
    set_clauses <- c(set_clauses, "last_restart = ?", "last_execution = ?")
    params <- c(params, list(update$restart, update$execution))
  }
  params <- c(params, list(update$target_job_id))
  DBI::dbExecute(con, paste(
    "UPDATE job_tracking SET", paste(set_clauses, collapse = ", "), "WHERE job_id = ?"
  ), params = params)

  if (new_status %in% c("FAILED", "FAILED_BY_EXT") && isTRUE(update$cascade)) {
    cascade_tracked_job_failure(NULL, update$target_job_id, connection = con)
  }
  invisible(NULL)
}

#' Decode one emergency JSON fallback update file
#' @param path Fallback JSON path.
#' @param attempts Registered attempt lookup table (indexed by contract_id).
#' @return Normalized update list with source_path attached.
#' @noRd
read_worker_fallback_json <- function(path, attempts) {
  if (file.access(path, 4) != 0L) {
    stop("Cannot read worker fallback file (permission denied): ", path, call. = FALSE)
  }
  raw <- tryCatch(jsonlite::read_json(path, simplifyVector = TRUE), error = function(e) NULL)
  if (!is.list(raw) || !identical(raw$schema_version, "brain-gnomes-worker-status-v1")) {
    stop("Malformed worker fallback file: ", path, call. = FALSE)
  }
  contract_id <- value_or_default(raw$contract_id, NA_character_)
  if (!checkmate::test_string(contract_id) || !nzchar(contract_id)) {
    stop("Malformed worker fallback file: ", path, call. = FALSE)
  }
  idx <- match(contract_id, attempts$contract_id)
  if (is.na(idx)) stop("Unregistered worker fallback contract: ", path, call. = FALSE)
  attempt <- attempts[idx, , drop = FALSE]
  stage <- value_or_default(raw$stage, "-")
  unit_key <- value_or_default(raw$unit_key, "-")
  if (!identical(stage, value_or_default(attempt$stage, "-")) ||
      !identical(unit_key, value_or_default(attempt$unit_key, "-"))) {
    stop("Fallback work unit differs from its contract: ", path, call. = FALSE)
  }
  job_id <- canonical_worker_job_id(value_or_default(raw$job_id, NA_character_))
  task_id <- value_or_default(raw$task_id, NA_character_)
  raw_target <- value_or_default(raw$target_job_id, job_id)
  target_job <- if (identical(task_id, "allocation") && !identical(raw_target, job_id)) {
    canonical_worker_job_id(raw_target)
  } else {
    job_id
  }
  execution <- value_or_default(raw$execution, NA_character_)
  restart <- suppressWarnings(as.integer(value_or_default(raw$restart, NA_integer_)))
  kind <- toupper(value_or_default(raw$kind, NA_character_))
  exit_code <- if (is.null(raw$exit_code) || is.na(raw$exit_code)) NA_integer_ else suppressWarnings(as.integer(raw$exit_code))
  stamp <- value_or_default(raw$timestamp, NA_character_)
  if (!checkmate::test_string(task_id) || !nzchar(task_id) ||
      !checkmate::test_string(execution) || !grepl("^[0-9A-Za-z._-]+$", execution) ||
      is.na(restart) || restart < 0L ||
      !kind %in% c("STARTED", "EXIT", "BOOTSTRAP", "FAILED", "FAILED_BY_EXT",
                   "CANCELLED", "COMPLETED", "QUEUED") ||
      (kind %in% c("EXIT", "BOOTSTRAP") && is.na(exit_code)) ||
      !checkmate::test_string(stamp) || !grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}T[0-9:.]+N?Z$", stamp)) {
    stop("Malformed worker fallback file: ", path, call. = FALSE)
  }
  manifest <- normalize_worker_output_manifest(raw$output_manifest)
  rt <- if (is.list(raw$runtime_info) && checkmate::test_string(raw$runtime_info$path)) {
    list(
      path = as.character(raw$runtime_info$path[[1L]]),
      checksum = value_or_default(raw$runtime_info$checksum, NA_character_),
      host = value_or_default(raw$runtime_info$host, NA_character_),
      contract_status = value_or_default(raw$runtime_info$contract_status, NA_character_)
    )
  } else {
    read_runtime_receipt_info(file.path(dirname(attempt$manifest_path), paste0("runtime-", execution, ".json")))
  }
  list(
    contract_id = contract_id,
    job_id = job_id,
    target_job_id = target_job,
    task_id = task_id,
    execution = execution,
    restart = restart,
    kind = kind,
    exit_code = exit_code,
    signal = value_or_default(raw$signal, "-"),
    timestamp = sub("N?Z$", "Z", stamp),
    cascade = isTRUE(raw$cascade),
    output_manifest = manifest,
    runtime_info = rt,
    manifest_path = attempt$manifest_path,
    source_path = path
  )
}

#' Decode one emergency bash fallback TSV file (bootstrap failure or R crash)
#' @param path Fallback TSV path.
#' @param attempts Registered attempt lookup table.
#' @return Normalized update list with source_path attached.
#' @noRd
read_worker_fallback_tsv <- function(path, attempts) {
  if (file.access(path, 4) != 0L) {
    stop("Cannot read worker fallback file (permission denied): ", path, call. = FALSE)
  }
  line <- readLines(path, warn = FALSE)
  f <- if (length(line) == 1L) strsplit(line, "\t", fixed = TRUE)[[1L]] else character()
  if (length(f) == 12L && nzchar(f[1L]) && f[1L] != "1") {
    stop("Unsupported worker fallback schema version: ", path, call. = FALSE)
  }
  if (length(f) != 12L || any(!nzchar(f)) || f[1L] != "1" ||
      !grepl("^[0-9]+$", f[6L]) ||
      !f[7L] %in% c("BOOTSTRAP", "EXIT") || !grepl("^[0-9]+$", f[8L]) ||
      !grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}T[0-9:.]+N?Z$", f[9L]) ||
      !grepl("^[0-9A-Za-z._-]+$", f[5L])) {
    stop("Malformed worker fallback file: ", path, call. = FALSE)
  }
  idx <- match(f[2L], attempts$contract_id)
  if (is.na(idx)) stop("Unregistered worker fallback contract: ", path, call. = FALSE)
  attempt <- attempts[idx, , drop = FALSE]
  if (!identical(f[11L], utils::URLencode(value_or_default(attempt$stage, "-"))) ||
      !identical(f[12L], utils::URLencode(value_or_default(attempt$unit_key, "-")))) {
    stop("Fallback work unit differs from its contract: ", path, call. = FALSE)
  }
  job_id <- canonical_worker_job_id(f[3L])
  rt <- read_runtime_receipt_info(file.path(dirname(attempt$manifest_path), paste0("runtime-", f[5L], ".json")))
  list(
    contract_id = f[2L],
    job_id = job_id,
    target_job_id = job_id,
    task_id = f[4L],
    execution = f[5L],
    restart = as.integer(f[6L]),
    kind = f[7L],
    exit_code = as.integer(f[8L]),
    signal = f[10L],
    timestamp = sub("N?Z$", "Z", f[9L]),
    cascade = FALSE,
    output_manifest = NA_character_,
    runtime_info = rt,
    manifest_path = attempt$manifest_path,
    source_path = path
  )
}

#' Collect pending emergency fallback updates and unbound submission acknowledgements
#'
#' Fast-path on healthy runs is O(1): one dir.exists() check plus one indexed
#' query on submission_state IN ('SUBMITTING', 'UNKNOWN').
#'
#' @param con Readable tracking database connection.
#' @param sqlite_db Tracking database path.
#' @param unit_key Optional work unit filter.
#' @return List of pending updates (with optional "errors" attribute).
#' @noRd
pending_worker_fallbacks <- function(con, sqlite_db, unit_key = NULL) {
  if (!DBI::dbExistsTable(con, "job_submission_attempts")) return(list())
  fallback_dir <- worker_fallback_dir(sqlite_db)
  has_fallback_dir <- nzchar(fallback_dir) && dir.exists(fallback_dir)
  unbound_query <- paste(
    "SELECT contract_id, manifest_path, unit_key",
    "FROM job_submission_attempts",
    "WHERE submission_state IN ('SUBMITTING', 'UNKNOWN')"
  )
  unbound <- if (is.null(unit_key)) {
    DBI::dbGetQuery(con, unbound_query)
  } else {
    DBI::dbGetQuery(con, paste(unbound_query, "AND unit_key = ?"), params = list(unit_key))
  }
  if (!has_fallback_dir && !nrow(unbound)) return(list())

  updates <- list()
  errors <- character()

  for (i in seq_len(nrow(unbound))) {
    ack_path <- file.path(dirname(unbound$manifest_path[i]), "submission-ack.json")
    if (!file.exists(ack_path)) next
    ack_update <- tryCatch({
      ack <- jsonlite::read_json(ack_path)
      if (!identical(ack$contract_id, unbound$contract_id[i]) ||
          !identical(ack$schema_version, "brain-gnomes-submission-ack-v1") ||
          !checkmate::test_choice(ack$state, c("ACCEPTED", "UNKNOWN", "REJECTED")) ||
          !checkmate::test_string(ack$recorded_at, min.chars = 1L)) {
        stop("Invalid submission acknowledgement: ", ack_path, call. = FALSE)
      }
      if (identical(ack$state, "ACCEPTED")) {
        job <- canonical_worker_job_id(ack$job_id)
        list(
          contract_id = ack$contract_id,
          job_id = job,
          target_job_id = job,
          task_id = "allocation",
          execution = "0",
          restart = -1L,
          kind = "ACK",
          exit_code = NA_integer_,
          signal = "-",
          timestamp = ack$recorded_at,
          cascade = FALSE,
          output_manifest = NA_character_,
          runtime_info = NULL,
          manifest_path = unbound$manifest_path[i],
          source_path = NULL
        )
      }
    }, error = function(e) {
      errors <<- c(errors, paste("Cannot parse submission acknowledgement", ack_path, conditionMessage(e)))
      NULL
    })
    if (!is.null(ack_update)) updates[[length(updates) + 1L]] <- ack_update
  }

  if (has_fallback_dir) {
    if (file.access(fallback_dir, 5) != 0L) {
      errors <- c(errors, paste("Cannot read worker fallback directory:", fallback_dir))
    } else {
      paths <- list.files(fallback_dir, pattern = "[.](json|tsv)$", full.names = TRUE)
      if (length(paths)) {
        attempt_query <- paste(
          "SELECT contract_id, manifest_path, unit_key,",
          "json_extract(tracking_metadata, '$.stage') AS stage",
          "FROM job_submission_attempts WHERE json_valid(tracking_metadata)"
        )
        attempts <- DBI::dbGetQuery(con, attempt_query)
        for (path in paths) {
          if (!file.exists(path)) next
          parsed <- tryCatch({
            if (grepl("[.]json$", path)) {
              read_worker_fallback_json(path, attempts)
            } else {
              read_worker_fallback_tsv(path, attempts)
            }
          }, error = function(e) {
            if (!file.exists(path)) return(NULL)
            errors <<- c(errors, conditionMessage(e))
            NULL
          })
          if (is.null(parsed)) next
          if (!is.null(unit_key)) {
            idx <- match(parsed$contract_id, attempts$contract_id)
            if (is.na(idx) || !identical(attempts$unit_key[idx], unit_key)) next
          }
          updates[[length(updates) + 1L]] <- parsed
        }
      }
    }
  }
  attr(updates, "errors") <- errors
  updates
}

#' Order updates within one contract so startup precedes exit and requeues ascend
#' @param group List of updates belonging to one contract.
#' @return Ordered list of updates.
#' @noRd
order_worker_fallback_group <- function(group) {
  if (length(group) <= 1L) return(group)
  priority <- vapply(group, function(u) {
    if (identical(u$kind, "ACK")) 0L
    else if (identical(u$kind, "QUEUED")) 1L
    else if (identical(u$kind, "STARTED")) 2L
    else 3L
  }, integer(1L))
  restarts <- vapply(group, function(u) as.integer(u$restart), integer(1L))
  execs <- vapply(group, function(u) as.character(u$execution), character(1L))
  stamps <- vapply(group, function(u) as.character(u$timestamp), character(1L))
  group[order(restarts, execs, priority, stamps)]
}

#' Clone job_tracking and job_submission_attempts into TEMP for read-only preview
#' @param con Read-only tracking connection.
#' @return NULL invisibly.
#' @noRd
prepare_worker_preview_tables <- function(con) {
  for (table in c("job_tracking", "job_submission_attempts")) {
    ddl <- DBI::dbGetQuery(con, "SELECT sql FROM main.sqlite_master WHERE type='table' AND name=?",
                           params = list(table))$sql
    if (!length(ddl)) next
    DBI::dbExecute(con, sub("^CREATE TABLE", "CREATE TEMP TABLE", ddl, ignore.case = TRUE))
    DBI::dbExecute(con, paste0("INSERT INTO temp.", table, " SELECT * FROM main.", table))
  }
  invisible(NULL)
}

#' Persist a bootstrap fallback file beside its contract before deleting the pending copy
#' @param update Bootstrap update with source_path and manifest_path.
#' @return Retained path beside the contract manifest, or original path on preview.
#' @noRd
retain_bootstrap_fallback_file <- function(update, preview = FALSE) {
  if (!identical(update$kind, "BOOTSTRAP") || is.null(update$source_path)) {
    return(update$source_path)
  }
  if (preview) return(update$source_path)
  dest <- file.path(dirname(update$manifest_path), paste0("bootstrap-failure-", basename(update$source_path)))
  if (!file.exists(dest) && file.exists(update$source_path)) {
    file.copy(update$source_path, dest, overwrite = FALSE)
  }
  dest
}

#' Import pending emergency fallback updates into SQLite or preview them read-only
#'
#' Imported fallback files are deleted after durable commit (bootstrap failures
#' are retained beside their contract manifest) and an empty fallback directory
#' is removed so routine reads stay O(1).
#'
#' @param sqlite_db Existing tracking database path.
#' @param con Optional read-only connection receiving temporary preview overlays.
#' @param unit_key Optional single work unit filter.
#' @return Number of fallback updates imported or previewed.
#' @noRd
reconcile_worker_status <- function(sqlite_db, con = NULL, unit_key = NULL) {
  if (!checkmate::test_file_exists(sqlite_db)) return(invisible(0L))
  reader <- if (is.null(con)) tracking_db_connect(sqlite_db) else con
  if (is.null(con)) on.exit(DBI::dbDisconnect(reader))
  updates <- pending_worker_fallbacks(reader, sqlite_db, unit_key)
  errors <- attr(updates, "errors")
  preview <- !is.null(con)
  if (preview && length(updates)) prepare_worker_preview_tables(con)

  imported <- 0L
  groups <- split(updates, vapply(updates, "[[", "", "contract_id"))
  cross <- vapply(groups, function(group) any(vapply(group,
    function(u) !identical(u$job_id, u$target_job_id), logical(1L))), logical(1L))

  for (group in groups[order(cross)]) {
    ordered <- order_worker_fallback_group(group)
    jobs <- unique(vapply(ordered, "[[", "", "job_id"))
    count <- tryCatch({
      if (length(jobs) != 1L) stop("Conflicting scheduler allocations for one contract", call. = FALSE)
      prepared <- lapply(ordered, function(u) {
        if (identical(u$kind, "BOOTSTRAP")) {
          u$bootstrap_path <- retain_bootstrap_fallback_file(u, preview = preview)
        }
        u
      })
      if (preview) {
        DBI::dbWithTransaction(con, {
          for (u in prepared) apply_worker_status_update(con, u)
        })
      } else {
        job_submission_transaction(sqlite_db, function(writer) {
          for (u in prepared) apply_worker_status_update(writer, u)
        })
        for (u in prepared) {
          if (checkmate::test_string(u$source_path) && file.exists(u$source_path)) {
            unlink(u$source_path)
          }
        }
      }
      length(prepared)
    }, error = function(e) {
      errors <<- c(errors, paste(ordered[[1L]]$contract_id, conditionMessage(e)))
      0L
    })
    imported <- imported + count
  }

  if (!preview) {
    fallback_dir <- worker_fallback_dir(sqlite_db)
    if (nzchar(fallback_dir) && dir.exists(fallback_dir)) {
      # rmdir atomically removes only an empty directory, preserving any
      # concurrent fallback file created by another worker.
      suppressWarnings(file.remove(fallback_dir))
    }
  }

  if (length(errors)) {
    message <- paste(errors, collapse = "\n")
    if (preview) warning(message, call. = FALSE) else stop(message, call. = FALSE)
  }
  invisible(imported)
}
