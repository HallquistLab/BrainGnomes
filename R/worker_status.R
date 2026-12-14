#' Locate the project-level emergency fallback directory beside a tracking database
#' @param sqlite_db Tracking database path.
#' @return Path to the emergency fallback directory, or empty string if unset.
#' @noRd
worker_fallback_dir <- function(sqlite_db) {
  if (!checkmate::test_string(sqlite_db) || !nzchar(sqlite_db)) return("")
  paste0(normalizePath(sqlite_db, winslash = "/", mustWork = FALSE), ".fallback")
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
  host <- tryCatch(verified$runtime$system$nodename, error = function(e) NULL)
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
  if (length(output_manifest) != 1L) stop("Expected a single output manifest", call. = FALSE)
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
#' @param exclude Descendant branches excluded from a failure cascade.
#' @param strict Propagate reporting errors to the caller.
#' @return NULL invisibly. The enclosing shell preserves the payload exit code.
#' @noRd
write_worker_status <- function(job_id, status, output_manifest = NULL, cascade = FALSE,
                                code = "-", signal = "-", runtime_info = NULL,
                                exclude = NULL, strict = FALSE) {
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
    raw_target <- as.character(job_id)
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
      exclude = as.character(exclude),
      output_manifest = manifest,
      runtime_info = runtime_info,
      stage = value_or_default(utils::URLdecode(Sys.getenv("BG_EVENT_STAGE", "-")), "-"),
      unit_key = value_or_default(utils::URLdecode(Sys.getenv("BG_EVENT_UNIT", "-")), "-")
    )
    timeout <- suppressWarnings(as.numeric(Sys.getenv("BG_SQLITE_RETRY_SECONDS", "40")))
    if (!is.finite(timeout) || timeout < 0 || timeout > 40) timeout <- 40
    # During signal termination (e.g. Slurm KillWait grace period), cap the retry
    # budget so the emergency fallback file finishes well before SIGKILL.
    if (!identical(signal_val, "-") || nzchar(Sys.getenv("BG_REPORT_SIGNAL"))) timeout <- min(timeout, 5)
    tryCatch({
      if (task_id != "allocation" && kind == "STARTED" &&
          array_start_recorded(db, contract_id, worker_job, timeout)) return(invisible(NULL))
      job_submission_transaction(db, function(con) {
        apply_worker_status_update(con, update)
      }, timeout = timeout)
    }, error = function(e) {
      message("BrainGnomes SQLite status update failed for ", target_job, " (", kind,
              "), saving fallback: ", conditionMessage(e))
      write_worker_fallback_file(fallback_dir, update)
      if (strict) stop(e)
    })
  }, error = function(e) {
    if (strict) stop(e)
    message("BrainGnomes worker status unavailable: ", conditionMessage(e))
  })
  invisible(NULL)
}

#' Avoid taking the writer lock for an already recorded array start
#' @param db Tracking database.
#' @param contract_id Exact array contract.
#' @param job_id Scheduler allocation.
#' @param timeout Remaining retry budget.
#' @return TRUE only when the aggregate already has start and runtime metadata.
#' @noRd
array_start_recorded <- function(db, contract_id, job_id, timeout) {
  tryCatch({
    con <- tracking_db_connect(db, busy_timeout = min(0.25, timeout))
    on.exit(DBI::dbDisconnect(con))
    nrow(DBI::dbGetQuery(con, paste(
      "SELECT 1 FROM job_tracking WHERE job_id=? AND contract_id=?",
      "AND time_started IS NOT NULL AND runtime_receipt_path IS NOT NULL"
    ), params = list(job_id, contract_id))) == 1L
  }, error = function(e) FALSE)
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

  # The submitting process migrates tracking columns before dispatch. Keep
  # large job objects and manifests out of the worker's read/modify/write path.
  row <- DBI::dbGetQuery(con, paste(
    "SELECT status, time_started, time_ended, exit_code, failure_category,",
    "scheduler_terminal_state, last_restart, last_execution,",
    "sentinel_contract, sentinel_restart, sentinel_execution,",
    "runtime_receipt_path FROM job_tracking WHERE job_id = ?"
  ), params = list(update$target_job_id))
  if (nrow(row) != 1L) stop("Missing target allocation: ", update$target_job_id)
  terminal <- worker_terminal_status(update$kind, update$exit_code)
  recovered <- identical(row$failure_category, "RECOVERED")
  conflict <- row$failure_category %in% c("STATUS_CONFLICT", "RECEIPT_CONFLICT")
  final <- row$status %in% c("COMPLETED", "FAILED", "FAILED_BY_EXT", "CANCELLED")
  has_owner <- !is.na(row$sentinel_contract)
  rt <- update$runtime_info

  if (update$job_id != update$target_job_id) {
    # A sentinel has its own restart clock. Never compare its execution
    # against the controller's clock or infer ownership from a sibling job.
    issuer <- DBI::dbGetQuery(con, paste(
      "SELECT s.last_restart, s.last_execution FROM job_tracking s JOIN job_tracking t",
      "ON s.sequence_id = t.sequence_id AND s.unit_key = t.unit_key",
      "WHERE s.contract_id = ? AND s.job_role = 'sentinel' AND t.job_id = ?",
      "AND t.job_role IN ('controller', 'array') AND t.stage = 'postprocess'"
    ), params = list(update$contract_id, update$target_job_id))
    if (nrow(issuer) != 1L) stop("Invalid sentinel target: ", update$target_job_id)
    if (is.na(terminal) || recovered) return(invisible(NULL))
    if (has_owner && row$sentinel_contract != update$contract_id) stop("Conflicting sentinel contracts")
    if (compare_worker_execution(update$restart, update$execution,
                                 issuer$last_restart, issuer$last_execution) < 0L) return(invisible(NULL))
    order <- compare_worker_execution(update$restart, update$execution,
                                      row$sentinel_restart, row$sentinel_execution)
    if (order < 0L) return(invisible(NULL))
    disputed <- order == 0L && (conflict || (final && row$status != terminal))
    if (disputed) terminal <- "UNKNOWN"
    DBI::dbExecute(con, paste(
      "UPDATE job_tracking SET status=?, time_ended=?, failure_category=?,",
      "output_manifest=CASE WHEN ? THEN ? ELSE COALESCE(?, output_manifest) END,",
      "sentinel_contract=?, sentinel_restart=?, sentinel_execution=? WHERE job_id=?"
    ), params = list(terminal, update$timestamp, if (disputed) "STATUS_CONFLICT" else NA_character_,
      order > 0L, update$output_manifest, update$output_manifest,
      update$contract_id, update$restart, update$execution, update$target_job_id))
  } else if (update$task_id != "allocation") {
    # A delayed first task can supply missing provenance after the sentinel
    # finished. It never decides the aggregate result.
    if (update$kind == "STARTED") {
      if (is.na(row$time_started) || (is.na(row$runtime_receipt_path) && !is.null(rt))) {
        DBI::dbExecute(con, paste(
          "UPDATE job_tracking SET status=CASE WHEN ? THEN status ELSE 'STARTED' END,",
          "time_started=COALESCE(time_started, ?), last_restart=COALESCE(last_restart, ?),",
          "last_execution=COALESCE(last_execution, ?), runtime_receipt_path=COALESCE(runtime_receipt_path, ?),",
          "runtime_receipt_checksum=COALESCE(runtime_receipt_checksum, ?),",
          "runtime_host=COALESCE(runtime_host, ?), contract_status=COALESCE(contract_status, ?) WHERE job_id=?"
        ), params = list(final || conflict || has_owner || !is.na(row$scheduler_terminal_state),
          update$timestamp, update$restart, update$execution, value_or_default(rt$path, NA_character_),
          value_or_default(rt$checksum, NA_character_), value_or_default(rt$host, NA_character_),
          value_or_default(rt$contract_status, NA_character_), update$job_id))
      }
    }
  } else {
    order <- compare_worker_execution(update$restart, update$execution, row$last_restart, row$last_execution)
    if (order < 0L) return(invisible(NULL))
    requeue <- order > 0L && !is.na(row$last_execution) && update$execution != row$last_execution
    # A verified recovery is final for that execution. With no known clock
    # require a positive scheduler restart before accepting a replacement.
    if (recovered && !(update$restart > value_or_default(row$last_restart, 0L) &&
                       !identical(row$last_execution, update$execution))) return(invisible(NULL))
    requeue <- requeue || recovered
    if (requeue) {
      DBI::dbExecute(con, paste(
        "UPDATE job_tracking SET time_started=NULL, time_ended=NULL, exit_code=NULL,",
        "failure_category=NULL, scheduler_terminal_state=NULL, output_manifest=NULL,",
        "runtime_receipt_path=NULL, runtime_receipt_checksum=NULL, runtime_host=NULL, contract_status=NULL,",
        "sentinel_contract=NULL, sentinel_restart=NULL, sentinel_execution=NULL WHERE job_id=?"
      ), params = list(update$job_id))
      final <- conflict <- has_owner <- FALSE
      row$status <- "QUEUED"
      row$scheduler_terminal_state <- NA_character_
    }
    status <- row$status
    category <- if (requeue) NA_character_ else row$failure_category
    if (!is.na(terminal) && !has_owner) {
      if (conflict || (final && row$status != terminal)) {
        status <- "UNKNOWN"
        category <- "STATUS_CONFLICT"
      } else {
        status <- terminal
        if (update$kind == "BOOTSTRAP") category <- "BOOTSTRAP"
      }
    } else if (!has_owner && !final && !conflict && is.na(row$scheduler_terminal_state)) {
      if (update$kind == "STARTED" || (update$kind == "QUEUED" && status %in% c(NA, "UNKNOWN"))) {
        status <- update$kind
      }
    }
    # Only write fields supplied by this transition. EXIT normally carries
    # an exit code but no inventory, and must preserve the helper's manifest.
    changes <- list(status = status, failure_category = category,
                    last_restart = update$restart, last_execution = update$execution)
    if (!is.na(update$exit_code)) changes$exit_code <- update$exit_code
    if (update$kind == "STARTED") {
      changes$time_started <- if (requeue || is.na(row$time_started)) update$timestamp else min(row$time_started, update$timestamp)
    }
    if (!is.na(terminal) && !has_owner) {
      changes$time_ended <- if (requeue || is.na(row$time_ended)) update$timestamp else max(row$time_ended, update$timestamp)
      if (!is.na(update$output_manifest)) changes$output_manifest <- update$output_manifest
    }
    if (!is.null(rt) && (requeue || is.na(row$runtime_receipt_path))) {
      changes$runtime_receipt_path <- rt$path
      changes$runtime_receipt_checksum <- rt$checksum
      changes$runtime_host <- rt$host
      changes$contract_status <- rt$contract_status
    }
    DBI::dbExecute(con, paste("UPDATE job_tracking SET", paste0(names(changes), "=?", collapse = ", "),
      "WHERE job_id=?"), params = c(unname(changes), list(update$job_id)))
    if (has_owner || status %in% "UNKNOWN") terminal <- NA_character_
  }
  if (!is.null(update$bootstrap_path)) {
    DBI::dbExecute(con, "UPDATE job_submission_attempts SET bootstrap_failure_path=? WHERE contract_id=?",
                   params = list(update$bootstrap_path, update$contract_id))
  }
  if (terminal %in% c("FAILED", "FAILED_BY_EXT") && isTRUE(update$cascade) && update$task_id == "allocation") {
    cascade_tracked_job_failure(NULL, update$target_job_id, exclude = update$exclude, connection = con)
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
    cascade = isTRUE(raw$cascade) ||
      (kind %in% c("EXIT", "BOOTSTRAP") && !identical(value_or_default(raw$signal, "-"), "-")),
    exclude = as.character(raw$exclude),
    output_manifest = manifest,
    runtime_info = rt,
    manifest_path = attempt$manifest_path,
    source_path = path
  )
}

#' Collect pending emergency fallback updates and unbound submission acknowledgements
#'
#' Healthy runs need a directory check and an indexed
#' query on submission_state IN ('SUBMITTING', 'UNKNOWN').
#'
#' @param con Readable tracking database connection.
#' @param sqlite_db Tracking database path.
#' @param unit_key Optional work unit filter.
#' @param scope Optional predicate accepting one registered attempt.
#' @param run_id Optional generation to reconcile.
#' @return List of pending updates (with optional "errors" attribute).
#' @noRd
pending_worker_fallbacks <- function(con, sqlite_db, unit_key = NULL, scope = NULL, run_id = NULL) {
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

  # Restrict replay before opening a damaged file in another unit. Identity
  # comes from SQLite, never from untrusted fields in the file itself.
  lookup <- function(id) {
    row <- DBI::dbGetQuery(con, paste(
      "SELECT contract_id, manifest_path, unit_key, run_id AS sequence_id, job_role,",
      "CASE WHEN json_valid(tracking_metadata) THEN json_extract(tracking_metadata, '$.cohort_subjects') END AS cohort_subjects,",
      "CASE WHEN json_valid(tracking_metadata) THEN json_extract(tracking_metadata, '$.stage') END AS stage",
      "FROM job_submission_attempts WHERE contract_id=?"
    ), params = list(id))
    if (!nrow(row)) stop("Unregistered worker fallback contract: ", id, call. = FALSE)
    if (!is.null(unit_key) && !identical(row$unit_key, unit_key)) return(NULL)
    if (!is.null(run_id) && !identical(row$sequence_id, run_id)) return(NULL)
    if (!is.null(scope) && !isTRUE(scope(row))) return(NULL)
    row
  }

  updates <- list()
  errors <- character()

  for (i in seq_len(nrow(unbound))) {
    if (is.null(lookup(unbound$contract_id[i]))) next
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
      for (path in paths) {
        if (!file.exists(path)) next
        parsed <- tryCatch({
          id <- substr(basename(path), 1L, 36L)
          if (!grepl("^[0-9a-fA-F-]{36}-", basename(path)) || !endsWith(path, ".json")) {
            stop("Malformed worker fallback file or previous format: ", path)
          }
          attempt <- lookup(id)
          if (is.null(attempt)) NULL else read_worker_fallback_json(path, attempt)
        }, error = function(e) {
          if (file.exists(path)) errors <<- c(errors, conditionMessage(e))
          NULL
        })
        if (!is.null(parsed)) updates[[length(updates) + 1L]] <- parsed
      }
    }
  }
  attr(updates, "errors") <- errors
  updates
}

#' Replay the newest allocation first, with startup before exit within an execution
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
  # Applying an old failure first can block descendants even if this batch
  # also contains a successful restart. Let the execution guard reject it.
  # Array tasks have independent clocks and supply only aggregate provenance.
  if (all(vapply(group, function(u) u$task_id == "allocation", logical(1L)))) {
    return(group[order(priority != 0L, -restarts, -xtfrm(execs), priority, stamps)])
  }
  group[order(restarts, execs, priority, stamps)]
}

#' Report pending status files without cloning tables or changing SQLite
#' @param sqlite_db Project tracking database.
#' @return TRUE when an emergency file awaits reconciliation.
#' @noRd
warn_pending_worker_status <- function(sqlite_db) {
  directory <- worker_fallback_dir(sqlite_db)
  if (!dir.exists(directory)) return(invisible(FALSE))
  pending <- file.access(directory, 5) != 0L || length(list.files(directory, pattern = "[.](json|tsv)$")) > 0L
  if (pending) warning("Pending worker updates in ", directory,
    ". Showing committed SQLite state. Run reconcile_project_jobs(..., dry_run = FALSE) to import them.", call. = FALSE)
  invisible(pending)
}

#' Archive bootstrap diagnostics before committing their permanent location
#' @param update Bootstrap update with source and contract paths.
#' @return Verified archive path. A copy failure leaves the pending file intact.
#' @noRd
retain_bootstrap_fallback_file <- function(update) {
  src <- update$source_path
  dest <- file.path(dirname(update$manifest_path), paste0("bootstrap-failure-", basename(src)))
  if (!file.exists(dest)) {
    tmp <- tempfile(".bootstrap-", dirname(dest))
    on.exit(unlink(tmp))
    if (!suppressWarnings(file.copy(src, tmp)) || !file.rename(tmp, dest)) {
      if (!file.exists(dest)) stop("Cannot retain bootstrap failure at ", dest)
    }
  }
  if (!file.exists(dest) || (file.exists(src) && !isTRUE(tools::md5sum(src) == tools::md5sum(dest)))) {
    stop("Bootstrap failure copy could not be verified at ", dest)
  }
  dest
}

#' Import pending emergency updates and submission acknowledgements
#' @param sqlite_db Existing tracking database.
#' @param unit_key Optional single work unit filter.
#' @param scope Optional predicate accepting one registered attempt.
#' @param run_id Optional generation filter.
#' @return Number of updates committed. The directory stays in place for concurrent writers.
#' @noRd
reconcile_worker_status <- function(sqlite_db, unit_key = NULL, scope = NULL, run_id = NULL) {
  if (!checkmate::test_file_exists(sqlite_db)) return(invisible(0L))
  reader <- tracking_db_connect(sqlite_db)
  updates <- tryCatch(pending_worker_fallbacks(reader, sqlite_db, unit_key, scope, run_id),
                      finally = DBI::dbDisconnect(reader))
  errors <- attr(updates, "errors")
  if (length(updates)) retry_sqlite_busy(function() ensure_tracking_db_schema(sqlite_db, busy_timeout = 0.25))
  imported <- 0L
  groups <- split(updates, vapply(updates, "[[", "", "contract_id"))
  cross <- vapply(groups, function(group) any(vapply(group,
    function(u) !identical(u$job_id, u$target_job_id), logical(1L))), logical(1L))

  for (group in groups[order(cross)]) {
    ordered <- order_worker_fallback_group(group)
    count <- tryCatch({
      if (length(unique(vapply(ordered, "[[", "", "job_id"))) != 1L) {
        stop("Conflicting scheduler allocations for one contract", call. = FALSE)
      }
      for (i in seq_along(ordered)) {
        if (ordered[[i]]$kind == "BOOTSTRAP") {
          ordered[[i]]$bootstrap_path <- retain_bootstrap_fallback_file(ordered[[i]])
        }
      }
      job_submission_transaction(sqlite_db, function(writer) {
        for (u in ordered) apply_worker_status_update(writer, u)
      })
      for (u in ordered) {
        if (!is.null(u$source_path) && unlink(u$source_path) != 0L && file.exists(u$source_path)) {
          warning("Cannot remove imported worker update ", u$source_path, call. = FALSE)
        }
      }
      length(ordered)
    }, error = function(e) {
      errors <<- c(errors, paste(ordered[[1L]]$contract_id, conditionMessage(e)))
      0L
    })
    imported <- imported + count
  }
  if (length(errors)) stop(paste(errors, collapse = "\n"), call. = FALSE)
  invisible(imported)
}
