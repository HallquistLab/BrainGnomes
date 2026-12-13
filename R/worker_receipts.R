#' Publish a status helper event beside the worker contract
#' @param job_id Allocation whose status is reported (sentinels also report children).
#' @param status Lifecycle status.
#' @param output_manifest Optional serialized output inventory.
#' @param cascade Whether this failure blocks descendants.
#' @return NULL invisibly. Reporting errors go to the job log.
#' @noRd
write_worker_status <- function(job_id, status, output_manifest = NULL, cascade = FALSE) {
  directory <- Sys.getenv("BG_RECEIPT_DIR")
  tryCatch({
    key <- uuid::UUIDgenerate()
    manifest <- "-"
    if (!is.null(output_manifest)) {
      manifest <- paste0(key, ".json")
      writeLines(output_manifest, file.path(directory, manifest))
    }
    fields <- c("1", Sys.getenv("BG_ATTEMPT_ID"), Sys.getenv("BG_WORKER_JOB_ID"),
      Sys.getenv("BG_TASK_ID"), Sys.getenv("BG_EXECUTION"), Sys.getenv("BG_RESTART"),
      toupper(status), "-", format(Sys.time(), "%Y-%m-%dT%H:%M:%OS6Z", tz = "UTC"),
      job_id, manifest, as.integer(cascade), "-", key,
      Sys.getenv("BG_EVENT_STAGE", "-"), Sys.getenv("BG_EVENT_UNIT", "-"))
    if (length(fields) != 16L || any(grepl("[\t\r\n]", fields))) stop("Invalid receipt field")
    tmp <- tempfile(".event-", tmpdir = directory)
    writeLines(paste(fields, collapse = "\t"), tmp)
    if (!file.rename(tmp, file.path(directory, paste0(key, ".tsv")))) stop("rename failed")
  }, error = function(e) message("BrainGnomes receipt spool unavailable: ", conditionMessage(e)))
  invisible(NULL)
}

#' Read immutable events that have not been imported on this connection
#' @param con Tracking or preview connection.
#' @param unit_key Optional submitting work unit.
#' @return List of parsed events and their contract metadata.
#' @noRd
pending_worker_events <- function(con, unit_key = NULL) {
  if (!DBI::dbExistsTable(con, "job_submission_attempts")) return(list())
  # Leave damaged registrations and their receipts untouched. Inspection and
  # preflight expose the original metadata error and block ambiguous launches.
  query <- "SELECT contract_id, manifest_path, submission_state, unit_key,
    json_extract(tracking_metadata, '$.stage') AS stage FROM job_submission_attempts
    WHERE json_valid(tracking_metadata)"
  attempts <- if (is.null(unit_key)) DBI::dbGetQuery(con, query) else {
    DBI::dbGetQuery(con, paste(query, "AND unit_key = ?"), params = list(unit_key))
  }
  imported <- if (DBI::dbExistsTable(con, "worker_events")) {
    DBI::dbGetQuery(con, "SELECT path FROM worker_events")$path
  } else character()
  if (DBI::dbExistsTable(con, "worker_event_paths")) {
    imported <- unique(c(imported, DBI::dbGetQuery(con, "SELECT path FROM worker_event_paths")$path))
  }
  events <- list()
  errors <- character()
  for (i in seq_len(nrow(attempts))) {
    directory <- file.path(dirname(attempts$manifest_path[i]), "receipts-v1")
    if (!dir.exists(directory)) next
    if (attempts$submission_state[i] %in% c("SUBMITTING", "UNKNOWN")) {
      path <- file.path(dirname(directory), "submission-ack.json")
      if (file.exists(path) && !(path %in% imported)) {
        ack_event <- tryCatch({
          ack <- jsonlite::read_json(path)
          if (!identical(ack$contract_id, attempts$contract_id[i])) {
            stop("Invalid submission acknowledgement: ", path, call. = FALSE)
          }
          if (identical(ack$state, "ACCEPTED")) {
            job <- sub("\\[[0-9]+\\]", "[]", ack$job_id)
            list(path = path, contract = ack$contract_id,
              job = job, task = "allocation", instance = "0", restart = -1L, kind = "ACK",
              code = NA_integer_, stamp = ack$recorded_at, target = job, manifest = NA_character_,
              cascade = 0L, signal = "-", event_id = paste0(ack$contract_id, "/ack"))
          }
        }, error = function(e) {
          errors <<- c(errors, conditionMessage(e))
          NULL
        })
        if (!is.null(ack_event)) events[[length(events) + 1L]] <- ack_event
      }
    }
    if (file.access(directory, 5) != 0L) {
      errors <- c(errors, paste("Cannot read worker receipt directory:", directory))
      next
    }
    paths <- setdiff(list.files(directory, pattern = "[.]tsv$", full.names = TRUE), imported)
    for (path in paths) {
      event <- tryCatch(read_worker_event(path, attempts[i, , drop = FALSE]), error = function(e) {
        errors <<- c(errors, conditionMessage(e))
        NULL
      })
      if (!is.null(event)) events[[length(events) + 1L]] <- event
    }
  }
  attr(events, "errors") <- errors
  events
}

#' Decode one versioned receipt and its optional manifest
#' @param path Published event path.
#' @param attempt Registered attempt identity, stage and work unit.
#' @return Named event fields ready to import.
#' @noRd
read_worker_event <- function(path, attempt) {
  if (file.access(path, 4) != 0L) {
    stop("Cannot read worker receipt (permission denied): ", path, call. = FALSE)
  }
  line <- readLines(path, warn = FALSE)
  f <- if (length(line) == 1L) strsplit(line, "\t", fixed = TRUE)[[1L]] else character()
  if (length(f) %in% c(14L, 16L) && nzchar(f[1]) && f[1] != "1") {
    stop("Unsupported worker receipt schema version: ", path, call. = FALSE)
  }
  # Earlier bundles identify the work unit through the attempt alone.
  if (length(f) == 16L &&
      (!identical(f[15L], utils::URLencode(value_or_default(attempt$stage, "-"))) ||
       !identical(f[16L], utils::URLencode(value_or_default(attempt$unit_key, "-"))))) {
    stop("Receipt work unit differs from its contract: ", path, call. = FALSE)
  }
  if (!length(f) %in% c(14L, 16L) || any(!nzchar(f)) || f[1] != "1" ||
      f[2] != attempt$contract_id || !grepl("^[0-9]+$", f[6]) ||
      !f[7] %in% c("BIND","STARTED","EXIT","BOOTSTRAP","FAILED","FAILED_BY_EXT",
                    "CANCELLED","COMPLETED","QUEUED") ||
      (f[7] %in% c("BOOTSTRAP","EXIT") && !grepl("^[0-9]+$", f[8])) ||
      !grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}T[0-9:.]+Z$", f[9]) ||
      !grepl("^(-|[0-9]+)$", f[8]) || !grepl("^(-|[a-zA-Z0-9-]+[.]json)$", f[11]) ||
      !grepl("^[0-9A-Za-z.-]+$", f[14]) || !f[12] %in% c("0","1") || !grepl("^[0-9A-Za-z.-]+$", f[5])) {
    stop("Malformed worker receipt: ", path, call. = FALSE)
  }
  # Canonical PBS array allocation. A Slurm task may report its element ID.
  job <- sub("\\[[0-9]+\\]", "[]", f[3])
  target <- if (f[4] != "allocation" || f[10] == f[3]) job else sub("\\[[0-9]+\\]", "[]", f[10])
  manifest <- NA_character_
  if (f[11] != "-") {
    manifest_path <- file.path(dirname(path), f[11])
    if (file.access(manifest_path, 4) != 0L) {
      stop("Cannot read receipt manifest: ", manifest_path, call. = FALSE)
    }
    manifest <- paste(readLines(manifest_path, warn = FALSE), collapse = "\n")
  }
  if (!is.na(manifest) && !jsonlite::validate(manifest)) stop("Invalid receipt manifest: ", path, call. = FALSE)
  list(path = path, contract = f[2], job = job, task = f[4],
    instance = f[5], restart = as.integer(f[6]), kind = f[7], code = as.integer(if (f[8] == "-") NA else f[8]),
    stamp = f[9], target = target, manifest = manifest, cascade = as.integer(f[12]), signal = f[13], event_id = paste(f[2], f[14], sep = "/"))
}

#' Fold evidence for the latest execution of a single allocation
#' @param con Transaction connection containing the new events.
#' @param event Newly imported event.
#' @return NULL invisibly.
#' @noRd
apply_worker_outcome <- function(con, event) {
  row <- DBI::dbGetQuery(con, paste(
    "SELECT job_id, contract_id, sequence_id, job_manifest_path, status, time_started,",
    "exit_code, failure_category, output_manifest, scheduler_terminal_state",
    "FROM job_tracking WHERE job_id = ?"
  ), params = list(event$target))
  if (!nrow(row)) stop("Missing target allocation for worker receipt: ", event$path)
  history <- DBI::dbGetQuery(con, paste(
    "SELECT e.* FROM worker_events e JOIN job_submission_attempts a ON a.contract_id = e.contract",
    "WHERE e.target = ? AND (e.contract = ? OR (e.job != e.target AND a.run_id = ?))",
    "ORDER BY restart DESC, instance DESC, stamp DESC"), params = list(event$target, row$contract_id, row$sequence_id))
  if (!nrow(history)) stop("Receipt does not belong to target run: ", event$path)
  if (any(history$kind != "ACK")) history <- history[history$kind != "ACK", , drop = FALSE]
  own <- history[history$job == history$target, , drop = FALSE]
  # The sentinel owns the final aggregate for its controller and array, but
  # start time, exit code, and runtime receipt still belong to the target's own execution.
  aggregate <- history$job != history$target
  has_aggregate <- any(aggregate)
  if (has_aggregate) history <- history[aggregate, , drop = FALSE]
  if (all(history$task != "allocation")) {
    history <- history[history$kind == "STARTED", , drop = FALSE]
    if (!nrow(history)) return(invisible(NULL))
  } else {
    history <- history[history$task == "allocation", , drop = FALSE]
    history <- history[history$instance == history$instance[1L], , drop = FALSE]
  }
  terminal <- history$kind
  exit <- terminal %in% c("EXIT","BOOTSTRAP")
  terminal[exit] <- ifelse(history$code[exit] == 0, "COMPLETED", "FAILED")
  outcomes <- unique(terminal[terminal %in% c("COMPLETED","FAILED","CANCELLED","FAILED_BY_EXT")])
  if (has_aggregate) {
    own_is_alloc <- any(own$task == "allocation")
    own_alloc <- if (own_is_alloc) {
      a <- own[own$task == "allocation", , drop = FALSE]
      a[a$instance == a$instance[1L], , drop = FALSE]
    } else own
    started <- own_alloc$stamp[own_alloc$kind == "STARTED"]
    own_exit <- if (own_is_alloc) own_alloc$kind %in% c("EXIT", "BOOTSTRAP") else logical(0)
    exit_code_val <- if (any(own_exit)) own_alloc$code[own_exit][1L] else row$exit_code[[1L]]
    runtime_instance <- if (nrow(own_alloc)) own_alloc$instance[1L] else NA_character_
  } else {
    started <- history$stamp[history$kind == "STARTED"]
    exit_code_val <- if (any(exit)) history$code[exit][1L] else row$exit_code[[1L]]
    runtime_instance <- history$instance[1L]
  }
  ended <- history$stamp[terminal %in% outcomes]
  manifest <- history$manifest[!is.na(history$manifest)]
  status <- if (length(outcomes) > 1L) "UNKNOWN" else if (length(outcomes)) outcomes else if (length(started)) "STARTED" else "QUEUED"
  category <- if (length(outcomes) > 1L) "RECEIPT_CONFLICT" else if ("BOOTSTRAP" %in% history$kind) "BOOTSTRAP" else NA_character_
  # Scheduler terminal evidence survives delayed progress reports.
  if (!length(outcomes) && row$scheduler_terminal_state %in% c("FAILED","COMPLETED","CANCELLED")) return(invisible(NULL))
  # Verified output recovery survives late failure/cancellation or manifest-less receipts.
  if (identical(row$status[[1L]], "COMPLETED") && identical(row$failure_category[[1L]], "RECOVERED")) {
    if (!length(outcomes) || all(outcomes %in% c("FAILED", "CANCELLED"))) return(invisible(NULL))
    if (identical(status, "COMPLETED")) category <- "RECOVERED"
  }
  time_started_val <- if (length(started)) min(started) else row$time_started[[1L]]
  manifest_val <- if (length(manifest)) manifest[1L] else row$output_manifest[[1L]]
  DBI::dbExecute(con, paste("UPDATE job_tracking SET status=?, time_started=?, time_ended=?,",
    "exit_code=?, failure_category=?, output_manifest=? WHERE contract_id=?"),
    params = list(status, time_started_val,
      if (length(ended)) max(ended) else NA_character_, exit_code_val, category,
      manifest_val, row$contract_id))
  if (identical(category, "BOOTSTRAP")) DBI::dbExecute(con, paste(
    "UPDATE job_submission_attempts SET bootstrap_failure_path=? WHERE contract_id=?"),
    params = list(history$path[history$kind == "BOOTSTRAP"][1L], row$contract_id))
  if (!is.na(runtime_instance) && nzchar(runtime_instance) && !is.na(row$job_manifest_path)) {
    runtime <- file.path(dirname(row$job_manifest_path), paste0("runtime-", runtime_instance, ".json"))
    if (file.exists(runtime)) {
      verified <- jsonlite::read_json(runtime)
      DBI::dbExecute(con, paste("UPDATE job_tracking SET runtime_receipt_path=?, runtime_receipt_checksum=?,",
        "runtime_host=?, contract_status=? WHERE contract_id=?"), params = list(runtime,
          unname(tools::md5sum(runtime)), value_or_default(verified$runtime$system$nodename, NA_character_),
          toupper(verified$verification_status), row$contract_id))
    }
  }
  if (status %in% c("FAILED","FAILED_BY_EXT") && any(history$cascade == 1L)) {
    cascade_tracked_job_failure(NULL, event$target, connection = con)
  }
  invisible(NULL)
}

#' Apply pending receipts atomically, optionally to temporary preview tables
#' @param con Database connection.
#' @param events Parsed events.
#' @param preview Use connection-local copies and leave the durable database untouched.
#' @return Number of receipts examined.
#' @noRd
import_worker_events <- function(con, events, preview = FALSE) {
  if (!length(events)) return(invisible(0L))
  if (preview) {
    for (table in c("job_tracking", "job_submission_attempts", "worker_events", "worker_event_paths")) {
      ddl <- DBI::dbGetQuery(con, "SELECT sql FROM main.sqlite_master WHERE type='table' AND name=?", params = list(table))$sql
      if (!length(ddl)) next
      DBI::dbExecute(con, sub("^CREATE TABLE", "CREATE TEMP TABLE", ddl, ignore.case = TRUE))
      DBI::dbExecute(con, paste0("INSERT INTO temp.", table, " SELECT * FROM main.", table))
    }
  }
  DBI::dbExecute(con, paste("CREATE", if (preview) "TEMP" else "", "TABLE IF NOT EXISTS worker_events (",
    "path TEXT PRIMARY KEY, contract TEXT, job TEXT, task TEXT, instance TEXT, restart INTEGER,",
    "kind TEXT, code INTEGER, stamp TEXT, target TEXT, manifest TEXT, cascade INTEGER, signal TEXT, event_id TEXT UNIQUE)"))
  DBI::dbExecute(con, paste("CREATE", if (preview) "TEMP" else "", "TABLE IF NOT EXISTS worker_event_paths (",
    "path TEXT PRIMARY KEY, event_id TEXT NOT NULL)"))
  DBI::dbExecute(con, paste0("CREATE INDEX IF NOT EXISTS ", if (preview) "temp." else "",
    "worker_events_target ON worker_events(target)"))
  # Bind all issuing allocations first. Sentinel reports can precede a child's acknowledgement.
  bindings <- unique(data.frame(contract = vapply(events, "[[", "", "contract"),
    job = vapply(events, "[[", "", "job")))
  for (i in seq_len(nrow(bindings))) bind_submission_row(con, bindings$contract[i], bindings$job[i])
  changed <- character()
  for (e in events) {
    if (e$target != e$job) {
      related <- DBI::dbGetQuery(con, paste("SELECT 1 FROM job_submission_attempts a JOIN job_tracking j",
        "ON j.sequence_id=a.run_id WHERE a.contract_id=? AND j.job_id=? AND a.job_role='sentinel'"),
        params = list(e$contract, e$target))
      if (!nrow(related)) stop("Invalid sentinel target: ", e$path)
    }
    inserted <- DBI::dbExecute(con, paste0("INSERT INTO worker_events VALUES (",
      paste(rep("?", length(e)), collapse = ","), ") ON CONFLICT DO NOTHING"), params = unname(e))
    if (inserted > 0L) {
      changed <- c(changed, e$target)
    } else {
      stored <- DBI::dbGetQuery(con, "SELECT * FROM worker_events WHERE event_id=?", params = list(e$event_id))
      fields <- setdiff(names(e), "path")
      matches <- nrow(stored) == 1L && all(vapply(fields,
        function(field) identical(stored[[field]], e[[field]]), logical(1)))
      if (!matches) stop("Conflicting worker event identity: ", e$path)
      DBI::dbExecute(con, "INSERT OR IGNORE INTO worker_event_paths (path, event_id) VALUES (?, ?)",
        params = list(e$path, e$event_id))
    }
  }
  targets <- vapply(events, "[[", "", "target")
  for (e in events[match(unique(changed), targets)]) apply_worker_outcome(con, e)
  invisible(length(events))
}

#' Reconcile worker receipts on disk or open a read-only status overlay
#' @param sqlite_db Existing database path.
#' @param con Optional read-only connection receiving temporary preview tables.
#' @param unit_key Optional single work unit.
#' @return Number of receipts examined.
#' @noRd
reconcile_worker_receipts <- function(sqlite_db, con = NULL, unit_key = NULL) {
  if (!checkmate::test_file_exists(sqlite_db)) return(invisible(0L))
  reader <- if (is.null(con)) tracking_db_connect(sqlite_db) else con
  if (is.null(con)) on.exit(DBI::dbDisconnect(reader))
  events <- pending_worker_events(reader, unit_key)
  errors <- attr(events, "errors")
  if (!is.null(con)) {
    imported_n <- if (length(events)) {
      tryCatch(import_worker_events(con, events, preview = TRUE), error = function(e) {
        errors <<- c(errors, conditionMessage(e))
        0L
      })
    } else 0L
    if (length(errors)) warning(paste(errors, collapse = "\n"), call. = FALSE)
    return(invisible(imported_n))
  }
  if (!length(events)) {
    if (length(errors)) stop(paste(errors, collapse = "\n"), call. = FALSE)
    return(invisible(0L))
  }
  # Bound lock holding time by issuing allocation. Process sentinels last
  # so their cross-allocation reports can resolve acknowledged child attempts.
  groups <- split(events, vapply(events, "[[", "", "contract"))
  cross <- vapply(groups, function(group) any(vapply(group,
    function(event) event$job != event$target, logical(1))), logical(1))
  for (group in groups[order(cross)]) {
    tryCatch(
      job_submission_transaction(sqlite_db, function(writer) import_worker_events(writer, group)),
      error = function(e) errors <<- c(errors, conditionMessage(e))
    )
  }
  if (length(errors)) stop(paste(errors, collapse = "\n"), call. = FALSE)
  invisible(length(events))
}
