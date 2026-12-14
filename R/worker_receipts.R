#' Commit a worker transition and allocation binding together
#' @param job_id Allocation being reported, including sentinel targets.
#' @param status Lifecycle transition or wrapper exit.
#' @param output_manifest Optional serialized output inventory.
#' @param cascade Whether a failure blocks descendants.
#' @param code Wrapper exit code, or a dash for a status helper.
#' @param signal Terminating signal name, or a dash.
#' @return NULL invisibly. Reporting errors never change the payload exit.
#' @noRd
write_worker_status <- function(job_id, status, output_manifest = NULL, cascade = FALSE,
                                code = "-", signal = "-") {
  db <- Sys.getenv("sqlite_db")
  if (!nzchar(db)) return(invisible(NULL))
  directory <- Sys.getenv("BG_RECEIPT_DIR")
  tryCatch({
    # Generate the identity and timestamp once, even if COMMIT is ambiguous.
    key <- uuid::UUIDgenerate()
    manifest <- if (is.null(output_manifest)) "-" else paste0(key, ".json")
    fields <- c("1", Sys.getenv("BG_ATTEMPT_ID"), Sys.getenv("BG_WORKER_JOB_ID"),
      Sys.getenv("BG_TASK_ID"), Sys.getenv("BG_EXECUTION"), Sys.getenv("BG_RESTART"),
      toupper(status), code, format(Sys.time(), "%Y-%m-%dT%H:%M:%OS6Z", tz = "UTC"),
      job_id, manifest, as.integer(cascade), signal, key,
      Sys.getenv("BG_EVENT_STAGE", "-"), Sys.getenv("BG_EVENT_UNIT", "-"))
    if (length(fields) != 16L || anyNA(fields) || any(grepl("[\t\r\n]", fields))) stop("Invalid worker event")
    event <- decode_worker_event(fields, paste0("sqlite:", key), output_manifest)
    timeout <- suppressWarnings(as.numeric(Sys.getenv("BG_SQLITE_RETRY_SECONDS", "40")))
    if (!is.finite(timeout) || timeout < 0 || timeout > 40) timeout <- 40
    tryCatch({
      job_submission_transaction(db, function(con) {
        import_worker_events(con, list(event))
      }, timeout = timeout)
    }, error = function(e) {
      message("BrainGnomes SQLite status update failed for ", job_id, " (", status,
              "), saving fallback: ", conditionMessage(e))
      # Only failed deliveries need a file. Publish the event last so readers
      # can never observe a reference to an incomplete manifest.
      if (!nzchar(directory)) stop("Missing worker fallback directory")
      dir.create(directory, mode = "0700", showWarnings = FALSE)
      if (manifest != "-") writeLines(as.character(output_manifest), file.path(directory, manifest))
      tmp <- tempfile(".event-", tmpdir = directory)
      writeLines(paste(fields, collapse = "\t"), tmp)
      if (!file.rename(tmp, file.path(directory, paste0(key, ".tsv")))) stop("rename failed")
    })
  }, error = function(e) message("BrainGnomes worker status unavailable: ", conditionMessage(e)))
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
  if (!nrow(attempts)) return(list())
  # Healthy workers create no status files. Avoid scanning SQLite event
  # history on every inspection when there is nothing to replay.
  dirs <- file.path(dirname(attempts$manifest_path), "receipts-v1")
  has_files <- dir.exists(dirs)
  unbound <- attempts$submission_state %in% c("SUBMITTING", "UNKNOWN")
  if (!any(has_files | unbound)) return(list())
  imported <- if (DBI::dbExistsTable(con, "worker_events")) {
    DBI::dbGetQuery(con, "SELECT path FROM worker_events WHERE path NOT LIKE 'sqlite:%'")$path
  } else character()
  if (DBI::dbExistsTable(con, "worker_event_paths")) {
    imported <- unique(c(imported, DBI::dbGetQuery(con, "SELECT path FROM worker_event_paths")$path))
  }
  events <- list()
  errors <- character()
  for (i in which(has_files | unbound)) {
    directory <- dirs[i]
    if (unbound[i]) {
      path <- file.path(dirname(directory), "submission-ack.json")
      if (file.exists(path) && !(path %in% imported)) {
        ack_event <- tryCatch({
          ack <- jsonlite::read_json(path)
          if (!identical(ack$contract_id, attempts$contract_id[i]) ||
              !identical(ack$schema_version, "brain-gnomes-submission-ack-v1") ||
              !checkmate::test_choice(ack$state, c("ACCEPTED", "UNKNOWN", "REJECTED")) ||
              !checkmate::test_string(ack$recorded_at, min.chars = 1L)) {
            stop("Invalid submission acknowledgement: ", path, call. = FALSE)
          }
          if (identical(ack$state, "ACCEPTED")) {
            if (!checkmate::test_string(ack$job_id) ||
                !identical(parse_job_submission_id(ack$job_id, "qsub"), ack$job_id)) {
              stop("Invalid submission acknowledgement job ID: ", path, call. = FALSE)
            }
            job <- sub("\\[[0-9]+\\]", "[]", ack$job_id)
            list(path = path, contract = ack$contract_id,
              job = job, task = "allocation", instance = "0", restart = -1L, kind = "ACK",
              code = NA_integer_, stamp = ack$recorded_at, target = job, manifest = NA_character_,
              cascade = 0L, signal = "-", event_id = paste0(ack$contract_id, "/ack"))
          }
        }, error = function(e) {
          errors <<- c(errors, paste("Cannot parse submission acknowledgement", path, conditionMessage(e)))
          NULL
        })
        if (!is.null(ack_event)) events[[length(events) + 1L]] <- ack_event
      }
    }
    if (!has_files[i]) next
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
  decode_worker_event(f, path, attempt = attempt)
}

#' Normalize a worker transition for direct delivery or fallback replay
#' @param f Versioned status fields.
#' @param path Stable event source identifier or fallback file.
#' @param output_manifest In-memory inventory for a direct update.
#' @param attempt Registered metadata for a file read from disk.
#' @return Named fields matching the SQLite event table.
#' @noRd
decode_worker_event <- function(f, path, output_manifest = NULL, attempt = NULL) {
  if (length(f) %in% c(14L, 16L) && nzchar(f[1]) && f[1] != "1") {
    stop("Unsupported worker receipt schema version: ", path, call. = FALSE)
  }
  # Earlier bundles identify the work unit through the attempt alone.
  if (!is.null(attempt) && length(f) == 16L &&
      (!identical(f[15L], utils::URLencode(value_or_default(attempt$stage, "-"))) ||
       !identical(f[16L], utils::URLencode(value_or_default(attempt$unit_key, "-"))))) {
    stop("Receipt work unit differs from its contract: ", path, call. = FALSE)
  }
  if (!length(f) %in% c(14L, 16L) || any(!nzchar(f)) || f[1] != "1" ||
      (!is.null(attempt) && f[2] != attempt$contract_id) || !grepl("^[0-9]+$", f[6]) ||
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
  if (!identical(parse_job_submission_id(job, "qsub"), job) ||
      !identical(parse_job_submission_id(target, "qsub"), target)) {
    stop("Malformed worker receipt allocation: ", path, call. = FALSE)
  }
  manifest <- if (is.null(output_manifest)) NA_character_ else as.character(output_manifest)
  if (!is.null(attempt) && f[11] != "-") {
    manifest_path <- file.path(dirname(path), f[11])
    if (file.access(manifest_path, 4) != 0L) {
      stop("Cannot read receipt manifest: ", manifest_path, call. = FALSE)
    }
    manifest <- paste(readLines(manifest_path, warn = FALSE), collapse = "\n")
  }
  if (length(manifest) != 1L || (!is.na(manifest) && !jsonlite::validate(manifest))) stop("Invalid receipt manifest: ", path, call. = FALSE)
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
  aggregate <- history[history$job != history$target, , drop = FALSE]
  if (any(own$task == "allocation")) {
    own <- own[own$task == "allocation", , drop = FALSE]
    own <- own[own$instance == own$instance[1L], , drop = FALSE]
  } else {
    # Individual task exits never decide an array's aggregate outcome.
    own <- own[own$kind == "STARTED", , drop = FALSE]
  }
  # The sentinel controls only the aggregate outcome. Execution metadata
  # belongs to the target, even when its events arrive after the sentinel.
  history <- if (nrow(aggregate)) {
    aggregate[aggregate$instance == aggregate$instance[1L], , drop = FALSE]
  } else own
  if (!nrow(history)) return(invisible(NULL))
  terminal <- history$kind
  exit <- terminal %in% c("EXIT","BOOTSTRAP")
  terminal[exit] <- ifelse(history$code[exit] == 0, "COMPLETED", "FAILED")
  outcomes <- unique(terminal[terminal %in% c("COMPLETED","FAILED","CANCELLED","FAILED_BY_EXT")])
  started <- own$stamp[own$kind == "STARTED"]
  own_exit <- own$kind %in% c("EXIT", "BOOTSTRAP")
  runtime_instance <- own$instance[1L]
  ended <- history$stamp[terminal %in% outcomes]
  manifest <- history$manifest[!is.na(history$manifest)]
  status <- if (length(outcomes) > 1L) "UNKNOWN" else if (length(outcomes)) outcomes else if (length(started)) "STARTED" else "QUEUED"
  category <- if (length(outcomes) > 1L) "RECEIPT_CONFLICT" else if ("BOOTSTRAP" %in% history$kind) "BOOTSTRAP" else NA_character_
  if (!length(outcomes) && row$scheduler_terminal_state %in% c("FAILED","COMPLETED","CANCELLED")) return(invisible(NULL))
  # Keep the exact verified inventory and scheduler evidence. Delayed events
  # are retained in worker_events for audit, including mixed terminal reports.
  if (row$status %in% "COMPLETED" && row$failure_category %in% "RECOVERED") return(invisible(NULL))
  time_started_val <- if (length(started)) min(started) else NA_character_
  exit_code_val <- own$code[own_exit][1L]
  manifest_val <- manifest[1L]
  if (nrow(aggregate)) {
    if (is.na(time_started_val)) time_started_val <- row$time_started[[1L]]
    if (is.na(exit_code_val)) exit_code_val <- row$exit_code[[1L]]
    if (is.na(manifest_val)) manifest_val <- row$output_manifest[[1L]]
  }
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
    } else if (!nrow(aggregate)) {
      DBI::dbExecute(con, paste("UPDATE job_tracking SET runtime_receipt_path=NULL, runtime_receipt_checksum=NULL,",
        "runtime_host=NULL, contract_status=NULL WHERE contract_id=?"), params = list(row$contract_id))
    }
  }
  if (status %in% c("FAILED","FAILED_BY_EXT") && any(history$cascade == 1L)) {
    cascade_tracked_job_failure(NULL, event$target, connection = con)
  }
  invisible(NULL)
}

#' Prepare receipt tables, using temporary copies for read-only inspection
#' @param con Database connection.
#' @param preview Use connection-local tables.
#' @return NULL invisibly.
#' @noRd
prepare_worker_event_tables <- function(con, preview) {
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
  invisible(NULL)
}

#' Apply events for one issuing contract in the caller's transaction
#' @param con Database connection.
#' @param events Parsed events from one contract.
#' @return Number of events examined.
#' @noRd
import_worker_events <- function(con, events) {
  jobs <- unique(vapply(events, "[[", "", "job"))
  if (length(jobs) != 1L) stop("Conflicting scheduler allocations for one contract")
  bind_submission_row(con, events[[1L]]$contract, jobs[[1L]])
  changed <- character()
  for (e in events) {
    if (e$target != e$job) {
      related <- DBI::dbGetQuery(con, paste("SELECT 1 FROM job_submission_attempts a JOIN job_tracking j",
        "ON j.sequence_id=a.run_id AND j.unit_key=a.unit_key",
        "WHERE a.contract_id=? AND j.job_id=? AND a.job_role='sentinel'",
        "AND j.job_role IN ('controller','array') AND j.stage='postprocess'"),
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
      if (stored$path != e$path) {
        DBI::dbExecute(con, "INSERT OR IGNORE INTO worker_event_paths (path, event_id) VALUES (?, ?)",
          params = list(e$path, e$event_id))
      }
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
  preview <- !is.null(con)
  if (preview && length(events)) prepare_worker_event_tables(con, TRUE)
  imported <- 0L
  # Bound lock holding time by issuing allocation. Process sentinels last
  # so their cross-allocation reports can resolve acknowledged child attempts.
  groups <- split(events, vapply(events, "[[", "", "contract"))
  cross <- vapply(groups, function(group) any(vapply(group,
    function(event) event$job != event$target, logical(1))), logical(1))
  for (group in groups[order(cross)]) {
    count <- tryCatch({
      if (preview) {
        # A failed binding or conflicting event must roll back the entire
        # contract without discarding successful previews for other jobs.
        DBI::dbWithTransaction(con, import_worker_events(con, group))
      } else {
        job_submission_transaction(sqlite_db, function(writer) {
          prepare_worker_event_tables(writer, FALSE)
          import_worker_events(writer, group)
        })
      }
    }, error = function(e) {
      errors <<- c(errors, paste(group[[1L]]$contract, conditionMessage(e)))
      0L
    })
    imported <- imported + count
  }
  if (length(errors)) {
    message <- paste(errors, collapse = "\n")
    if (preview) warning(message, call. = FALSE) else stop(message, call. = FALSE)
  }
  invisible(imported)
}
