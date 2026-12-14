#' Identify allocations whose tracking does not establish scheduler termination
#' @param jobs Tracking rows with status and optional scheduler terminal evidence.
#' @return Logical membership, including unknown states and unconfirmed blocks.
#' @noRd
pending_tracked_job_rows <- function(jobs) {
  status <- toupper(trimws(as.character(jobs$status)))
  terminal <- if ("scheduler_terminal_state" %in% names(jobs)) {
    toupper(trimws(as.character(jobs$scheduler_terminal_state)))
  } else rep(NA_character_, nrow(jobs))
  !status %in% c("COMPLETED", "FAILED", "CANCELLED", "FAILED_BY_EXT") |
    (status %in% "FAILED_BY_EXT" & !terminal %in% c("FAILED", "CANCELLED", "COMPLETED"))
}

#' Select tracking states that do not establish scheduler termination
#' @param fields Columns present in the tracking table.
#' @param table_alias Optional SQL alias for the tracking table.
#' @return A SQL predicate using only trusted internal column names.
#' @noRd
pending_tracked_job_clause <- function(fields, table_alias = NULL) {
  prefix <- if (is.null(table_alias)) "" else paste0(table_alias, ".")
  status <- paste0("COALESCE(UPPER(TRIM(", prefix, "status)), '')")
  unconfirmed <- if ("scheduler_terminal_state" %in% fields) {
    paste0(" AND COALESCE(UPPER(TRIM(", prefix, "scheduler_terminal_state)), '') NOT IN ('FAILED','CANCELLED','COMPLETED')")
  } else ""
  paste0("(", status, " NOT IN ('COMPLETED','FAILED','CANCELLED','FAILED_BY_EXT') OR (", status,
    " = 'FAILED_BY_EXT'", unconfirmed, "))")
}

#' Request Slurm cancellation for exact confirmed job identifiers
#'
#' Validates that supplied identifiers match Slurm numeric/array job ID syntax
#' before invoking `scancel`. Never raises an uncaught error when `scancel` is
#' absent or fails; returns structured status so reconciliation can preserve
#' unconfirmed rows safely.
#'
#' @param job_ids Character vector of Slurm job identifiers to cancel.
#' @param query_timeout Maximum seconds for the `scancel` invocation.
#' @return List with logical `ok` and character `detail`.
#' @noRd
cancel_slurm_jobs <- function(job_ids, query_timeout = 15L) {
  job_ids <- unique(trimws(as.character(job_ids)))
  job_ids <- job_ids[!is.na(job_ids) & nzchar(job_ids)]
  if (!length(job_ids)) return(list(ok = TRUE, detail = ""))
  invalid <- !grepl("^[0-9]+(_[0-9]+)?$", job_ids)
  if (any(invalid)) {
    return(list(
      ok = FALSE,
      detail = paste0("Refused to cancel non-Slurm job identifier(s): ", paste(job_ids[invalid], collapse = ", "))
    ))
  }
  if (!nzchar(Sys.which("scancel"))) {
    return(list(ok = FALSE, detail = "Scheduler command is unavailable: scancel"))
  }
  res <- tryCatch(
    suppressWarnings(system2("scancel", args = c("--ctld", "--state=PENDING", job_ids),
                             stdout = TRUE, stderr = TRUE, timeout = query_timeout)),
    error = function(e) structure(conditionMessage(e), status = 1L)
  )
  status <- attr(res, "status")
  ok <- is.null(status) || identical(as.integer(status), 0L)
  list(ok = ok, detail = trimws(paste(res, collapse = "\n")))
}

#' Reconcile active tracking rows against confirmed scheduler failures
#' @param sqlite_db Existing tracking database path.
#' @param unit_key Optional logical work unit to restrict the query.
#' @param job_role Optional role to restrict the query.
#' @param dry_run Return proposed changes without writing them.
#' @param jobs Optional preselected active tracking metadata, avoiding a second scan.
#' @return Scheduler observations and whether each proposed change was applied.
#' @noRd
reconcile_tracked_jobs <- function(sqlite_db, unit_key = NULL, job_role = NULL,
                                      dry_run = TRUE, jobs = NULL) {
  empty <- data.frame(job_id = character(), contract_id = character(),
    unit_key = character(), job_role = character(), scheduler = character(),
    status = character(), scheduler_status = character(), scheduler_reason = character(),
    query_detail = character(), action = character(), applied = logical())
  if (!checkmate::test_file_exists(sqlite_db)) return(empty)
  con <- DBI::dbConnect(RSQLite::SQLite(), sqlite_db, flags = RSQLite::SQLITE_RO,
                        synchronous = NULL)
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  RSQLite::sqliteSetBusyHandler(con, 10000L)
  if (is.null(jobs)) {
    if (dry_run) warn_pending_worker_status(sqlite_db) else reconcile_worker_status(sqlite_db, unit_key)
  }
  if (!DBI::dbExistsTable(con, "job_tracking")) return(empty)
  fields <- DBI::dbListFields(con, "job_tracking")
  columns <- c("job_id", "contract_id", "unit_key", "job_role", "scheduler", "status", "last_restart", "last_execution")
  selected <- ifelse(columns %in% fields, columns, paste("NULL AS", columns))
  query <- paste("SELECT", paste(selected, collapse = ","),
                 "FROM job_tracking WHERE", pending_tracked_job_clause(fields))
  params <- list()
  if (!is.null(unit_key)) {
    query <- paste(query, "AND unit_key = ? AND COALESCE(job_role, '') = ?")
    params <- list(unit_key, if (is.null(job_role) || is.na(job_role)) "" else job_role)
  }
  if (is.null(jobs)) {
    jobs <- if (length(params)) DBI::dbGetQuery(con, query, params = params) else {
      DBI::dbGetQuery(con, query)
    }
  }
  # Older databases have no execution columns (SELECT NULL returns logical NA).
  # Coerce to typed NA and never substitute a newer execution after accounting.
  jobs$last_restart <- if ("last_restart" %in% names(jobs)) as.integer(jobs$last_restart) else rep(NA_integer_, nrow(jobs))
  jobs$last_execution <- if ("last_execution" %in% names(jobs)) as.character(jobs$last_execution) else rep(NA_character_, nrow(jobs))
  jobs$scheduler_status <- rep(NA_character_, nrow(jobs))
  jobs$scheduler_reason <- rep(NA_character_, nrow(jobs))
  jobs$query_detail <- rep(NA_character_, nrow(jobs))
  missing_scheduler <- is.na(jobs$scheduler) | !nzchar(trimws(jobs$scheduler))
  jobs$query_detail[missing_scheduler] <- "Tracking record has no scheduler identity; restore it from submission evidence before recovery."
  jobs$action <- rep("UNCHANGED", nrow(jobs))
  jobs$applied <- rep(FALSE, nrow(jobs))
  if (!nrow(jobs)) return(jobs)
  for (scheduler in unique(jobs$scheduler)) {
    index <- which(!is.na(jobs$scheduler) & jobs$scheduler == scheduler)
    if (!length(index)) next
    # Bound command lengths and batch accounting requests rather than querying
    # each participant separately. No output files are examined here.
    chunks <- split(index, ceiling(seq_along(index) / 200L))
    for (chunk in chunks) {
      observed <- scheduler_job_status(unique(jobs$job_id[chunk]), scheduler)
      jobs$scheduler_status[chunk] <- observed$scheduler_status[
        match(jobs$job_id[chunk], observed$job_id)
      ]
      if ("scheduler_reason" %in% names(observed)) {
        jobs$scheduler_reason[chunk] <- observed$scheduler_reason[match(jobs$job_id[chunk], observed$job_id)]
      }
      if ("query_detail" %in% names(observed)) {
        jobs$query_detail[chunk] <- observed$query_detail[match(jobs$job_id[chunk], observed$job_id)]
      }
      if (all(observed$scheduler_status %in% "UNAVAILABLE")) {
        remaining <- index[index > max(chunk)]
        jobs$scheduler_status[remaining] <- "UNAVAILABLE"
        jobs$query_detail[remaining] <- jobs$query_detail[[chunk[[1L]]]]
        break
      }
    }
  }
  failed <- jobs$scheduler_status %in% c("FAILED", "CANCELLED")
  impossible_dep <- tolower(trimws(as.character(jobs$scheduler))) %in% c("slurm", "sbatch") &
    jobs$scheduler_status %in% "QUEUED" &
    tolower(trimws(as.character(jobs$scheduler_reason))) %in% "dependencyneversatisfied"
  jobs$action[failed] <- "UPDATE_TERMINAL_FAILURE"
  jobs$action[impossible_dep] <- "CANCEL_IMPOSSIBLE_DEPENDENCY"
  jobs$action[jobs$scheduler_status %in% "COMPLETED"] <- "VERIFY_OUTPUTS"
  jobs$action[is.na(jobs$scheduler_status) | jobs$scheduler_status %in%
                c("MISSING", "UNKNOWN", "UNAVAILABLE")] <- "CONFIRM_OUTCOME"
  if ("failure_category" %in% fields) {
    # An accepted cancellation can precede accounting by several polls.
    # Keep its cause across calls without treating the request as termination.
    pending <- DBI::dbGetQuery(con, paste("SELECT job_id, failure_category FROM job_tracking WHERE",
      pending_tracked_job_clause(fields),
      "AND failure_category IN ('STATUS_CONFLICT', 'RECEIPT_CONFLICT', 'DEPENDENCY')"))
    category <- pending$failure_category[match(jobs$job_id, pending$job_id)]
    awaiting <- category %in% "DEPENDENCY"
    jobs$action[awaiting & !failed & !jobs$scheduler_status %in% c("RUNNING", "SUSPENDED", "COMPLETED")] <-
      "CANCELLATION_PENDING"
    jobs$action[category %in% c("STATUS_CONFLICT", "RECEIPT_CONFLICT")] <- "REVIEW_STATUS_CONFLICT"
  }
  for (i in which(jobs$action != "REVIEW_STATUS_CONFLICT" & jobs$scheduler_status %in% c("COMPLETED", "FAILED", "CANCELLED"))) {
    inventory <- verified_worker_outputs(con, jobs$contract_id[i],
      expected_execution = jobs$last_execution[i], expected_restart = jobs$last_restart[i])
    if (!is.null(inventory)) {
      jobs$action[i] <- "RECOVER_VERIFIED_OUTPUTS"
      if (!"verified_manifest" %in% names(jobs)) jobs$verified_manifest <- NA_character_
      if (!"verified_execution" %in% names(jobs)) jobs$verified_execution <- NA_character_
      jobs$verified_execution[i] <- attr(inventory, "execution")
      jobs$verified_manifest[i] <- inventory
    }
  }
  if (dry_run) {
    # Preview the same eligibility checks as live preflight. Revalidate any
    # eligible rows immediately before cancellation if the preview is applied.
    candidates <- which(jobs$action %in% "CANCEL_IMPOSSIBLE_DEPENDENCY")
    for (chunk in split(candidates, ceiling(seq_along(candidates) / 200L))) {
      safe <- verified_dependency_targets(con, jobs[chunk, , drop = FALSE])
      jobs$action[chunk[!safe]] <- "REVIEW_IMPOSSIBLE_DEPENDENCY"
    }
  } else {
    jobs <- apply_tracked_job_repairs(sqlite_db, jobs)
  }
  jobs
}

#' Match a live impossible dependency to the same sealed worker and database row
#'
#' @param con Tracking connection, outside a write transaction.
#' @param jobs A bounded set of candidate Slurm observations.
#' @return A logical vector indicating which job IDs are safe to cancel.
#' @noRd
verified_dependency_targets <- function(con, jobs) {
  refused <- rep(FALSE, nrow(jobs))
  fields <- DBI::dbListFields(con, "job_tracking")
  required <- c("contract_id", "job_manifest_path", "last_restart", "last_execution", "failure_category")
  if (!all(required %in% fields)) return(refused)

  # The queue can change between inspection and application. An ID alone
  # can refer to a different allocation after a restart or ID rollover.
  live <- slurm_pending_job_reasons(jobs$job_id)
  if (!nrow(live)) return(refused)
  identity <- live[match(jobs$job_id, live$JobID), , drop = FALSE]
  policy <- if (DBI::dbExistsTable(con, "job_submission_attempts")) paste(
    "AND NOT EXISTS (SELECT 1 FROM job_submission_attempts a WHERE a.contract_id = j.contract_id",
    "AND (a.submission_state != 'ACCEPTED' OR a.scheduler_job_id IS NOT j.job_id OR",
    "CASE WHEN json_valid(a.tracking_metadata) THEN",
    "lower(json_extract(a.tracking_metadata, '$.kill_on_invalid_dep')) = 'no' OR",
    "lower(json_extract(a.tracking_metadata, '$.dependency_condition')) = 'afterany'",
    "ELSE 1 END))"
  ) else ""
  current <- DBI::dbGetQuery(con, paste(
    "SELECT job_id, contract_id, job_manifest_path, status, last_restart, last_execution",
    "FROM job_tracking j WHERE job_id IN (", paste(rep("?", nrow(jobs)), collapse = ","), ")",
    "AND lower(scheduler) IN ('slurm', 'sbatch') AND", pending_tracked_job_clause(fields, "j"),
    "AND failure_category IS NULL", policy
  ), params = as.list(jobs$job_id))
  current <- current[match(jobs$job_id, current$job_id), , drop = FALSE]
  vapply(seq_len(nrow(jobs)), function(i) {
    contract <- jobs$contract_id[i]
    path <- current$job_manifest_path[i]
    isTRUE(identity$State[i] == "PENDING" && identity$Reason[i] == "DependencyNeverSatisfied" &&
      !is.na(contract) && nzchar(contract) && identical(current$contract_id[i], contract) &&
      !is.na(path) && basename(dirname(path)) == contract &&
      identity$Command[i] == file.path(dirname(path), "execution", "worker.sh") &&
      current$status[i] %in% c("QUEUED", "FAILED_BY_EXT") && current$status[i] == jobs$status[i] &&
      identical(current$last_restart[i], jobs$last_restart[i]) &&
      identical(current$last_execution[i], jobs$last_execution[i]))
  }, logical(1))
}

#' Apply observed repairs and recheck impossible Slurm dependencies before cancellation
#' @param sqlite_db Existing tracking database.
#' @param jobs Scheduler observations from reconcile_tracked_jobs().
#' @return Observations with applied flags, preserving concurrent worker changes.
#' @noRd
apply_tracked_job_repairs <- function(sqlite_db, jobs) {
  jobs$applied <- rep(FALSE, nrow(jobs))
  impossible <- which(jobs$action %in% "CANCEL_IMPOSSIBLE_DEPENDENCY")
  requested <- rep(FALSE, nrow(jobs))
  if (length(impossible)) {
    con <- job_submission_connect(sqlite_db)
    # Keep Slurm calls outside write transactions, including on partial failures.
    tryCatch({
      for (chunk in split(impossible, ceiling(seq_along(impossible) / 200L))) {
        safe <- verified_dependency_targets(con, jobs[chunk, , drop = FALSE])
        review <- chunk[!safe]
        if (length(review)) {
          jobs$action[review] <- "REVIEW_IMPOSSIBLE_DEPENDENCY"
          jobs$query_detail[review] <- paste("Cancellation skipped. Check worker identity, current state",
                                             "and dependency policy before manual recovery.")
        }
        target <- chunk[safe]
        if (!length(target)) next
        ids <- jobs$job_id[target]
        result <- cancel_slurm_jobs(ids)
        # A nonzero batch exit can still mean some requests succeeded.
        confirm <- scheduler_job_status(ids, scheduler = "slurm")
        status <- confirm$scheduler_status[match(ids, confirm$job_id)]
        jobs$scheduler_status[target] <- status
        terminal <- status %in% c("CANCELLED", "FAILED")
        changed <- status %in% c("RUNNING", "SUSPENDED", "COMPLETED")
        jobs$action[target[changed]] <- "CONFIRM_OUTCOME"
        jobs$action[target[status %in% "COMPLETED"]] <- "VERIFY_OUTPUTS"
        pending <- target[!terminal & !changed]
        if (length(pending)) {
          if (isTRUE(result$ok)) {
            requested[pending] <- TRUE
            jobs$action[pending] <- "CANCELLATION_PENDING"
            detail <- "Cancellation requested. Awaiting Slurm terminal confirmation."
          } else {
            jobs$action[pending] <- "CANCELLATION_FAILED"
            detail <- paste("Slurm cancellation failed.", result$detail)
          }
          previous <- jobs$query_detail[pending]
          jobs$query_detail[pending] <- trimws(paste(ifelse(is.na(previous), "", previous), detail))
        }
      }
    }, finally = DBI::dbDisconnect(con))
  }

  failed <- jobs$scheduler_status %in% c("FAILED", "CANCELLED") & jobs$action != "REVIEW_STATUS_CONFLICT"
  recovered <- jobs$action %in% "RECOVER_VERIFIED_OUTPUTS"
  if (!any(failed | recovered | requested)) return(jobs)
  con <- job_submission_connect(sqlite_db)
  fields <- tryCatch(DBI::dbListFields(con, "job_tracking"),
                     finally = DBI::dbDisconnect(con))
  if (!all(c("contract_id", "scheduler_terminal_state", "failure_category", "last_restart", "last_execution") %in% fields)) {
    ensure_tracking_db_schema(sqlite_db)
  }
  jobs$last_restart <- if ("last_restart" %in% names(jobs)) as.integer(jobs$last_restart) else rep(NA_integer_, nrow(jobs))
  jobs$last_execution <- if ("last_execution" %in% names(jobs)) as.character(jobs$last_execution) else rep(NA_character_, nrow(jobs))
  if (!"verified_execution" %in% names(jobs)) jobs$verified_execution <- jobs$last_execution
  job_submission_transaction(sqlite_db, function(connection) {
    for (index in which(recovered)) {
      jobs$applied[[index]] <<- DBI::dbExecute(connection, paste(
        "UPDATE job_tracking SET status='COMPLETED', time_ended=?, scheduler_terminal_state=?,",
        "last_execution=COALESCE(last_execution, ?), output_manifest=?, failure_category='RECOVERED' WHERE job_id=? AND contract_id=? AND status IS ?",
        "AND last_restart IS ? AND last_execution IS ?"
      ), params = list(job_contract_timestamp(), jobs$scheduler_status[index],
        jobs$verified_execution[index], jobs$verified_manifest[index],
        jobs$job_id[index], jobs$contract_id[index], jobs$status[index], jobs$last_restart[index], jobs$last_execution[index])) == 1L
    }
    for (index in which(requested)) {
      # Leave the job pending and protected from duplicate submissions. The
      # next poll may see only CANCELLED, with no remaining controller reason.
      DBI::dbExecute(connection, paste(
        "UPDATE job_tracking SET failure_category = 'DEPENDENCY'",
        "WHERE job_id = ? AND contract_id = ? AND status IS ? AND failure_category IS NULL",
        "AND last_restart IS ? AND last_execution IS ?"
      ), params = list(jobs$job_id[index], jobs$contract_id[index], jobs$status[index],
                       jobs$last_restart[index], jobs$last_execution[index]))
    }
    for (index in which(failed & !recovered)) {
      # A worker may already have marked a child blocked through its parent.
      # Slurm can also cancel the child before the first reconciliation.
      blocked <- toupper(trimws(jobs$status[index])) %in% "FAILED_BY_EXT" ||
        (tolower(jobs$scheduler[index]) %in% c("slurm", "sbatch") &&
           jobs$scheduler_reason[index] %in% "DependencyNeverSatisfied")
      jobs$applied[[index]] <<- DBI::dbExecute(connection, paste(
        "UPDATE job_tracking SET status = CASE WHEN failure_category = 'DEPENDENCY'",
        "THEN 'FAILED_BY_EXT' ELSE ? END, scheduler_terminal_state = ?,",
        "time_ended = COALESCE(time_ended, ?), failure_category = COALESCE(failure_category, ?)",
        "WHERE job_id = ? AND contract_id IS ? AND status IS ?",
        "AND last_restart IS ? AND last_execution IS ?",
        "AND COALESCE(failure_category, '') NOT IN ('STATUS_CONFLICT', 'RECEIPT_CONFLICT')"
      ), params = list(if (blocked) "FAILED_BY_EXT" else jobs$scheduler_status[index],
                       jobs$scheduler_status[index], job_contract_timestamp(),
                       if (blocked) "DEPENDENCY" else "SCHEDULER", jobs$job_id[index],
                       jobs$contract_id[index], jobs$status[index], jobs$last_restart[index],
                       jobs$last_execution[index])) == 1L
    }
  })
  jobs
}
