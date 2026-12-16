#' Read a run's withheld DICOM inputs without disclosing raw paths
#'
#' @param directory Run log directory.
#' @param id Run identity. Older reports have no embedded run ID.
#' @param strict Fail on malformed evidence when planning a retry.
#' @return Withheld sessions and verified substitutions, or NULL.
#' @noRd
read_withheld_inputs <- function(directory, id, strict = FALSE) {
  file <- file.path(directory, "dicom-preflight.json")
  if (!file.exists(file)) return(NULL)
  tryCatch({
    report <- jsonlite::read_json(file, simplifyVector = TRUE)
    fields <- c("sub_id", "ses_id", "route", "issue", "status")
    if (!is.data.frame(report) || !all(fields %in% names(report)) ||
        !is.character(report$sub_id) || anyNA(report$sub_id) ||
        any(!grepl("^[A-Za-z0-9]+$", report$sub_id)) ||
        any(!is.na(report$ses_id) & !grepl("^[A-Za-z0-9]+$", report$ses_id)) ||
        !all(report$route %in% c("withheld", "conversion", "existing_pending_validation")) ||
        !all(report$status %in% c("ok", "provisional", "quarantine", "warning")) ||
        !all(grepl("^[a-z_]*$", report$issue)) ||
        ("run_id" %in% names(report) && !all(report$run_id %in% id))) {
      stop("Invalid report")
    }
    # A companion session can only be excluded alongside a quarantined
    # session for the same participant.
    blocked <- report$route == "withheld"
    if (!all(report$sub_id[blocked] %in% report$sub_id[blocked & report$status == "quarantine"])) {
      stop("Inconsistent DICOM exclusion")
    }
    # A validated, published alternative can resolve an earlier exclusion.
    alternative <- report$route == "existing_pending_validation"
    marker <- file.path(directory, "bids-validated")
    if (any(alternative) && file.exists(marker) && identical(readLines(marker, warn = FALSE), id)) {
      published <- jsonlite::read_json(file.path(directory, "publication.json"), simplifyVector = TRUE)
      alternative <- alternative & identical(published$generation, id) &
        report$sub_id %in% published$eligible
    } else alternative[] <- FALSE
    held <- report[report$route == "withheld" | alternative, , drop = FALSE]
    if (!nrow(held)) return(NULL)
    # In mixed runs one bad session also withholds the participant's siblings.
    issue <- ifelse(held$status == "quarantine", held$issue, "other_session_withheld")
    unique(data.frame(run_id = id, sub_id = held$sub_id, ses_id = as.character(held$ses_id),
      issue = issue, withheld = held$route == "withheld",
      identified = "run_id" %in% names(report), stringsAsFactors = FALSE))
  }, error = function(e) {
    msg <- paste("Cannot read DICOM preflight evidence for run", id)
    if (strict) stop(msg, call. = FALSE)
    warning(msg, call. = FALSE)
    NULL
  })
}

#' Read participant decisions without exposing private paths in publisher errors
#' @param directory Run directory containing the publisher report.
#' @param id Expected run identifier.
#' @return One row per decision, or NULL for a missing, debug or invalid report.
#' @noRd
read_publication_decisions <- function(directory, id) {
  path <- file.path(directory, "publication.json")
  if (!file.exists(path)) return(NULL)
  tryCatch({
    report <- jsonlite::read_json(path)
    if (isTRUE(report$debug)) return(NULL)
    if (!is.list(report$eligible) || !is.list(report$rejected) ||
        !all(vapply(report$eligible, checkmate::test_string, logical(1L)))) {
      stop("Invalid publication report")
    }
    accepted <- unlist(report$eligible, use.names = FALSE)
    rejected <- names(report$rejected)
    subjects <- c(rejected, accepted)
    if (!identical(report$generation, id) || length(rejected) != length(report$rejected) ||
        anyDuplicated(subjects) || anyNA(subjects) || any(!grepl("^[A-Za-z0-9]+$", subjects))) {
      stop("Invalid publication report")
    }
    if (!length(subjects)) return(NULL)
    data.frame(run_id = id, sub_id = subjects, ses_id = NA_character_,
               issue = "publication_rejected", withheld = subjects %in% rejected)
  }, error = function(e) {
    warning("Cannot read BIDS publication decisions for run ", id, call. = FALSE)
    NULL
  })
}

#' Find unresolved DICOM and publication exclusions in a scope ordered newest run first
#'
#' @param scfg Project configuration.
#' @param ids Tracked run IDs in descending order, or a single historical ID.
#' @param jobs Annotated tracking rows before subject filtering.
#' @param subject_id Optional normalized subject.
#' @return Current exclusions and per-run history. DICOM screening is session-specific.
#'   Publication decisions apply to the participant and are superseded by later decisions.
#' @noRd
project_withheld_inputs <- function(scfg, ids, jobs, subject_id = NULL) {
  fields <- data.frame(run_id = character(), sub_id = character(),
    ses_id = character(), issue = character())
  result <- list(current = fields, history = fields)
  ids <- ids[!is.na(ids) & grepl("^[A-Za-z0-9_-]+$", ids)]
  root <- scfg$metadata$log_directory
  if (!length(ids) || !checkmate::test_string(root, min.chars = 1L)) return(result)
  paths <- file.path(root, "runs", ids)
  files <- which(file.exists(file.path(paths, "dicom-preflight.json")))
  # A worker can finish successfully while publication rejects its stage.
  # Track that decision separately from preflight and from scheduler status.
  published <- which(file.exists(file.path(paths, "publication.json")))
  decisions <- do.call(rbind, Map(read_publication_decisions, paths[published], ids[published]))
  if (!is.null(decisions)) {
    if (!is.null(subject_id)) decisions <- decisions[decisions$sub_id == subject_id, , drop = FALSE]
    current <- decisions$withheld & !duplicated(decisions$sub_id)
    result$current <- decisions[current, names(fields), drop = FALSE]
    result$history <- decisions[decisions$withheld, names(fields), drop = FALSE]
  }
  if (!length(files)) return(result)
  held <- do.call(rbind, Map(read_withheld_inputs, paths[files], ids[files]))
  if (is.null(held)) return(result)
  if (!is.null(subject_id)) held <- held[held$sub_id == subject_id, , drop = FALSE]
  # Reports arrive newest first. A matching conversion job takes precedence
  # over an older report even when screening was disabled for the newer run.
  key <- withheld_key(held)
  conversions <- jobs[jobs$stage %in% "bids_conversion", , drop = FALSE]
  converted <- withheld_key(conversions)
  ranks <- match(conversions$sequence_id, ids)
  latest <- order(ranks)
  newer <- ranks[latest][match(key, converted[latest])]
  keep <- held$withheld & !duplicated(key) & (is.na(newer) | newer >= match(held$run_id, ids))
  current <- rbind(result$current, held[keep, names(fields), drop = FALSE])
  rownames(current) <- NULL
  list(current = current, history = rbind(result$history, held[held$withheld, names(fields), drop = FALSE]))
}

#' Identify subject sessions without confusing a literal NA label with no session
#' @param rows Records with sub_id and ses_id.
#' @return One key per row.
#' @noRd
withheld_key <- function(rows) {
  paste(rows$sub_id, ifelse(is.na(rows$ses_id), "", rows$ses_id), sep = "/")
}

#' Include withheld sessions in subject summaries without inventing jobs
#' @param subjects Summaries for scheduled work.
#' @param held Scoped preflight exclusions.
#' @return Subject summaries with WITHHELD status for unscheduled inputs.
#' @noRd
withheld_subject_summary <- function(subjects, held) {
  if (!nrow(held)) return(subjects)
  rows <- unique(held[c("sub_id", "ses_id")])
  keys <- withheld_key(rows)
  current <- withheld_key(subjects)
  replace <- current %in% keys & subjects$status == "COMPLETED"
  subjects$status[replace] <- "WITHHELD"
  new <- rows[!keys %in% current, , drop = FALSE]
  if (nrow(new)) {
    new$status <- "WITHHELD"
    for (field in grep("^n_", names(subjects), value = TRUE)) new[[field]] <- 0L
    new$pct_completed <- NA_real_
    subjects <- rbind(subjects, new)
  }
  subjects
}

#' Display DICOM exclusions independently of scheduler failures
#' @param held Scoped table of withheld inputs.
#' @return NULL invisibly.
#' @noRd
print_withheld_inputs <- function(held) {
  if (!NROW(held)) return(invisible(NULL))
  publication <- held$issue == "publication_rejected"
  if (any(publication)) {
    cli::cli_alert_warning("BIDS publication excluded {sum(publication)} participant{?s}. Review publication.json in the affected run and rerun the corrected selection with run_project().")
  }
  if (any(!publication)) {
    n <- length(unique(held$sub_id[!publication]))
    cli::cli_alert_warning("DICOM preflight withheld {n} participant{?s} before submission.")
    cli::cli_text("Correct the inputs or heuristic and preview retry_project_run() with include_withheld = TRUE for the affected run.")
  }
  print(utils::head(held, 12L), row.names = FALSE)
  invisible(NULL)
}

#' Reconstruct only the requested work withheld before scheduler submission
#'
#' @param scfg Current project configuration.
#' @param id Historical run ID.
#' @return Exact conversion and downstream retry units or NULL.
#' @noRd
withheld_retry_units <- function(scfg, id) {
  directory <- run_provenance_directory(scfg, id)
  report <- read_withheld_inputs(directory, id, strict = TRUE)
  if (is.null(report) || !any(report$withheld)) return(NULL)
  held <- report[report$withheld, c("sub_id", "ses_id"), drop = FALSE]
  current <- inspect_project(scfg)$withheld
  # Publication failures require inspection of the whole selected participant.
  # They cannot authorize a DICOM retry or expand its original scope.
  current <- current[current$run_id == id & current$issue != "publication_rejected", , drop = FALSE]
  if (!nrow(current)) return(NULL)
  # Never partially replay a mixed participant when another session has
  # already been resubmitted under a different run.
  if (any(held$sub_id %in% current$sub_id & !withheld_key(held) %in% withheld_key(current))) {
    stop("Some withheld sessions were superseded. Review the participant before resubmitting.")
  }
  held <- unique(current[c("sub_id", "ses_id")])
  record <- get_run_provenance(scfg, id)
  request <- record$request
  steps <- request$steps
  if (!identical(record$run_id, id) || !"bids_conversion" %in% steps ||
      !all(steps %in% supported_project_steps())) {
    stop("Cannot establish the original DICOM retry scope.")
  }
  # Controllers that embed the run ID also retain the full pre-screening
  # selection. Never expand that selection from a mismatched report.
  subjects <- record$execution$subjects
  if (all(report$identified) && (!is.data.frame(subjects) ||
      !all(withheld_key(held) %in% withheld_key(subjects)))) {
    stop("Withheld inputs do not match the original subject selection.")
  }
  conversions <- transform(held, stage = "bids_conversion", stream = NA_character_)
  exact <- normalize_retry_work_units(request$work_units)
  if (!is.null(exact)) {
    if (!all(vapply(seq_len(nrow(held)), function(i) {
      retry_includes_unit(exact, "bids_conversion", held$sub_id[i], held$ses_id[i])
    }, logical(1)))) stop("Withheld inputs do not match the original retry scope.")
    downstream <- exact[exact$sub_id %in% held$sub_id &
      !exact$stage %in% c("flywheel_sync", "bids_conversion"), , drop = FALSE]
    return(normalize_retry_work_units(rbind(conversions, downstream)))
  }
  # Older controllers saved only eligible subjects. The preflight report
  # supplies withheld raw sessions even when those rows are absent there.
  sessions <- held
  if (is.data.frame(subjects)) {
    selected <- subjects[subjects$sub_id %in% held$sub_id, c("sub_id", "ses_id"), drop = FALSE]
    sessions <- unique(rbind(held, selected))
  }
  units <- list(conversions)
  for (stage in setdiff(steps, c("flywheel_sync", "bids_conversion"))) {
    streams <- switch(stage, postprocess = request$postprocess_streams,
      extract_rois = request$extract_streams, NA_character_)
    if (!length(streams)) stop("Cannot establish original streams for ", stage)
    for (stream in streams) {
      units[[length(units) + 1L]] <- data.frame(sessions, stage = stage, stream = stream)
    }
  }
  normalize_retry_work_units(do.call(rbind, units))
}
