#!/usr/bin/env Rscript
# 
# Command-line version of 'update_tracked_job_status'
# Used for jobs submitted to 'cluster_job_submit' that are command-line only 
# retrieve in code using:   upd_job_status_path <- system.file("upd_job_status.R", package = "BrainGnomes")
# example status update: paste("Rscript", upd_job_status_path, "--job_id" , JOBID, "--sqlite_db", SQLITE_DB, "--status", STATUS)
# example with manifest:  paste("Rscript", upd_job_status_path, "--job_id" , JOBID, "--sqlite_db", SQLITE_DB, "--status", "COMPLETED", "--output_dir", OUTPUT_DIR)

# Ensure BrainGnomes is discoverable when scheduler jobs do not export R_LIBS_USER.
pkg_dir <- Sys.getenv("pkg_dir", unset = "")
if (nzchar(pkg_dir)) {
  lib_dir <- dirname(pkg_dir)
  if (!(lib_dir %in% .libPaths())) .libPaths(c(lib_dir, .libPaths()))
}

print_help <- function() {
  cat(paste("This script makes a call to the `update_tracked_job_status` command and is to be",
            "used internally in command-line only scripts submitted to `cluster_job_submit`.",
            "Options:",
            "  --job_id <job_id>: The job id of the job whose status is to be updated.",
            "  --sqlite_db <sqlite_db>: The path to the tracking SQLite database (NULL or empty disables tracking).",
            "  --status <status>: The new status of the job specified by `--job_id`.",
            "                     One of QUEUED, STARTED, COMPLETED, FAILED, or FAILED_BY_EXT",
            "  --output_dir <dir>: Directory to capture output manifest from (only used when status is COMPLETED).",
            "                      If provided, captures file inventory (paths, sizes, mtimes) for later verification.",
            "  --output_manifest_file <file>: JSON manifest file to store directly when status is COMPLETED.",
            "                                Takes precedence over --output_dir.",
            "  --cascade: If specified, then new status will cascade to child jobs.",
            "             Only works for status 'FAILED'/'FAILED_BY_EXT'",
            "  --help: Print the help menu",
            "\n\n",
            sep = "\n"
  ))
}

#read in command line arguments
tmp <- commandArgs(trailingOnly = TRUE)
if ("--help" %in% tmp) { print_help(); quit(save = "no", status = 0) }

args <- BrainGnomes:::parse_cli_path_args(tmp)

# The general parser collapses argv whitespace, which turns an explicitly empty
# value into a bare flag. Preserve the shell's empty-database tracking opt-out.
sqlite_arg_index <- match("--sqlite_db", tmp)
if ((!is.na(sqlite_arg_index) && sqlite_arg_index < length(tmp) &&
     identical(tmp[[sqlite_arg_index + 1L]], "")) || "--sqlite_db=" %in% tmp) {
  args$sqlite_db <- NULL
}

# convert string versions of NULL to regular NULL
if (isTRUE(args$job_id == "NULL")) args$job_id <- NULL
if (isTRUE(args$sqlite_db == "NULL")) args$sqlite_db <- NULL
if (isTRUE(args$status == "NULL")) args$status <- NULL
args$cascade <- isTRUE(args$cascade)
if (isTRUE(args$output_dir == "NULL")) args$output_dir <- NULL
if (isTRUE(args$output_manifest_file == "NULL")) args$output_manifest_file <- NULL

# Low-level submission APIs allow intentionally untracked jobs. Preserve that
# opt-out, but require strict persistence whenever a database path is supplied.
if (is.null(args$sqlite_db) || identical(args$sqlite_db, "")) {
  quit(save = "no", status = 0)
}

# Very short jobs, especially array tasks, can start before the submission
# process has finished inserting their tracking row. Resolve/retry here so the
# STARTED receipt is not lost to that scheduler race.
if (!nzchar(Sys.getenv("BG_RECEIPT_DIR")) && isTRUE(toupper(args$status) == "STARTED")) {
  for (attempt in seq_len(40L)) {
    resolved_job_id <- BrainGnomes:::resolve_tracked_job_id(
      args$sqlite_db, args$job_id
    )
    if (!is.null(resolved_job_id)) {
      args$job_id <- resolved_job_id
      break
    }
    Sys.sleep(0.25)
  }
}

# Capture output manifest if status is COMPLETED.
output_manifest <- NULL
if (isTRUE(toupper(args$status) == "COMPLETED")) {
  if (!is.null(args$output_manifest_file) && file.exists(args$output_manifest_file)) {
    output_manifest <- paste(readLines(args$output_manifest_file, warn = FALSE), collapse = "\n")
  } else if (!is.null(args$output_dir)) {
    output_manifest <- BrainGnomes:::capture_output_manifest(args$output_dir)
  }
}

tryCatch({
  BrainGnomes::update_tracked_job_status(
    job_id = args$job_id,
    sqlite_db = args$sqlite_db,
    status = args$status,
    output_manifest = output_manifest,
    cascade = args$cascade,
    strict = TRUE
  )
}, error = function(e) {
  msg <- paste(
    "ERROR: Failed to update tracked job status in SQLite.",
    conditionMessage(e),
    sep = "\n"
  )
  cat(msg, "\n", file = stderr())
  quit(save = "no", status = 1)
})
