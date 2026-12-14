test_that("Slurm cancels afterok, runs afterany and reconciles a stranded legacy worker", {
  skip_if(Sys.getenv("BG_TEST_SLURM_DEPENDENCIES") != "1",
          "Set BG_TEST_SLURM_DEPENDENCIES=1 to submit synthetic Slurm jobs")
  skip_on_os("windows")
  skip_if(any(!nzchar(Sys.which(c("sbatch", "sacct", "squeue", "scancel")))))
  root <- withr::local_tempdir()
  db <- file.path(root, "tracking.sqlite")
  create_tracking_db(db)
  jobs <- character()
  on.exit({
    if (length(jobs)) suppressWarnings(system2("scancel", jobs, stdout = FALSE, stderr = FALSE))
  }, add = TRUE)

  # Submit a tiny job and retain only its own numeric allocation ID for cleanup.
  submit <- function(script, condition = "afterok", parent = NULL, options = "") {
    id <- cluster_job_submit(script, scheduler = "slurm", echo = FALSE, fail_on_error = TRUE,
      sched_args = paste("--job-name=bg-dep-test --time=00:01:00 --ntasks=1 --mem=256M",
                         "--chdir=/tmp --output=/dev/null --error=/dev/null", options),
      wait_jobs = parent, wait_signal = condition)
    stopifnot(length(id) == 1L, grepl("^[0-9]+$", id))
    jobs <<- c(jobs, as.character(id))
    as.character(id)
  }

  # The synthetic script is copied by sbatch and never needs a shared checkout.
  parent <- submit("sleep 10; exit 9")
  auto <- submit("exit 0", parent = parent)
  always <- submit("exit 0", "afterany", parent)
  contract <- allocate_job_contract(db, list(sequence_id = "test"))
  wrapper <- file.path(contract$directory, "execution", "worker.sh")
  dir.create(dirname(wrapper), recursive = TRUE)
  writeLines(c("#!/bin/bash", "exit 0"), wrapper)
  # Reproduce a pre-upgrade tracked allocation on either Slurm site policy.
  legacy <- submit(wrapper, parent = parent, options = "--kill-on-invalid-dep=no")
  con <- job_submission_connect(db)
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  DBI::dbExecute(con, paste(
    "INSERT INTO job_tracking (job_id, scheduler, status, contract_id, job_manifest_path)",
    "VALUES (?, 'slurm', 'QUEUED', ?, ?)"
  ), params = list(legacy, contract$contract_id, contract$manifest_path))

  for (i in seq_len(30L)) {
    status <- scheduler_job_status(jobs, "slurm")
    if (identical(status$scheduler_status, c("FAILED", "CANCELLED", "COMPLETED", "QUEUED")) &&
        identical(status$scheduler_reason[4], "DependencyNeverSatisfied")) break
    Sys.sleep(4)
  }
  expect_identical(status$scheduler_status, c("FAILED", "CANCELLED", "COMPLETED", "QUEUED"))
  expect_identical(reconcile_tracked_jobs(db)$action, "CANCEL_IMPOSSIBLE_DEPENDENCY")
  for (i in seq_len(10L)) {
    observed <- reconcile_tracked_jobs(db, dry_run = FALSE)
    if (isTRUE(observed$applied)) break
    Sys.sleep(3)
  }
  row <- DBI::dbGetQuery(con, "SELECT status, scheduler_terminal_state, failure_category FROM job_tracking")
  expect_identical(row$status, "FAILED_BY_EXT")
  expect_identical(row$scheduler_terminal_state, "CANCELLED")
  expect_identical(row$failure_category, "DEPENDENCY")
  expect_equal(nrow(reconcile_tracked_jobs(db, dry_run = FALSE)), 0L)
  if (identical(row$scheduler_terminal_state, "CANCELLED")) jobs <- character()
})
