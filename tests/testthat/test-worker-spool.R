test_that("workers run behind a locked database and independent reconcilers converge", {
  skip_on_os("windows")
  root <- withr::local_tempdir()
  db <- file.path(root, "tracking.sqlite")
  create_tracking_db(db)
  count <- if (identical(Sys.getenv("BG_TEST_SCALE_RECEIPTS"), "1")) 101L else 3L
  if (count > 3L) skip_if(!nzchar(Sys.getenv("SLURM_JOB_ID")), "Run the scale fixture in an allocation")
  numbers <- seq_len(count)
  scripts <- character(count)
  bundle <- NULL
  for (i in numbers) {
    tracking <- list(sequence_id = "locked", stage = "example", unit_key = paste0("unit-", i),
      job_role = "subject", attempt = 1L)
    contract <- allocate_job_contract(db, tracking)
    execution <- prepare_job_execution(contract, paste("exit", i %% 2L * 7L), "sbatch",
      c(sqlite_db = db, BG_RUNTIME_BUNDLE = bundle))
    bundle <- execution$runtime$directory
    manifest <- write_job_manifest(contract, execution$script, "sbatch", "/fake/sbatch", "",
      execution$environment, FALSE, NULL, "afterok", "fixture", tracking)
    tracking$job_manifest_path <- manifest$path
    tracking$job_manifest_checksum <- manifest$checksum
    register_job_submission(db, contract, tracking)
    set_job_submission_state(db, contract$contract_id, "SUBMITTING")
    scripts[i] <- execution$script
  }
  launcher <- file.path(root, "launch.sh")
  writeLines(c("#!/bin/bash", "unset SLURM_ARRAY_JOB_ID SLURM_ARRAY_TASK_ID",
    paste0("cd ", shQuote(root)), paste0("(while [[ ! -e start ]]; do sleep 0.05; done; ",
      "SLURM_JOB_ID=", numbers, " bash ", shQuote(scripts), " > worker-", numbers, ".log 2>&1; ",
      "echo $? > code-", numbers, ") &"),
    "touch start", "wait"), launcher)
  # Keep the lock past the worker retry deadline to force the exceptional path.
  withr::local_envvar(BG_SQLITE_RETRY_SECONDS = "0.3")
  holder <- job_submission_connect(db)
  DBI::dbExecute(holder, "BEGIN IMMEDIATE")
  tryCatch(expect_equal(system2("bash", shQuote(launcher)), 0L), finally = {
    DBI::dbRollback(holder)
    DBI::dbDisconnect(holder)
  })
  codes <- vapply(file.path(root, paste0("code-", numbers)), function(file) as.integer(readLines(file)), 0L)
  expect_equal(unname(codes), numbers %% 2L * 7L)
  expect_true(all(read_job_submission_attempts(db)$submission_state == "SUBMITTING"))
  # Readers expose committed rows while warning about pending deliveries.
  expect_warning(expect_equal(nrow(get_tracked_job_status(sequence_id = "locked", sqlite_db = db)), 0L),
                 "Pending worker updates")
  expect_true(all(read_job_submission_attempts(db)$submission_state == "SUBMITTING"))
  results <- parallel::mclapply(1:2, function(i) reconcile_worker_status(db), mc.cores = 2L)
  expect_false(any(vapply(results, inherits, logical(1), "try-error")))
  expect_equal(reconcile_worker_status(db), 0L)
  expect_length(list.files(worker_fallback_dir(db)), 0L)
  con <- tracking_db_connect(db)
  on.exit(DBI::dbDisconnect(con))
  expect_false(DBI::dbExistsTable(con, "worker_events"))
  rows <- DBI::dbGetQuery(con, "SELECT * FROM job_tracking ORDER BY CAST(job_id AS INTEGER)")
  expect_equal(rows$status, ifelse(numbers %% 2L == 1L, "FAILED", "COMPLETED"))
  expect_equal(rows$exit_code, numbers %% 2L * 7L)
  expect_true(all(file.exists(rows$runtime_receipt_path)))
  expect_true(all(!is.na(rows$last_execution) & nzchar(rows$last_execution)))
})
