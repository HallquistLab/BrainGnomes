# Register one allocation for tests that interleave direct updates and replay.
race_allocation <- function(db, id, role = "subject", stage = "postprocess", key = "unit", env = character(),
                            staged = NULL) {
  tr <- list(stage = stage, job_name = paste0(stage, "_sub-01"), job_role = role,
             sequence_id = "run", scheduler = "slurm", unit_key = key, attempt = 1L)
  tr$requires_publication <- staged
  contract <- allocate_job_contract(db, tr)
  manifest <- write_job_manifest(contract, "true", "sbatch", "/fake/sbatch", "", env,
                                 FALSE, NULL, "afterok", "fixture", tr)
  tr$job_manifest_path <- manifest$path
  tr$job_manifest_checksum <- manifest$checksum
  register_job_submission(db, contract, tr)
  bind_job_submission(db, contract$contract_id, id)
  c(contract, list(id = id, db = db))
}

# Deliver a worker transition immediately or leave one pending file.
race_update <- function(job, kind, restart = 0L, target = job$id, code = NA_integer_,
                        task = "allocation", pending = FALSE, manifest = NA_character_, rt = NULL,
                        cascade = FALSE) {
  update <- list(schema_version = "brain-gnomes-worker-status-v1",
    contract_id = job$contract_id, job_id = job$id, target_job_id = target,
    task_id = task, execution = paste0("exec", restart), restart = restart, kind = kind,
    exit_code = code, timestamp = "2026-12-12T10:00:00Z", cascade = cascade, signal = "-",
    output_manifest = manifest, runtime_info = rt, stage = job$stage, unit_key = job$unit_key)
  if (pending) return(write_worker_fallback_file(worker_fallback_dir(job$db), update))
  job_submission_transaction(job$db, function(con) apply_worker_status_update(con, update))
}

test_that("a requeue between observation and repair invalidates failures and verified completions", {
  root <- withr::local_tempdir()
  db <- file.path(root, "tracking.sqlite")
  marker <- file.path(root, "complete")
  output <- file.path(root, "output")
  dir.create(output)
  job <- race_allocation(db, "701", stage = "fmriprep", env = c(complete_file = marker))
  race_update(job, "STARTED")
  local_mocked_bindings(scheduler_job_status = function(job_ids, scheduler) {
    data.frame(job_id = job_ids, scheduler_status = "CANCELLED")
  })
  failure <- reconcile_tracked_jobs(db)
  writeLines(c("timestamp", paste(job$contract_id, "exec0", output, sep = "\t")), marker)
  writeLines("image", file.path(output, "sub-01_desc-preproc_T1w.nii"))
  recovery <- reconcile_tracked_jobs(db, jobs = read_submission_preflight_records(db)$jobs)
  expect_identical(recovery$action, "RECOVER_VERIFIED_OUTPUTS")
  expect_identical(failure$action, "UPDATE_TERMINAL_FAILURE")
  race_update(job, "STARTED", 1L)
  expect_false(apply_tracked_job_repairs(db, failure)$applied)
  expect_false(apply_tracked_job_repairs(db, recovery)$applied)
  expect_identical(get_tracked_job_status("701", sqlite_db = db)$status, "STARTED")
  writeLines(c("timestamp", paste(job$contract_id, "exec1", output, sep = "\t")), marker)
  expect_true(reconcile_tracked_jobs(db, dry_run = FALSE)$applied)
  race_update(job, "EXIT", 1L, code = 7L)
  expect_identical(get_tracked_job_status("701", sqlite_db = db)$failure_category, "RECOVERED")
  race_update(job, "STARTED", 2L)
  race_update(job, "EXIT", 2L, code = 7L)
  row <- get_tracked_job_status("701", sqlite_db = db)
  expect_identical(row$status, "FAILED")
  expect_true(all(is.na(row[c("scheduler_terminal_state", "failure_category", "output_manifest")])))
})

test_that("stale sentinel success cannot replace a newer failure or its target's identity", {
  db <- file.path(withr::local_tempdir(), "tracking.sqlite")
  parent <- race_allocation(db, "702", "controller")
  sentinel <- race_allocation(db, "703", "sentinel")
  array <- race_allocation(db, "704", "array")
  race_update(parent, "STARTED")
  race_update(sentinel, "STARTED")
  race_update(sentinel, "COMPLETED", target = parent$id, pending = TRUE, manifest = "{}")
  race_update(sentinel, "STARTED", 1L)
  race_update(sentinel, "FAILED", 1L, parent$id)
  race_update(sentinel, "FAILED", 1L, array$id)
  race_update(parent, "EXIT", code = 0L)
  race_update(array, "STARTED", task = "2", pending = TRUE,
              rt = list(path = "runtime.json", host = "node", checksum = "abc", contract_status = "VERIFIED"))
  expect_equal(reconcile_worker_status(db), 2L)
  row <- get_tracked_job_status(parent$id, sqlite_db = db)
  expect_identical(row$status, "FAILED")
  expect_true(is.na(row$output_manifest))
  expect_equal(row$exit_code, 0L)
  expect_identical(row$last_execution, "exec0")
  row <- get_tracked_job_status(array$id, sqlite_db = db)
  expect_identical(row$status, "FAILED")
  expect_identical(row$runtime_host, "node")
  expect_false(is.na(row$time_started))
  race_update(sentinel, "COMPLETED", 1L, parent$id)
  expect_identical(get_tracked_job_status(parent$id, sqlite_db = db)$failure_category, "STATUS_CONFLICT")
})

test_that("fallback retention survives failed archival and concurrent directory cleanup", {
  db <- file.path(withr::local_tempdir(), "tracking.sqlite")
  job <- race_allocation(db, "705")
  directory <- worker_fallback_dir(db)
  dir.create(directory)
  expect_identical(reconcile_worker_status(db), 0L)
  expect_true(dir.exists(directory))
  path <- race_update(job, "BOOTSTRAP", code = 1L, pending = TRUE)
  moved <- paste0(job$directory, "-moved")
  expect_true(file.rename(job$directory, moved))
  expect_error(reconcile_worker_status(db), "Cannot retain bootstrap")
  expect_true(file.exists(path))
  expect_true(is.na(read_job_submission_attempts(db)$bootstrap_failure_path))
  expect_true(file.rename(moved, job$directory))
  expect_identical(reconcile_worker_status(db), 1L)
  expect_false(file.exists(path))
  expect_true(file.exists(read_job_submission_attempts(db)$bootstrap_failure_path))
})

test_that("scope and symlink aliases select the same pending updates without cloning history", {
  skip_on_os("windows")
  db <- file.path(withr::local_tempdir(), "tracking.sqlite")
  job <- race_allocation(db, "706")
  other <- race_allocation(db, "707", key = "other")
  alias <- paste0(db, ".alias")
  expect_true(file.symlink(db, alias))
  job$db <- alias
  path <- race_update(job, "EXIT", code = 0L, pending = TRUE)
  bad <- race_update(other, "EXIT", code = 1L, pending = TRUE)
  writeLines("{", bad)
  expect_warning(row <- get_tracked_job_status(job$id, sqlite_db = db), "Pending worker updates")
  expect_identical(row$status, "QUEUED")
  expect_identical(reconcile_worker_status(db, unit_key = "unit"), 1L)
  expect_false(file.exists(path))
  expect_true(file.exists(bad))
  expect_error(reconcile_worker_status(db, unit_key = "other"), "Malformed worker fallback")
})

test_that("worker API honors strict validation and dependency exclusions on replay", {
  db <- file.path(withr::local_tempdir(), "tracking.sqlite")
  job <- race_allocation(db, "708")
  child <- race_allocation(db, "709", key = "child")
  add_tracked_job_parent(db, child$id, job$id, 1L)
  withr::local_envvar(c(sqlite_db = db, BG_ATTEMPT_ID = job$contract_id, BG_WORKER_JOB_ID = job$id,
    BG_TASK_ID = "allocation", BG_EXECUTION = "exec0", BG_RESTART = "0",
    BG_EVENT_STAGE = job$stage, BG_EVENT_UNIT = job$unit_key, BG_SQLITE_RETRY_SECONDS = "0",
    BG_FALLBACK_DIR = worker_fallback_dir(db)))
  expect_error(update_tracked_job_status(db, "invalid", "FAILED", strict = TRUE), "Malformed worker")
  holder <- job_submission_connect(db)
  on.exit(DBI::dbDisconnect(holder))
  DBI::dbExecute(holder, "BEGIN IMMEDIATE")
  tryCatch(suppressMessages(expect_error(update_tracked_job_status(db, job$id, "FAILED",
    cascade = TRUE, exclude = child$id, strict = TRUE), "locked")), finally = DBI::dbRollback(holder))
  expect_identical(reconcile_worker_status(db), 1L)
  expect_identical(get_tracked_job_status(child$id, sqlite_db = db)$status, "QUEUED")
  expect_identical(get_tracked_job_status(job$id, sqlite_db = db)$status, "FAILED")
})

test_that("an old canonical BIDS directory cannot substitute for exact publication", {
  root <- withr::local_tempdir()
  db <- file.path(root, "tracking.sqlite")
  scfg <- list(metadata = list(sqlite_db = db, log_directory = root, bids_directory = root))
  job <- race_allocation(db, "710", stage = "bids_conversion", staged = 1L)
  dir.create(file.path(root, "sub-01"))
  marker <- file.path(root, "sub-01", ".bids_conversion_sub-01_complete")
  race_update(job, "STARTED")
  race_update(job, "EXIT", code = 0L)
  unlink(job$manifest_path)
  expect_false(is_step_complete(scfg, "01", step_name = "bids_conversion")$complete)
  write_json_atomic(list(generation = "run", attempt = job$contract_id, execution = "old"), marker)
  expect_false(is_step_complete(scfg, "01", step_name = "bids_conversion")$complete)
  write_json_atomic(list(generation = "run", attempt = job$contract_id, execution = "exec0"), marker)
  expect_true(is_step_complete(scfg, "01", step_name = "bids_conversion")$complete)
  race_update(job, "FAILED")
  conflict_res <- is_step_complete(scfg, "01", step_name = "bids_conversion")
  expect_false(conflict_res$complete)
  expect_identical(conflict_res$verification_source, "status_conflict")
  race_update(job, "STARTED", 1L)
  race_update(job, "FAILED", 1L)
  failed_res <- is_step_complete(scfg, "01", step_name = "bids_conversion")
  expect_false(failed_res$complete)
  expect_identical(failed_res$verification_source, "db_status_failed")
})

test_that("generation preflight distinguishes disjoint cohorts and the current run", {
  records <- data.frame(stage = c("bids_publication", "bids_validation", "bids_release"),
                        cohort_subjects = c("01,03", "02", NA_character_), sequence_id = "other")
  records <- normalize_submission_preflight_records(records)
  request <- list(steps = c("bids_conversion", "fmriprep"), subjects = data.frame(sub_id = "01", ses_id = NA_character_))
  expect_identical(submission_preflight_scope(records, request), c(TRUE, FALSE, TRUE))
  expect_false(any(submission_preflight_scope(records, request, "other")))
})

test_that("workers allocate private scratch before R starts and remove only their own directory", {
  skip_on_os("windows")
  skip_if(!nzchar(Sys.which("md5sum")) || !nzchar(Sys.which("bash")))
  root <- normalizePath(withr::local_tempdir(), winslash = "/")
  cfg <- list(metadata = list(scratch_directory = root))
  tr <- enrich_job_tracking_args(cfg, list(sequence_id = "run", attempt = 1L), "example")
  expect_identical(tr$worker_tmp_root, file.path(root, "worker_tmp"))
  cfg$metadata$scratch_directory <- file.path(root, "with spaces")
  expect_null(enrich_job_tracking_args(cfg, list(), "example")$worker_tmp_root)

  db <- file.path(root, "tracking.sqlite")
  create_tracking_db(db)
  dir.create(tr$worker_tmp_root)
  sentinel <- file.path(tr$worker_tmp_root, "keep")
  file.create(sentinel)
  contract <- allocate_job_contract(db, tr)
  payload <- file.path(root, "payload.R")
  capture <- file.path(root, "worker-paths")
  writeLines(paste0('writeLines(c(Sys.getenv("TMPDIR"), tempdir()), "', capture, '")'), payload)
  execution <- prepare_job_execution(contract, payload, "sbatch", c(sqlite_db = db))
  manifest <- write_job_manifest(contract, execution$script, "sbatch", "/fake/sbatch", "",
                                 execution$environment, FALSE, NULL, "afterok", "fixture", tr)
  tr$job_manifest_path <- manifest$path
  tr$job_manifest_checksum <- manifest$checksum
  register_job_submission(db, contract, tr)
  set_job_submission_state(db, contract$contract_id, "SUBMITTING")
  log <- file.path(root, "worker.log")
  for (task in 1:2) {
    status <- system2("bash", shQuote(execution$script), stdout = log, stderr = log,
                      env = c("SLURM_JOB_ID=798", "SLURM_ARRAY_JOB_ID=798",
                              paste0("SLURM_ARRAY_TASK_ID=", task)))
    expect_identical(status, 0L, info = paste(readLines(log), collapse = "\n"))
    paths <- readLines(capture)
    expect_true(startsWith(paths[1], file.path(tr$worker_tmp_root, paste0("bg-worker-", task, "."))))
    expect_identical(dirname(paths[2]), paths[1])
    expect_false(dir.exists(paths[1]))
    expect_true(file.exists(sentinel))
  }
})

test_that("a terminated sealed worker preserves its signal exit under a persistent writer lock", {
  skip_on_os("windows")
  skip_if(Sys.getenv("BG_TEST_WORKER_SIGNAL") != "1", "Set BG_TEST_WORKER_SIGNAL=1 for a local TERM test")
  skip_if(!nzchar(Sys.which("md5sum")) || !nzchar(Sys.which("bash")))
  root <- withr::local_tempdir()
  db <- file.path(root, "tracking.sqlite")
  create_tracking_db(db)
  tr <- list(stage = "example", sequence_id = "run", unit_key = "signal", job_role = "subject",
             attempt = 1L, worker_tmp_root = file.path(root, "worker_tmp"))
  contract <- allocate_job_contract(db, tr)
  payload <- file.path(root, "payload.sh")
  writeLines(c("#!/bin/bash", "trap 'exit 143' TERM", "touch ready", "for i in {1..600}; do sleep 0.1; done"), payload)
  execution <- prepare_job_execution(contract, payload, "sbatch", c(sqlite_db = db))
  manifest <- write_job_manifest(contract, execution$script, "sbatch", "/fake/sbatch", "",
                                 execution$environment, FALSE, NULL, "afterok", "fixture", tr)
  tr$job_manifest_path <- manifest$path
  tr$job_manifest_checksum <- manifest$checksum
  register_job_submission(db, contract, tr)
  set_job_submission_state(db, contract$contract_id, "SUBMITTING")
  launcher <- file.path(root, "launch.sh")
  writeLines(c("#!/bin/bash", paste("cd", shQuote(root)), "unset SLURM_ARRAY_JOB_ID SLURM_ARRAY_TASK_ID",
    paste("SLURM_JOB_ID=799 bash", shQuote(execution$script), "&"), "worker=$!",
    "for i in {1..600}; do [[ -f locked ]] && break; sleep 0.1; done",
    "kill -TERM \"$worker\"", "wait \"$worker\"", "echo $? > code"), launcher)
  log <- file.path(root, "worker.log")
  system2("bash", shQuote(launcher), stdout = log, stderr = log, wait = FALSE)
  # Poll for a bounded time and include worker output in any failure.
  wait_for <- function(name) {
    path <- file.path(root, name)
    for (i in seq_len(600L)) {
      if (file.exists(path) && (name != "code" || file.size(path) > 0)) return(path)
      Sys.sleep(0.1)
    }
    stop("Timeout waiting for ", name, "\n", paste(readLines(log), collapse = "\n"))
  }
  wait_for("ready")
  holder <- job_submission_connect(db)
  on.exit(DBI::dbDisconnect(holder))
  DBI::dbExecute(holder, "BEGIN IMMEDIATE")
  code <- tryCatch({
    file.create(file.path(root, "locked"))
    readLines(wait_for("code"))
  }, finally = DBI::dbRollback(holder))
  expect_identical(code, "143")
  expect_length(list.dirs(tr$worker_tmp_root, recursive = FALSE), 1L)
  expect_identical(reconcile_worker_status(db), 1L)
  row <- get_tracked_job_status("799", sqlite_db = db)
  expect_identical(row$status, "FAILED")
  expect_equal(row$exit_code, 143L)
})

test_that("pre-migration databases recover verified outputs and refresh the pending covering index", {
  root <- withr::local_tempdir()
  db <- file.path(root, "tracking.sqlite")
  marker <- file.path(root, "complete")
  output <- file.path(root, "output")
  dir.create(output)
  job <- race_allocation(db, "720", stage = "fmriprep", env = c(complete_file = marker))
  writeLines("{}", file.path(job$directory, "runtime-exec0.json"))
  writeLines(c("timestamp", paste(job$contract_id, "exec0", output, sep = "\t")), marker)
  writeLines("image", file.path(output, "sub-01_desc-preproc_T1w.nii"))

  # Simulate a pre-PR tracking database lacking execution columns and carrying an older pending index.
  con <- job_submission_connect(db)
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  DBI::dbExecute(con, "DROP INDEX IF EXISTS job_tracking_pending_v1")
  DBI::dbExecute(con, "ALTER TABLE job_tracking DROP COLUMN last_restart")
  DBI::dbExecute(con, "ALTER TABLE job_tracking DROP COLUMN last_execution")
  DBI::dbExecute(con, paste(
    "CREATE INDEX job_tracking_pending_v1 ON job_tracking",
    "(status, scheduler_terminal_state, unit_key, job_role, scheduler, job_id, contract_id, job_name, stage, stream, sub_id, ses_id, sequence_id)",
    "WHERE (COALESCE(UPPER(TRIM(status)), '') NOT IN ('COMPLETED','FAILED','CANCELLED','FAILED_BY_EXT') OR",
    "(COALESCE(UPPER(TRIM(status)), '') = 'FAILED_BY_EXT' AND COALESCE(UPPER(TRIM(scheduler_terminal_state)), '') NOT IN ('FAILED','CANCELLED','COMPLETED')))"
  ))

  local_mocked_bindings(scheduler_job_status = function(job_ids, scheduler) {
    data.frame(job_id = job_ids, scheduler_status = "COMPLETED")
  })
  preview <- reconcile_tracked_jobs(db, dry_run = TRUE)
  expect_identical(preview$action, "RECOVER_VERIFIED_OUTPUTS")
  applied <- reconcile_tracked_jobs(db, dry_run = FALSE)
  expect_true(applied$applied)
  row <- get_tracked_job_status("720", sqlite_db = db)
  expect_identical(row$status, "COMPLETED")
  expect_identical(row$failure_category, "RECOVERED")
  expect_identical(row$last_execution, "exec0")

  idx_cols <- DBI::dbGetQuery(con, "PRAGMA index_info(job_tracking_pending_v1)")$name
  expect_true(all(c("last_restart", "last_execution") %in% idx_cols))
})

test_that("sentinel first failure clears stale target manifests and bootstrap signals cascade", {
  db <- file.path(withr::local_tempdir(), "tracking.sqlite")
  parent <- race_allocation(db, "721", "controller")
  sentinel <- race_allocation(db, "722", "sentinel")
  race_update(parent, "COMPLETED", manifest = "{}")
  race_update(sentinel, "STARTED")
  race_update(sentinel, "FAILED", target = parent$id)
  row <- get_tracked_job_status(parent$id, sqlite_db = db)
  expect_identical(row$status, "FAILED")
  expect_true(is.na(row$output_manifest))

  root_job <- race_allocation(db, "723", key = "root")
  child <- race_allocation(db, "724", key = "child")
  add_tracked_job_parent(db, child$id, root_job$id, 1L)
  write_worker_fallback_file(worker_fallback_dir(db), list(
    schema_version = "brain-gnomes-worker-status-v1",
    contract_id = root_job$contract_id, job_id = root_job$id, target_job_id = root_job$id,
    task_id = "allocation", execution = "exec0", restart = 0L, kind = "BOOTSTRAP",
    exit_code = 143L, signal = "TERM", timestamp = "2026-12-13T10:00:00Z",
    cascade = FALSE, output_manifest = NA_character_,
    stage = root_job$stage, unit_key = root_job$unit_key
  ))
  expect_identical(reconcile_worker_status(db), 1L)
  expect_identical(get_tracked_job_status(root_job$id, sqlite_db = db)$status, "FAILED")
  expect_identical(get_tracked_job_status(child$id, sqlite_db = db)$status, "FAILED_BY_EXT")
})

test_that("scheduler submission distinguishes a private conversion from an in-place conversion", {
  skip_on_os("windows")
  root <- withr::local_tempdir()
  db <- file.path(root, "tracking.sqlite")
  scfg <- list(metadata = list(sqlite_db = db, log_directory = root, bids_directory = root))
  dir.create(file.path(root, "sub-01"))
  marker <- file.path(root, "sub-01", ".bids_conversion_sub-01_complete")
  writeLines("2026-12-01 00:00:00", marker)
  scheduler <- file.path(root, "sbatch")
  withr::local_envvar(PATH = paste(root, Sys.getenv("PATH"), sep = .Platform$path.sep))
  for (staged in c(FALSE, TRUE)) {
    id <- if (staged) "726" else "725"
    writeLines(c("#!/bin/sh", paste("echo Submitted batch job", id)), scheduler)
    Sys.chmod(scheduler, "0755")
    env <- c(complete_file = marker, conversion_stage = if (staged) file.path(root, "private"))
    tr <- list(stage = "bids_conversion", job_name = "bids_conversion_sub-01",
      sub_id = "01", job_role = "subject", sequence_id = paste0("run-", id))
    cluster_job_submit("true", scheduler = "slurm", env_variables = env, echo = FALSE,
      tracking_sqlite_db = db, tracking_args = tr)
    row <- get_tracked_job_status(id, sqlite_db = db)
    expect_equal(row$requires_publication, as.integer(staged))
    job <- list(db = db, id = id, contract_id = row$contract_id)
    race_update(job, "EXIT", code = 0L)
    expect_identical(is_step_complete(scfg, "01", step_name = "bids_conversion")$complete, !staged)
  }
  # Earlier development builds recorded zero even for staged jobs.
  job_submission_transaction(db, function(con) {
    DBI::dbExecute(con, "UPDATE job_tracking SET requires_publication=0 WHERE job_id='726'")
  })
  expect_identical(is_step_complete(scfg, "01", step_name = "bids_conversion")$verification_source,
    "awaiting_publication")
  scfg_no_logs <- list(metadata = list(sqlite_db = db, bids_directory = root))
  expect_identical(is_step_complete(scfg_no_logs, "01", step_name = "bids_conversion")$verification_source,
    "awaiting_publication")
  scfg$bids_conversion <- list(cohort_publication = TRUE)
  execution <- list(scope_deferred = FALSE, force = FALSE,
    subjects = data.frame(sub_id = "01", ses_id = NA_character_, dicom_sub_dir = root))
  jobs <- data.frame(stage = "bids_conversion", scope = "session", stream = NA_character_,
    depends_on = "", ncores = 1L, memgb = 1, nhours = 1)
  expect_identical(build_project_preview(scfg, execution, jobs)$work$action, "would_submit")
})

test_that("replaying a superseded failure cannot block children of the successful restart", {
  db <- file.path(withr::local_tempdir(), "tracking.sqlite")
  parent <- race_allocation(db, "727", key = "parent")
  child <- race_allocation(db, "728", key = "child")
  add_tracked_job_parent(db, child$id, parent$id, 1L)
  race_update(parent, "FAILED", pending = TRUE, cascade = TRUE)
  race_update(parent, "STARTED", restart = 1L, pending = TRUE)
  race_update(parent, "EXIT", restart = 1L, code = 0L, pending = TRUE)
  expect_identical(reconcile_worker_status(db), 3L)
  expect_identical(get_tracked_job_status(parent$id, sqlite_db = db)$status, "COMPLETED")
  expect_identical(get_tracked_job_status(child$id, sqlite_db = db)$status, "QUEUED")
})

test_that("a single orphaned directory is insufficient to establish a successful conversion", {
  root <- withr::local_tempdir()
  db <- file.path(root, "tracking.sqlite")
  job <- race_allocation(db, "729", stage = "bids_conversion", staged = 1L)
  update_tracked_job_status(db, job$id, "COMPLETED")
  plan <- list(scfg = list(metadata = list(sqlite_db = db)), root = root, run = root, stage = root,
    generation = "run", gated = FALSE, units = list(list(sub_id = "01", route = "conversion",
      attempt = job$contract_id)))
  dir.create(file.path(root, job$contract_id, "old"), recursive = TRUE)
  local_mocked_bindings(system2 = function(...) 1L, .package = "base")
  expect_error(run_generation_controller(plan, "bids_publication"), "BIDS publication failed")
  input <- jsonlite::read_json(file.path(root, "publish-input.json"))
  expect_null(input$units[[1L]]$stage)
  expect_false(isTRUE(input$units[[1L]]$successful))
})

test_that("scheduler recovery cannot borrow another participant's outputs", {
  root <- withr::local_tempdir()
  db <- file.path(root, "tracking.sqlite")
  marker <- file.path(root, "complete")
  job <- race_allocation(db, "730", stage = "fmriprep",
    env = c(complete_file = marker, loc_mrproc_root = root, sub_id = "01"))
  race_update(job, "STARTED")
  con <- tracking_db_connect(db)
  on.exit(DBI::dbDisconnect(con))
  for (subject in c("01", "02")) {
    output <- file.path(root, paste0("sub-", subject))
    dir.create(output)
    writeLines("image", file.path(output, paste0("sub-", subject, "_desc-preproc_T1w.nii")))
    writeLines(c("timestamp", paste(job$contract_id, "exec0", output, sep = "\t")), marker)
    expect_identical(is.null(verified_worker_outputs(con, job$contract_id)), subject == "02")
  }
})
