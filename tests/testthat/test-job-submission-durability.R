# Create an isolated tracking database; cleanup belongs to the calling test.
make_submission_fixture <- function() {
  root <- tempfile("submission-durability-")
  dir.create(root)
  root <- normalizePath(root, winslash = "/", mustWork = TRUE)
  withr::defer(unlink(root, recursive = TRUE, force = TRUE), envir = parent.frame())
  db <- file.path(root, "tracking.sqlite")
  create_tracking_db(db)
  tracking <- list(job_name = "postprocess_default_sub-01", sequence_id = "run-one",
                   stage = "postprocess", stream = "default", sub_id = "01",
                   job_role = "subject", unit_key = "subject::01::::postprocess::default",
                   attempt = 1L)
  list(root = root, db = db, tracking = tracking)
}

# Seal metadata without a runtime copy for focused transaction tests.
register_submission_fixture <- function(fixture, tracking = fixture$tracking) {
  contract <- allocate_job_contract(fixture$db, tracking)
  manifest <- write_job_manifest(contract, "true", "sbatch", "/fake/sbatch", "",
                                 character(), FALSE, NULL, "afterok", "sbatch", tracking)
  tracking$contract_id <- manifest$contract_id
  tracking$job_manifest_path <- manifest$path
  tracking$job_manifest_checksum <- manifest$checksum
  register_job_submission(fixture$db, contract, tracking)
  list(contract = contract, tracking = tracking)
}

test_that("attempt registration precedes IDs and binding preserves worker state", {
  fixture <- make_submission_fixture()
  attempt <- register_submission_fixture(fixture)
  records <- read_job_submission_attempts(fixture$db)
  expect_identical(records$submission_state, "PREPARED")
  expect_true(is.na(records$scheduler_job_id))
  expect_identical(nrow(get_tracked_job_status(sequence_id = "run-one", sqlite_db = fixture$db)), 0L)
  set_job_submission_state(fixture$db, attempt$contract$contract_id, "SUBMITTING")
  expect_identical(bind_job_submission(fixture$db, attempt$contract$contract_id, "810"), "810")
  update_tracked_job_status(fixture$db, "810", "COMPLETED", strict = TRUE)
  completed <- get_tracked_job_status("810", sqlite_db = fixture$db)
  bind_job_submission(fixture$db, attempt$contract$contract_id, "810")
  insert_tracked_job(fixture$db, "810", attempt$tracking)
  set_job_submission_state(fixture$db, attempt$contract$contract_id, "UNKNOWN")
  expect_identical(get_tracked_job_status("810", sqlite_db = fixture$db)$status, "COMPLETED")
  expect_identical(get_tracked_job_status("810", sqlite_db = fixture$db)$time_ended, completed$time_ended)
  expect_identical(read_job_submission_attempts(fixture$db)$submission_state, "ACCEPTED")
  expect_error(bind_job_submission(fixture$db, attempt$contract$contract_id, "811"), "conflicts")
  expect_identical(next_job_contract_attempt(fixture$db, fixture$tracking$unit_key, "run-two"), 2L)
})

test_that("uncertain attempts prevent duplicates but not distinct child roles", {
  fixture <- make_submission_fixture()
  attempt <- register_submission_fixture(fixture)
  set_job_submission_state(fixture$db, attempt$contract$contract_id, "UNKNOWN")
  later <- fixture$tracking
  later$sequence_id <- "run-two"
  expect_error(register_submission_fixture(fixture, later), "unconfirmed")
  expect_identical(nrow(read_job_submission_attempts(fixture$db)), 1L)
  expect_identical(next_job_contract_attempt(fixture$db, later$unit_key, "run-two"), 2L)
  later$job_role <- "array"
  child <- register_submission_fixture(fixture, later)
  expect_identical(nrow(read_job_submission_attempts(fixture$db)), 2L)
  expect_identical(bind_job_submission(fixture$db, child$contract$contract_id, "812[3].server"), "812[].server")
  bind_job_submission(fixture$db, child$contract$contract_id, "812[4].server")
  expect_identical(get_tracked_job_status("812[].server", sqlite_db = fixture$db)$job_role, "array")
  # A worker's independent binding resolves a lost submitter acknowledgement.
  bind_job_submission(fixture$db, attempt$contract$contract_id, "813")
  expect_no_error(register_submission_fixture(fixture, fixture$tracking))
})

test_that("prepared submitters cannot both enter the scheduler for active work", {
  fixture <- make_submission_fixture()
  first <- register_submission_fixture(fixture)
  second <- register_submission_fixture(fixture)
  set_job_submission_state(fixture$db, first$contract$contract_id, "SUBMITTING")
  expect_error(set_job_submission_state(fixture$db, second$contract$contract_id, "SUBMITTING"), "duplicate")
  bind_job_submission(fixture$db, first$contract$contract_id, "814")
  expect_error(set_job_submission_state(fixture$db, second$contract$contract_id, "SUBMITTING"), "active")
  con <- job_submission_connect(fixture$db)
  expect_identical(DBI::dbGetQuery(con, "PRAGMA synchronous")$synchronous, 2L)
  DBI::dbDisconnect(con)
  update_tracked_job_status(fixture$db, "814", "FAILED", strict = TRUE)
  expect_no_error(set_job_submission_state(fixture$db, second$contract$contract_id, "SUBMITTING"))
})

test_that("unbound submissions are visible in SQLite-first inspection", {
  fixture <- make_submission_fixture()
  attempt <- register_submission_fixture(fixture)
  set_job_submission_state(fixture$db, attempt$contract$contract_id, "UNKNOWN")
  cfg <- structure(list(metadata = list(project_name = "durability",
                    project_directory = fixture$root, sqlite_db = fixture$db)), class = "bg_project_cfg")
  inspected <- inspect_project(cfg, run_id = "latest", subject_id = "01")
  expect_identical(inspected$run_id, "run-one")
  expect_identical(inspected$overview$overall_status, "UNCONFIRMED_SUBMISSIONS")
  expect_identical(inspected$overview$n_unconfirmed_submissions, 1L)
  expect_identical(inspected$submissions$contract_id, attempt$contract$contract_id)
  expect_identical(nrow(inspected$jobs), 0L)
  expect_false("tracking_metadata" %in% names(inspected$submissions))
  expect_no_error(inspect_project(cfg, run_id = "run-one"))
  printed <- capture.output(print(inspected), type = "message")
  expect_true(any(grepl("Unconfirmed submissions", printed, fixed = TRUE)))
  expect_identical(read_job_submission_attempts(fixture$db)$submission_state, "UNKNOWN")
  con <- job_submission_connect(fixture$db)
  DBI::dbExecute(con, "UPDATE job_submission_attempts SET prepared_at = '2026-10-07T18:00:00Z'")
  DBI::dbDisconnect(con)
  insert_tracked_job(fixture$db, "815", list(job_name = "mriqc_sub-02", sequence_id = "run-old", status = "COMPLETED"))
  con <- job_submission_connect(fixture$db)
  DBI::dbExecute(con, "UPDATE job_tracking SET time_submitted = '2026-10-07 12:00:00'")
  DBI::dbDisconnect(con)
  expect_identical(inspect_project(cfg, run_id = "latest")$run_id, "run-one")
})

test_that("an unavailable executable is rejected before launch, not an uncertain submission", {
  skip_on_os("windows")
  fixture <- make_submission_fixture()
  local_mocked_bindings(Sys.which = function(command) setNames("", command),
                        system2 = function(...) stop("Scheduler must not be invoked"), .package = "base")
  expect_error(cluster_job_submit("true", scheduler = "slurm", echo = FALSE, fail_on_error = TRUE,
                                  tracking_sqlite_db = fixture$db), "executable is unavailable")
  records <- read_job_submission_attempts(fixture$db)
  expect_identical(records$submission_state, "REJECTED")
  expect_true(is.na(records$submitted_at))
  expect_true(startsWith(records$unit_key, "command::"))
  expect_error(cluster_job_submit("true", scheduler = "slurm", echo = FALSE, fail_on_error = TRUE,
                                  tracking_sqlite_db = fixture$db), "executable is unavailable")
  expect_identical(nrow(read_job_submission_attempts(fixture$db)), 2L)
  expect_error(cluster_job_submit("true", scheduler = "slurm", echo = FALSE, fail_on_error = TRUE,
                                  tracking_sqlite_db = fixture$db,
                                  tracking_args = list(stage = "fmriprep", sub_id = "01")), "executable is unavailable")
  records <- read_job_submission_attempts(fixture$db)
  expect_true("subject::01::::fmriprep::" %in% records$unit_key)
  cfg <- structure(list(metadata = list(project_name = "durability",
                    project_directory = fixture$root, sqlite_db = fixture$db)), class = "bg_project_cfg")
  expect_identical(inspect_project(cfg)$overview$overall_status, "SUBMISSION_FAILED")
})

test_that("registration failure prevents scheduler invocation", {
  skip_on_os("windows")
  fixture <- make_submission_fixture()
  local_mocked_bindings(register_job_submission = function(...) stop("Cannot persist prepared attempt"),
                        .package = "BrainGnomes")
  local_mocked_bindings(system2 = function(...) stop("Scheduler must not be invoked"),
                        .package = "base")
  expect_error(cluster_job_submit("true", scheduler = "slurm", echo = FALSE, fail_on_error = TRUE,
                                  tracking_sqlite_db = fixture$db, tracking_args = fixture$tracking),
               "Cannot persist prepared attempt")
  expect_identical(nrow(read_job_submission_attempts(fixture$db)), 0L)
})

test_that("tracked scheduler rejections stop fan-out and retain their diagnostics", {
  skip_on_os("windows")
  fixture <- make_submission_fixture()
  fake <- file.path(fixture$root, "sbatch")
  writeLines(c("#!/bin/sh",
    "echo 'sbatch: error: Batch job submission failed: Invalid account' >&2",
    "exit 1"), fake)
  Sys.chmod(fake, "0755")
  withr::local_envvar(PATH = paste(fixture$root, Sys.getenv("PATH"), sep = .Platform$path.sep))
  expect_error(cluster_job_submit("true", scheduler = "slurm", echo = FALSE,
    tracking_sqlite_db = fixture$db, tracking_args = fixture$tracking), "Invalid account")
  records <- read_job_submission_attempts(fixture$db)
  expect_identical(records$submission_state, "REJECTED")
  expect_match(records$submission_detail, "Invalid account")
  expect_true(file.exists(file.path(dirname(records$manifest_path), "submission.stderr")))
})

test_that("tracked local workers use the prepared UUID and their own process ID", {
  skip_on_os("windows")
  skip_if(Sys.which("bash") == "" || Sys.which("md5sum") == "")
  fixture <- make_submission_fixture()
  script <- file.path(fixture$root, "worker.R")
  writeLines('BrainGnomes::update_tracked_job_status(Sys.getenv("sqlite_db"), Sys.getenv("BG_WORKER_JOB_ID"), "COMPLETED", strict = TRUE)', script)
  withr::local_envvar(c(SLURM_JOB_ID = "999999", SLURM_ARRAY_JOB_ID = "999998", SLURM_ARRAY_TASK_ID = "3",
                       PBS_JOBID = "999997.server", PBS_ARRAYID = "4", PBS_ARRAY_INDEX = "4"))
  job <- cluster_job_submit(script, scheduler = "local", echo = FALSE, fail_on_error = TRUE,
                            tracking_sqlite_db = fixture$db, tracking_args = fixture$tracking)
  deadline <- Sys.time() + 30
  repeat {
    row <- get_tracked_job_status(as.character(job), sqlite_db = fixture$db)
    if (row$status == "COMPLETED" || Sys.time() > deadline) break
    Sys.sleep(0.1)
  }
  expect_identical(row$status, "COMPLETED")
  expect_identical(read_job_submission_attempts(fixture$db)$scheduler_job_id, as.character(job))
})

test_that("bootstrap failure receipts are published even when R cannot execute", {
  skip_on_os("windows")
  skip_if(Sys.which("bash") == "" || Sys.which("md5sum") == "")
  fixture <- make_submission_fixture()
  contract <- allocate_job_contract(fixture$db, fixture$tracking)
  execution <- prepare_job_execution(contract, "true", "sbatch", character())
  Sys.chmod(execution$script, "0644")
  code <- readLines(execution$script)
  code <- gsub(file.path(R.home("bin"), "Rscript"), file.path(fixture$root, "missing-Rscript"), code, fixed = TRUE)
  writeLines(code, execution$script)
  withr::local_envvar(c(SLURM_JOB_ID = "840", SLURM_ARRAY_JOB_ID = NA, SLURM_ARRAY_TASK_ID = NA,
                       PBS_JOBID = NA, PBS_ARRAYID = NA, PBS_ARRAY_INDEX = NA))
  # R treats exit 127 specially when capturing stdout: some versions throw
  # cmdError even though Bash ran and published the receipt successfully.
  result <- suppressWarnings(tryCatch(
    system2("bash", shQuote(execution$script), stdout = TRUE, stderr = TRUE),
    error = function(error) error
  ))
  if (inherits(result, "error")) {
    expect_match(conditionMessage(result), "error in running command")
  } else {
    expect_identical(attr(result, "status"), 127L)
  }
  files <- list.files(execution$fallback_dir, pattern = "[.]json$", full.names = TRUE)
  expect_length(files, 1L)
  event <- jsonlite::read_json(files[[1L]])
  expect_identical(event$kind, "BOOTSTRAP")
  expect_identical(event$contract_id, contract$contract_id)
  expect_identical(event$job_id, "840")
  expect_identical(event$task_id, "allocation")
  expect_equal(event$exit_code, 127L)
})

test_that("scheduler acknowledgement parsing requires one unambiguous ID", {
  expect_identical(parse_job_submission_id(c("notice", "Submitted batch job 123"), "sbatch"), "123")
  expect_identical(parse_job_submission_id("123;cluster", "sbatch"), "123")
  expect_identical(parse_job_submission_id("123[].server", "qsub"), "123[].server")
  expect_null(parse_job_submission_id(c("Submitted batch job 123", "124"), "sbatch"))
  expect_null(parse_job_submission_id("warning 123", "qsub"))
})

test_that("a fast worker can complete before scheduler submission returns", {
  skip_on_os("windows")
  skip_if(Sys.which("bash") == "" || Sys.which("md5sum") == "")
  fixture <- make_submission_fixture()
  script <- file.path(fixture$root, "worker.R")
  marker <- file.path(fixture$root, "namespace.txt")
  writeLines(c(
    'BrainGnomes::update_tracked_job_status(Sys.getenv("sqlite_db"), Sys.getenv("SLURM_JOB_ID"), "STARTED", strict = TRUE)',
    paste0('writeLines(getNamespaceInfo(asNamespace("BrainGnomes"), "path"), ', dQuote(marker, FALSE), ')'),
    'BrainGnomes::update_tracked_job_status(Sys.getenv("sqlite_db"), Sys.getenv("SLURM_JOB_ID"), "COMPLETED", strict = TRUE)'
  ), script)
  fake <- file.path(fixture$root, "sbatch")
  writeLines(c("#!/bin/bash", 'for arg; do worker="$arg"; done',
               paste(shQuote(file.path(R.home("bin"), "Rscript")), "--vanilla -e", shQuote(paste0(
                 'con <- DBI::dbConnect(RSQLite::SQLite(), ', dQuote(fixture$db, FALSE), '); ',
                 'attempt <- DBI::dbGetQuery(con, "SELECT * FROM job_submission_attempts"); ',
                 'DBI::dbDisconnect(con); stopifnot(nrow(attempt) == 1L, ',
                 'attempt$submission_state == "SUBMITTING", is.na(attempt$scheduler_job_id))'
               )), "|| exit $?"),
               paste("printf '%s\\n' 'stop(\"mutable original\")' >", shQuote(script)),
               paste('SLURM_JOB_ID=820 bash "$worker" >', shQuote(file.path(fixture$root, "worker.log")), '2>&1 || exit $?'),
               "echo 'Submitted batch job 820'"), fake)
  Sys.chmod(fake, "0755")
  withr::local_envvar(PATH = paste(fixture$root, Sys.getenv("PATH"), sep = .Platform$path.sep))
  withr::local_envvar(c(SLURM_ARRAY_JOB_ID = NA, SLURM_ARRAY_TASK_ID = NA, PBS_JOBID = NA, PBS_ARRAYID = NA, PBS_ARRAY_INDEX = NA))
  job <- cluster_job_submit(script, scheduler = "slurm", echo = FALSE, fail_on_error = TRUE,
                            tracking_sqlite_db = fixture$db, tracking_args = fixture$tracking)
  expect_identical(as.character(job), "820")
  row <- get_tracked_job_status("820", sqlite_db = fixture$db)
  expect_identical(row$status, "COMPLETED")
  expect_false(is.na(row$time_started))
  expect_false(is.na(row$time_ended))
  attempt <- read_job_submission_attempts(fixture$db)
  expect_identical(attempt$submission_state, "ACCEPTED")
  expect_true(file.exists(file.path(dirname(attempt$manifest_path), "submission-ack.json")))
  expect_true(startsWith(readLines(marker), attempt$runtime_directory))
  expect_false(grepl("mutable original", paste(readLines(file.path(fixture$root, "worker.log")), collapse = "\n")))
})

test_that("TORQUE array workers bind the root before acknowledgement with ancestry intact", {
  skip_on_os("windows")
  skip_if(Sys.which("bash") == "" || Sys.which("md5sum") == "")
  fixture <- make_submission_fixture()
  insert_tracked_job(fixture$db, "823.server", fixture$tracking)
  script <- file.path(fixture$root, "worker.R")
  writeLines('BrainGnomes::update_tracked_job_status(Sys.getenv("sqlite_db"), Sys.getenv("PBS_JOBID"), "STARTED", strict = TRUE)', script)
  fake <- file.path(fixture$root, "qsub")
  writeLines(c("#!/bin/bash", 'for arg; do worker="$arg"; done',
               paste('PBS_JOBID="824[2].server" PBS_ARRAYID=2 bash "$worker" >',
                     shQuote(file.path(fixture$root, "worker.log")), '2>&1 || exit $?'),
               "echo '824[].server'"), fake)
  Sys.chmod(fake, "0755")
  withr::local_envvar(PATH = paste(fixture$root, Sys.getenv("PATH"), sep = .Platform$path.sep))
  withr::local_envvar(c(SLURM_JOB_ID = NA, SLURM_ARRAY_JOB_ID = NA, SLURM_ARRAY_TASK_ID = NA,
                       PBS_JOBID = NA, PBS_ARRAYID = NA, PBS_ARRAY_INDEX = NA))
  tracking <- fixture$tracking
  tracking$job_role <- "array"
  tracking$parent_job_id <- "823.server"
  tracking$child_level <- 2L
  job <- cluster_job_submit(script, scheduler = "torque", sched_args = "-t 0-3%2", echo = FALSE,
                            fail_on_error = TRUE, tracking_sqlite_db = fixture$db, tracking_args = tracking)
  expect_identical(as.character(job), "824[].server")
  row <- get_tracked_job_status("824[].server", sqlite_db = fixture$db)
  expect_identical(row$status, "STARTED")
  expect_identical(row$parent_id, get_tracked_job_status("823.server", sqlite_db = fixture$db)$id)
  expect_identical(row$child_level, 2L)
  expect_identical(row$job_role, "array")
  expect_identical(read_job_submission_attempts(fixture$db)$submission_state, "ACCEPTED")
})

test_that("sealed shell payloads and helpers survive original file replacement", {
  skip_on_os("windows")
  skip_if(Sys.which("bash") == "" || Sys.which("md5sum") == "")
  fixture <- make_submission_fixture()
  helpers <- file.path(fixture$root, "mutable-helpers")
  dir.create(helpers)
  helper <- file.path(helpers, "shell_functions")
  writeLines('sealed_helper() { printf "sealed\\n"; }', helper)
  Sys.chmod(helper, "0600")
  script <- file.path(fixture$root, "worker.sh")
  marker <- file.path(fixture$root, "result.txt")
  writeLines(c("#!/bin/bash", "#SBATCH --time=00:01:00", 'source "$pkg_dir/shell_functions"',
               paste("sealed_helper >", shQuote(marker)), "#SBATCH --this-was-not-a-directive"), script)
  contract <- allocate_job_contract(fixture$db, fixture$tracking)
  withr::local_envvar(pkg_dir = helpers)
  execution <- prepare_job_execution(contract, script, "sbatch", c(pkg_dir = NA_character_))
  write_job_manifest(contract, execution$script, "sbatch", "/fake/sbatch", "",
    execution$environment, FALSE, NULL, "afterok", "sbatch", fixture$tracking)
  sealed_mode <- as.integer(file.info(file.path(execution$runtime$helpers, "shell_functions"))$mode)
  expect_identical(bitwAnd(sealed_mode, as.integer(as.octmode("0077"))), 0L)
  expect_false(identical(execution$script, execution$payload))
  wrapper <- readLines(execution$script)
  expect_true("#SBATCH --time=00:01:00" %in% wrapper)
  expect_false(any(grepl("this-was-not-a-directive", wrapper, fixed = TRUE)))
  writeLines("exit 83", helper)
  writeLines("exit 84", script)
  withr::local_envvar(c(SLURM_ARRAY_JOB_ID = NA, SLURM_ARRAY_TASK_ID = NA, PBS_JOBID = NA, PBS_ARRAYID = NA, PBS_ARRAY_INDEX = NA))
  result <- system2("bash", shQuote(execution$script), stdout = TRUE, stderr = TRUE)
  expect_null(attr(result, "status"), info = paste(result, collapse = "\n"))
  expect_identical(readLines(marker), "sealed")
  reused <- prepare_job_runtime_bundle(allocate_job_contract(fixture$db, fixture$tracking),
                                       list(BG_RUNTIME_BUNDLE = execution$runtime$directory))
  expect_identical(reused$directory, execution$runtime$directory)
})

test_that("bootstrap failure persists without loading the BrainGnomes namespace", {
  skip_on_os("windows")
  skip_if(Sys.which("bash") == "" || Sys.which("md5sum") == "")
  fixture <- make_submission_fixture()
  script <- file.path(fixture$root, "payload.sh")
  writeLines(c("#!/bin/bash", "exit 0"), script)
  contract <- allocate_job_contract(fixture$db, fixture$tracking)
  execution <- prepare_job_execution(contract, script, "sbatch", c(sqlite_db = fixture$db))
  tracking <- fixture$tracking
  tracking$runtime <- execution$runtime
  tracking$execution_payload <- execution$payload
  manifest <- write_job_manifest(contract, execution$script, "sbatch", "/fake/sbatch", "",
                                 execution$environment, FALSE, NULL, "afterok", "sbatch", tracking)
  tracking$job_manifest_path <- manifest$path
  tracking$job_manifest_checksum <- manifest$checksum
  register_job_submission(fixture$db, contract, tracking)
  set_job_submission_state(fixture$db, contract$contract_id, "SUBMITTING")
  # Corrupt only this test-owned snapshot: the independent bridge still works.
  helper <- file.path(execution$runtime$helpers, "shell_functions")
  unlink(helper)
  withr::local_envvar(c(SLURM_JOB_ID = "830", SLURM_ARRAY_JOB_ID = NA, SLURM_ARRAY_TASK_ID = NA,
                       PBS_JOBID = NA, PBS_ARRAYID = NA, PBS_ARRAY_INDEX = NA))
  result <- suppressWarnings(system2("bash", shQuote(execution$script), stdout = TRUE, stderr = TRUE))
  expect_identical(attr(result, "status"), 1L)
  expect_warning(expect_equal(nrow(get_tracked_job_status("830", sqlite_db = fixture$db)), 0L),
                 "Pending worker updates")
  reconcile_worker_status(fixture$db)
  row <- get_tracked_job_status("830", sqlite_db = fixture$db)
  expect_identical(row$status, "FAILED")
  expect_identical(row$failure_category, "BOOTSTRAP")
  expect_identical(row$exit_code, 1L)
  expect_length(list.files(execution$fallback_dir), 0L)
  receipt <- read_job_submission_attempts(fixture$db)$bootstrap_failure_path
  expect_true(file.exists(receipt))
  expect_match(readLines(receipt), contract$contract_id, fixed = TRUE)
  # An array task's failure receipt must not prematurely finalize its root.
  array_tracking <- fixture$tracking
  array_tracking$job_role <- "array"
  array <- register_submission_fixture(fixture, array_tracking)
  bind_job_submission(fixture$db, array$contract$contract_id, "831")
  update_tracked_job_status(fixture$db, "831", "STARTED", strict = TRUE)
  write_worker_fallback_file(execution$fallback_dir, list(
    schema_version = "brain-gnomes-worker-status-v1", contract_id = array$contract$contract_id,
    job_id = "831", task_id = "0", execution = "failed", restart = 0L, kind = "BOOTSTRAP",
    exit_code = 1L, timestamp = "2026-12-12T09:00:00Z", output_manifest = NA_character_,
    stage = array_tracking$stage, unit_key = array_tracking$unit_key))
  reconcile_worker_status(fixture$db)
  expect_identical(get_tracked_job_status("831", sqlite_db = fixture$db)$status, "STARTED")
})

test_that("failed acknowledgement is durable and does not permit a duplicate launch", {
  skip_on_os("windows")
  fixture <- make_submission_fixture()
  script <- file.path(fixture$root, "worker.sh")
  writeLines(c("#!/bin/bash", "exit 0"), script)
  fake <- file.path(fixture$root, "sbatch")
  counter <- file.path(fixture$root, "invocations.txt")
  writeLines(c("#!/bin/bash", paste("echo invoked >>", shQuote(counter)), "echo 'no confirmed job ID'"), fake)
  Sys.chmod(fake, "0755")
  withr::local_envvar(PATH = paste(fixture$root, Sys.getenv("PATH"), sep = .Platform$path.sep))
  submit <- function() cluster_job_submit(script, scheduler = "slurm", echo = FALSE, fail_on_error = TRUE,
                                          tracking_sqlite_db = fixture$db, tracking_args = fixture$tracking)
  expect_error(submit(), "Job submission failed")
  records <- read_job_submission_attempts(fixture$db)
  expect_identical(records$submission_state, "UNKNOWN")
  expect_true(is.na(records$scheduler_job_id))
  expect_true(file.exists(file.path(dirname(records$manifest_path), "submission.stdout")))
  expect_error(submit(), "unconfirmed")
  expect_length(readLines(counter), 1L)
})

test_that("cohort controllers stop at the first real scheduler rejection or lost acknowledgement", {
  skip_on_os("windows")
  for (failure in c("Invalid account", "Socket timed out on send/recv operation")) {
    fixture <- make_submission_fixture()
    scheduler <- file.path(fixture$root, "sbatch")
    counter <- file.path(fixture$root, "invocations")
    writeLines(c("#!/bin/sh", paste("echo invoked >>", shQuote(counter)),
      paste("echo", shQuote(paste0("sbatch: error: Batch job submission failed: ", failure)), ">&2"),
      "exit 1"), scheduler)
    Sys.chmod(scheduler, "0755")
    withr::local_envvar(PATH = paste(fixture$root, Sys.getenv("PATH"), sep = .Platform$path.sep))
    local_mocked_bindings(process_subject = function(scfg, sub_cfg, ...) {
      tracking <- fixture$tracking
      tracking$stage <- "fmriprep"
      tracking$sub_id <- sub_cfg$sub_id[[1L]]
      tracking$unit_key <- tracking_unit_key("fmriprep", sub_id = tracking$sub_id)
      cluster_job_submit("true", scheduler = "slurm", echo = FALSE,
        tracking_sqlite_db = fixture$db, tracking_args = tracking)
    })
    subjects <- data.frame(sub_id = sprintf("%03d", seq_len(49L)), ses_id = NA_character_)
    expect_error(submit_subjects(structure(list(), class = "bg_project_cfg"),
      steps = c(fmriprep = TRUE), resolved_subjects = subjects, preflight_checked = TRUE), failure)
    expect_length(readLines(counter), 1L)
    attempts <- read_job_submission_attempts(fixture$db)
    expect_equal(nrow(attempts), 1L)
    expect_identical(attempts$submission_state, if (failure == "Invalid account") "REJECTED" else "UNKNOWN")
    expect_true(file.exists(file.path(dirname(attempts$manifest_path), "submission.stderr")))
  }
})

test_that("worker-confirmed completion survives a lost client acknowledgement", {
  skip_on_os("windows")
  skip_if(Sys.which("bash") == "" || Sys.which("md5sum") == "")
  fixture <- make_submission_fixture()
  worker <- file.path(fixture$root, "worker.R")
  writeLines('BrainGnomes::update_tracked_job_status(Sys.getenv("sqlite_db"), Sys.getenv("BG_WORKER_JOB_ID"), "COMPLETED", strict = TRUE)', worker)
  scheduler <- file.path(fixture$root, "sbatch")
  writeLines(c("#!/bin/bash", 'for arg; do worker="$arg"; done',
    paste('SLURM_JOB_ID=941 bash "$worker" >', shQuote(file.path(fixture$root, "worker.log")), '2>&1 || exit $?'),
    "echo 'sbatch: error: Socket timed out on send/recv operation' >&2", "exit 1"), scheduler)
  Sys.chmod(scheduler, "0755")
  withr::local_envvar(PATH = paste(fixture$root, Sys.getenv("PATH"), sep = .Platform$path.sep))
  withr::local_envvar(c(SLURM_ARRAY_JOB_ID = NA, SLURM_ARRAY_TASK_ID = NA,
    PBS_JOBID = NA, PBS_ARRAYID = NA, PBS_ARRAY_INDEX = NA))
  expect_error(cluster_job_submit(worker, scheduler = "slurm", echo = FALSE,
    tracking_sqlite_db = fixture$db, tracking_args = fixture$tracking), "Socket timed out")
  expect_identical(get_tracked_job_status("941", sqlite_db = fixture$db)$status, "COMPLETED")
  expect_identical(read_job_submission_attempts(fixture$db)$submission_state, "ACCEPTED")
  expect_identical(read_job_submission_attempts(fixture$db)$scheduler_job_id, "941")
})

test_that("dynamic postprocessing arrays use the pre-registered submission path", {
  root <- system.file(package = "BrainGnomes")
  if (dir.exists(file.path(root, "inst"))) root <- file.path(root, "inst")
  for (extension in c("sbatch", "pbs")) {
    lines <- readLines(file.path(root, "hpc_scripts", paste0("postprocess_subject.", extension)))
    expect_true(any(grepl('"${pkg_dir}/submit_job.R"', lines, fixed = TRUE)))
    expect_false(any(grepl("array_jid=$(sbatch", lines, fixed = TRUE)))
    expect_false(any(grepl("array_jid=$(qsub", lines, fixed = TRUE)))
    expect_true(any(grepl('--child_level "2"', lines, fixed = TRUE)))
  }
})

test_that("the child submission CLI retains options, ancestry, and the inherited bundle", {
  skip_on_os("windows")
  fixture <- make_submission_fixture()
  insert_tracked_job(fixture$db, "850", fixture$tracking)
  script <- file.path(fixture$root, "array.sh")
  writeLines(c("#!/bin/bash", "exit 0"), script)
  execution <- prepare_job_execution(allocate_job_contract(fixture$db, fixture$tracking), script, "sbatch", character())
  fake <- file.path(fixture$root, "sbatch")
  writeLines(c("#!/bin/sh", "echo 'Submitted batch job 851'"), fake)
  Sys.chmod(fake, "0755")
  runtime <- execution$runtime
  withr::local_envvar(c(PATH = paste(fixture$root, Sys.getenv("PATH"), sep = .Platform$path.sep),
                       BG_RUNTIME_BUNDLE = runtime$directory, BG_RUNTIME_LIBRARY = runtime$library,
                       BG_RUNTIME_SOURCE = if (is.null(runtime$source)) "" else runtime$source,
                       BG_RUNTIME_LOADER = runtime$loader, pkg_dir = runtime$helpers,
                       R_LIBS_USER = execution$environment[["R_LIBS_USER"]]))
  options <- "--time=01:02:03 --mem=2G"
  args <- c(shQuote(file.path(runtime$helpers, "submit_job.R")),
            "--script", shQuote(script), "--scheduler", "slurm",
            "--sqlite_db", shQuote(fixture$db), "--sequence_id", "run-one",
            "--scheduler_options", shQuote(options), "--array", "0-3%2",
            "--job_name", "postprocess_default_array", "--stage", "postprocess",
            "--stream", "default", "--sub_id", "01", "--job_role", "array",
            "--parent_job_id", "850", "--child_level", "2")
  output <- system2(file.path(R.home("bin"), "Rscript"), args, stdout = TRUE, stderr = TRUE)
  expect_null(attr(output, "status"), info = paste(output, collapse = "\n"))
  expect_true("851" %in% output)
  row <- get_tracked_job_status("851", sqlite_db = fixture$db)
  expect_identical(
    row$scheduler_options,
    "--time=01:02:03 --mem=2G --job-name=postprocess_default_array --array=0-3%2"
  )
  expect_identical(row$child_level, 2L)
  expect_identical(row$parent_id, get_tracked_job_status("850", sqlite_db = fixture$db)$id)
  expect_identical(read_job_submission_attempts(fixture$db)$runtime_directory, runtime$directory)
})

test_that("fallback replay preserves requeues, array ownership and conflicting evidence", {
  fixture <- make_submission_fixture()
  attempt <- register_submission_fixture(fixture)
  directory <- worker_fallback_dir(fixture$db)
  # Emit an emergency fallback update for a particular scheduler execution and import it.
  emit <- function(kind, code = NA_integer_, restart = 0L, task = "allocation") {
    update <- list(
      schema_version = "brain-gnomes-worker-status-v1",
      contract_id = attempt$contract$contract_id,
      job_id = "123",
      target_job_id = "123",
      task_id = task,
      execution = paste0("instance-", restart),
      restart = restart,
      kind = kind,
      exit_code = code,
      signal = "-",
      timestamp = "2026-12-12T09:00:00Z",
      cascade = FALSE,
      output_manifest = NA_character_,
      runtime_info = NULL,
      stage = fixture$tracking$stage,
      unit_key = fixture$tracking$unit_key
    )
    write_worker_fallback_file(directory, update)
    reconcile_worker_status(fixture$db)
  }
  emit("BOOTSTRAP", 1L, task = "0")
  expect_identical(get_tracked_job_status("123", sqlite_db = fixture$db)$status, "QUEUED")
  emit("EXIT", 7L)
  emit("STARTED")
  expect_identical(get_tracked_job_status("123", sqlite_db = fixture$db)$status, "FAILED")
  emit("STARTED", restart = 1L)
  expect_identical(get_tracked_job_status("123", sqlite_db = fixture$db)$status, "STARTED")
  emit("EXIT", 0L, restart = 1L)
  expect_identical(reconcile_worker_status(fixture$db), 0L)
  expect_length(list.files(directory), 0L)
  con <- tracking_db_connect(fixture$db)
  on.exit(DBI::dbDisconnect(con))
  expect_false(DBI::dbExistsTable(con, "worker_events"))
  expect_identical(get_tracked_job_status("123", sqlite_db = fixture$db)$status, "COMPLETED")
  emit("FAILED", restart = 1L)
  expect_identical(get_tracked_job_status("123", sqlite_db = fixture$db)$failure_category, "STATUS_CONFLICT")
  dir.create(directory, showWarnings = FALSE)
  writeLines("bad fallback", file.path(directory, "malformed.tsv"))
  expect_error(reconcile_worker_status(fixture$db), "Malformed worker fallback file")
  expect_true(file.exists(file.path(directory, "malformed.tsv")))
  # Read-only preview warns instead of crashing inspection when a damaged fallback is present.
  expect_warning(
    expect_identical(get_tracked_job_status("123", sqlite_db = fixture$db)$failure_category, "STATUS_CONFLICT"),
    "Pending worker updates"
  )
})

test_that("a worker preserves its payload exit if both SQLite and fallback fail", {
  skip_on_os("windows")
  fixture <- make_submission_fixture()
  contract <- allocate_job_contract(fixture$db, fixture$tracking)
  execution <- prepare_job_execution(contract, "exit 23", "sbatch", c(sqlite_db = fixture$db))
  write_job_manifest(contract, execution$script, "sbatch", "/fake/sbatch", "",
    execution$environment, FALSE, NULL, "afterok", "sbatch", fixture$tracking)
  # No registration and a file blocking creation of the fallback directory.
  file.create(execution$fallback_dir)
  log <- suppressWarnings(system2("bash", shQuote(execution$script), stdout = TRUE, stderr = TRUE))
  expect_identical(attr(log, "status"), 23L)
  expect_match(paste(log, collapse = "\n"), "worker status unavailable")
})

test_that("reconciliation recovers a killed worker from its exact marker and derivatives", {
  fixture <- make_submission_fixture()
  tracking <- fixture$tracking
  tracking$stage <- "fmriprep"
  tracking$scheduler <- "slurm"
  contract <- allocate_job_contract(fixture$db, tracking)
  marker <- file.path(fixture$root, ".fmriprep_sub-01_complete")
  output <- file.path(fixture$root, "output")
  dir.create(output)
  manifest <- write_job_manifest(contract, "true", "sbatch", "/fake/sbatch", "",
    c(complete_file = marker), FALSE, NULL, "afterok", "fixture", tracking)
  tracking$job_manifest_path <- manifest$path
  tracking$job_manifest_checksum <- manifest$checksum
  register_job_submission(fixture$db, contract, tracking)
  bind_job_submission(fixture$db, contract$contract_id, "860")
  directory <- worker_fallback_dir(fixture$db)
  write_worker_fallback_file(directory, list(
    schema_version = "brain-gnomes-worker-status-v1",
    contract_id = contract$contract_id, job_id = "860", target_job_id = "860",
    task_id = "allocation", execution = "instance1", restart = 0L,
    kind = "STARTED", exit_code = NA_integer_, signal = "-",
    timestamp = "2026-12-12T10:00:00Z", cascade = FALSE,
    output_manifest = NA_character_, runtime_info = NULL,
    stage = tracking$stage, unit_key = tracking$unit_key
  ))
  expect_identical(reconcile_worker_status(fixture$db), 1L)
  local_mocked_bindings(scheduler_job_status = function(job_ids, scheduler) {
    data.frame(job_id = job_ids, scheduler_status = "CANCELLED")
  })
  writeLines(c("timestamp", paste(contract$contract_id, "instance1", output, sep = "\t")), marker)
  expect_identical(reconcile_tracked_jobs(fixture$db)$action, "UPDATE_TERMINAL_FAILURE")
  writeLines("image", file.path(output, "sub-01_desc-preproc_T1w.nii"))
  expect_identical(reconcile_tracked_jobs(fixture$db)$action, "RECOVER_VERIFIED_OUTPUTS")
  writeLines(c("timestamp", paste("wrong-attempt", "instance1", output, sep = "\t")), marker)
  expect_identical(reconcile_tracked_jobs(fixture$db)$action, "UPDATE_TERMINAL_FAILURE")
  writeLines(c("timestamp", paste(contract$contract_id, "instance1", output, sep = "\t")), marker)
  expect_true(reconcile_tracked_jobs(fixture$db, dry_run = FALSE)$applied)
  row <- get_tracked_job_status("860", sqlite_db = fixture$db)
  expect_identical(row$status, "COMPLETED")
  expect_identical(row$scheduler_terminal_state, "CANCELLED")
  expect_true(verify_output_manifest(output, row$output_manifest)$verified)
  # A late cancellation/failure fallback must not clobber verified RECOVERED completion.
  write_worker_fallback_file(directory, list(
    schema_version = "brain-gnomes-worker-status-v1",
    contract_id = contract$contract_id, job_id = "860", target_job_id = "860",
    task_id = "allocation", execution = "instance1", restart = 0L,
    kind = "EXIT", exit_code = 143L, signal = "TERM",
    timestamp = "2026-12-12T10:05:00Z", cascade = FALSE,
    output_manifest = NA_character_, runtime_info = NULL,
    stage = tracking$stage, unit_key = tracking$unit_key
  ))
  reconcile_worker_status(fixture$db)
  row_after <- get_tracked_job_status("860", sqlite_db = fixture$db)
  expect_identical(row_after$status, "COMPLETED")
  expect_identical(row_after$failure_category, "RECOVERED")
  expect_true(verify_output_manifest(output, row_after$output_manifest)$verified)
  write_worker_fallback_file(directory, list(
    schema_version = "brain-gnomes-worker-status-v1",
    contract_id = contract$contract_id, job_id = "860", target_job_id = "860",
    task_id = "allocation", execution = "instance1", restart = 0L,
    kind = "COMPLETED", exit_code = NA_integer_, signal = "-",
    timestamp = "2026-12-12T10:04:00Z", cascade = FALSE,
    output_manifest = NA_character_, runtime_info = NULL,
    stage = tracking$stage, unit_key = tracking$unit_key
  ))
  reconcile_worker_status(fixture$db)
  mixed <- get_tracked_job_status("860", sqlite_db = fixture$db)
  expect_identical(mixed$failure_category, "RECOVERED")
  expect_identical(mixed$output_manifest, row$output_manifest)
})

test_that("sentinel status updates preserve target start time, exit code and runtime receipt", {
  fixture <- make_submission_fixture()
  parent_tr <- fixture$tracking
  parent_tr$stage <- "postprocess"
  parent_tr$job_role <- "controller"
  parent_tr$unit_key <- "subject::01::::postprocess::clean"
  parent_c <- allocate_job_contract(fixture$db, parent_tr)
  parent_m <- write_job_manifest(parent_c, "true", "sbatch", "/fake/sbatch", "",
    character(), FALSE, NULL, "afterok", "cmd", parent_tr)
  parent_tr$job_manifest_path <- parent_m$path
  parent_tr$job_manifest_checksum <- parent_m$checksum
  register_job_submission(fixture$db, parent_c, parent_tr)
  bind_job_submission(fixture$db, parent_c$contract_id, "901")
  directory <- worker_fallback_dir(fixture$db)
  writeLines(jsonlite::toJSON(list(verification_status = "verified",
    runtime = list(system = list(nodename = "node-parent"))), auto_unbox = TRUE),
    file.path(parent_c$directory, "runtime-pinst1.json"))
  write_worker_fallback_file(directory, list(
    schema_version = "brain-gnomes-worker-status-v1",
    contract_id = parent_c$contract_id, job_id = "901", target_job_id = "901",
    task_id = "allocation", execution = "pinst1", restart = 0L,
    kind = "STARTED", exit_code = NA_integer_, signal = "-",
    timestamp = "2026-12-12T10:00:00Z", cascade = FALSE,
    output_manifest = NA_character_, runtime_info = NULL,
    stage = parent_tr$stage, unit_key = parent_tr$unit_key
  ))
  write_worker_fallback_file(directory, list(
    schema_version = "brain-gnomes-worker-status-v1",
    contract_id = parent_c$contract_id, job_id = "901", target_job_id = "901",
    task_id = "allocation", execution = "pinst1", restart = 0L,
    kind = "EXIT", exit_code = 0L, signal = "-",
    timestamp = "2026-12-12T10:01:00Z", cascade = FALSE,
    output_manifest = NA_character_, runtime_info = NULL,
    stage = parent_tr$stage, unit_key = parent_tr$unit_key
  ))

  sent_tr <- parent_tr
  sent_tr$job_role <- "sentinel"
  sent_c <- allocate_job_contract(fixture$db, sent_tr)
  sent_m <- write_job_manifest(sent_c, "true", "sbatch", "/fake/sbatch", "",
    character(), FALSE, NULL, "afterany", "cmd", sent_tr)
  sent_tr$job_manifest_path <- sent_m$path
  sent_tr$job_manifest_checksum <- sent_m$checksum
  register_job_submission(fixture$db, sent_c, sent_tr)
  bind_job_submission(fixture$db, sent_c$contract_id, "902")
  write_worker_fallback_file(directory, list(
    schema_version = "brain-gnomes-worker-status-v1",
    contract_id = sent_c$contract_id, job_id = "902", target_job_id = "901",
    task_id = "allocation", execution = "sinst1", restart = 0L,
    kind = "FAILED", exit_code = NA_integer_, signal = "-",
    timestamp = "2026-12-12T10:05:00Z", cascade = TRUE,
    output_manifest = NA_character_, runtime_info = NULL,
    stage = sent_tr$stage, unit_key = sent_tr$unit_key
  ))

  reconcile_worker_status(fixture$db)
  row <- get_tracked_job_status("901", sqlite_db = fixture$db)
  expect_identical(row$status, "FAILED")
  expect_identical(row$time_started, "2026-12-12T10:00:00Z")
  expect_identical(row$exit_code, 0L)
  expect_identical(row$runtime_host, "node-parent")
  expect_identical(row$contract_status, "VERIFIED")
})

test_that("sentinel recovery checks every final image in the stream", {
  dir <- withr::local_tempdir()
  env <- list(out_dir = dir, stream_name = "clean", sub_id = "01", postprocess_bids_desc = "clean")
  inputs <- paste0("sub-01_task-rest_run-", 1:2, "_desc-preproc_bold.nii.gz")
  rows <- lapply(inputs, function(input) list(status = "COMPLETED", input_file = file.path(dir, input)))
  report <- list(sub_id = "01", stream_name = "clean", failed_count = 0L, n_tasks = 2L, tasks = rows)
  jsonlite::write_json(report, file.path(dir, ".postprocess_clean_array_summary.json"), auto_unbox = TRUE)
  outputs <- file.path(dir, sub("preproc", "clean", inputs))
  writeLines("one", outputs[1])
  expect_null(verified_postprocess_outputs(dir, env))
  writeLines("two", outputs[2])
  expect_type(verified_postprocess_outputs(dir, env), "character")
})

test_that("insert_tracked_job retries transient SQLite busy locks", {
  fixture <- make_submission_fixture()
  real_submit <- submit_tracking_query
  calls <- 0L
  local_mocked_bindings(
    submit_tracking_query = function(...) {
      calls <<- calls + 1L
      if (calls == 1L) stop("database is locked")
      real_submit(...)
    }
  )
  suppressMessages(insert_tracked_job(fixture$db, "971", list(job_name = "retry_insert_test")))
  expect_identical(calls, 2L)
  expect_identical(get_tracked_job_status("971", sqlite_db = fixture$db)$job_name, "retry_insert_test")
})

test_that("manifest md5 sidecar is sealed read-only and missing sidecar fails closed with a drift receipt", {
  skip_on_os("windows")
  fixture <- make_submission_fixture()
  contract <- allocate_job_contract(fixture$db, fixture$tracking)
  manifest <- write_job_manifest(contract, "true", "sbatch", "/fake/sbatch", "",
    character(), FALSE, NULL, "afterok", "sbatch", fixture$tracking)
  md5_path <- paste0(manifest$path, ".md5")
  expect_true(file.exists(md5_path))
  expect_identical(bitwAnd(as.integer(file.info(md5_path)$mode), as.integer(as.octmode("0222"))), 0L)

  unlink(md5_path)
  withr::local_envvar(BG_EXECUTION = "missing-md5-exec")
  expect_error(record_job_runtime_receipt("", "972", manifest$path), "Job contract verification failed")
  receipt_path <- file.path(dirname(manifest$path), "runtime-missing-md5-exec.json")
  expect_true(file.exists(receipt_path))
  receipt <- jsonlite::read_json(receipt_path, simplifyVector = TRUE)
  expect_identical(receipt$verification_status, "drift")
  expect_identical(receipt$enforcement, "failed")
  expect_identical(receipt$manifest$status, "missing_checksum")
})

test_that("PBS requeues increment BG_RESTART monotonically even under cross-node clock skew", {
  skip_on_os("windows")
  skip_if(Sys.which("bash") == "" || Sys.which("md5sum") == "")
  fixture <- make_submission_fixture()
  counter <- file.path(fixture$root, "pbs-attempt.count")
  payload <- file.path(fixture$root, "pbs-worker.sh")
  writeLines(c(
    "#!/bin/bash",
    paste0("if [ ! -f ", shQuote(counter), " ]; then"),
    paste0("  echo 1 > ", shQuote(counter)),
    "  exit 7",
    "fi",
    "exit 0"
  ), payload)
  Sys.chmod(payload, "0755")

  tracking <- fixture$tracking
  tracking$scheduler <- "torque"
  contract <- allocate_job_contract(fixture$db, tracking)
  execution <- prepare_job_execution(contract, payload, "qsub", c(sqlite_db = fixture$db))
  manifest <- write_job_manifest(contract, execution$script, "qsub", "/fake/qsub", "",
    execution$environment, FALSE, NULL, "afterok", "qsub", tracking)
  tracking$job_manifest_path <- manifest$path
  tracking$job_manifest_checksum <- manifest$checksum
  register_job_submission(fixture$db, contract, tracking)
  set_job_submission_state(fixture$db, contract$contract_id, "SUBMITTING")

  withr::local_envvar(c(
    PBS_JOBID = "980.pbs", PBS_ARRAYID = NA, PBS_ARRAY_INDEX = NA,
    SLURM_JOB_ID = NA, SLURM_ARRAY_JOB_ID = NA, SLURM_ARRAY_TASK_ID = NA
  ))
  first <- suppressWarnings(system2("bash", shQuote(execution$script), stdout = TRUE, stderr = TRUE))
  expect_identical(attr(first, "status"), 7L)
  # Force the second execution identifier to sort before the first.
  clock <- file.path(fixture$root, "date")
  writeLines(c("#!/bin/bash", "echo 0000000000"), clock)
  Sys.chmod(clock, "0755")
  withr::local_envvar(PATH = paste(fixture$root, Sys.getenv("PATH"), sep = .Platform$path.sep))
  second <- suppressWarnings(system2("bash", shQuote(execution$script), stdout = TRUE, stderr = TRUE))
  expect_true(is.null(attr(second, "status")) || identical(attr(second, "status"), 0L))

  # Read durable SQLite directly. No preview or importer should be required.
  expect_false(dir.exists(execution$fallback_dir))
  con <- tracking_db_connect(fixture$db)
  on.exit(DBI::dbDisconnect(con))
  expect_false(DBI::dbExistsTable(con, "worker_events"))
  direct <- DBI::dbGetQuery(con, "SELECT status, exit_code, last_restart, last_execution FROM job_tracking")
  expect_identical(direct$last_restart, 1L)
  expect_true(startsWith(direct$last_execution, "0000000000-"))
  expect_identical(direct$status, "COMPLETED")
  row <- get_tracked_job_status("980.pbs", sqlite_db = fixture$db)
  expect_identical(row$status, "COMPLETED")
  expect_identical(row$exit_code, 0L)
})

test_that("inspection reports pending updates and damaged contracts roll back individually", {
  fixture <- make_submission_fixture()
  bad <- register_submission_fixture(fixture)$contract
  other <- fixture$tracking
  other$unit_key <- "subject::02::::postprocess::default"
  good <- register_submission_fixture(fixture, other)$contract
  directory <- worker_fallback_dir(fixture$db)
  for (contract in list(bad, good)) {
    set_job_submission_state(fixture$db, contract$contract_id, "SUBMITTING")
    unit <- if (identical(contract, bad)) fixture$tracking$unit_key else other$unit_key
    job <- if (identical(contract, bad)) "910" else "911"
    update <- list(
      schema_version = "brain-gnomes-worker-status-v1",
      contract_id = contract$contract_id, job_id = job, target_job_id = job,
      task_id = "allocation", execution = "first", restart = 0L,
      kind = "EXIT", exit_code = 0L, signal = "-",
      timestamp = "2026-12-12T10:00:00Z", cascade = FALSE,
      output_manifest = NA_character_, runtime_info = NULL,
      stage = fixture$tracking$stage, unit_key = unit
    )
    write_worker_fallback_file(directory, update)
    if (identical(contract, bad)) {
      # Conflicting scheduler allocation for the same contract.
      update$job_id <- "999"
      update$target_job_id <- "999"
      write_worker_fallback_file(directory, update)
    }
  }
  con <- tracking_db_connect(fixture$db)
  on.exit(DBI::dbDisconnect(con))
  expect_warning(warn_pending_worker_status(fixture$db), "Pending worker updates")
  expect_equal(DBI::dbGetQuery(con, "SELECT count(*) FROM sqlite_temp_master")[[1L]], 0L)
  expect_identical(DBI::dbGetQuery(con, "SELECT count(*) AS n FROM main.job_tracking")$n, 0L)
  expect_error(reconcile_worker_status(fixture$db), "Conflicting scheduler allocations")
  rows <- DBI::dbGetQuery(con, "SELECT job_id, status FROM main.job_tracking")
  expect_identical(rows$job_id, "911")
  expect_identical(rows$status, "COMPLETED")
})

test_that("requeues cannot inherit older execution evidence", {
  fixture <- make_submission_fixture()
  contract <- register_submission_fixture(fixture)$contract
  directory <- worker_fallback_dir(fixture$db)
  writeLines('{"verification_status":"verified"}', file.path(contract$directory, "runtime-first.json"))
  write_worker_fallback_file(directory, list(
    schema_version = "brain-gnomes-worker-status-v1",
    contract_id = contract$contract_id, job_id = "912", target_job_id = "912",
    task_id = "allocation", execution = "first", restart = 0L,
    kind = "EXIT", exit_code = 7L, signal = "-",
    timestamp = "2026-12-12T10:00:00Z", cascade = FALSE,
    output_manifest = "{}", runtime_info = NULL,
    stage = fixture$tracking$stage, unit_key = fixture$tracking$unit_key
  ))
  reconcile_worker_status(fixture$db)
  write_worker_fallback_file(directory, list(
    schema_version = "brain-gnomes-worker-status-v1",
    contract_id = contract$contract_id, job_id = "912", target_job_id = "912",
    task_id = "allocation", execution = "next", restart = 1L,
    kind = "QUEUED", exit_code = NA_integer_, signal = "-",
    timestamp = "2026-12-12T10:01:00Z", cascade = FALSE,
    output_manifest = NA_character_, runtime_info = NULL,
    stage = fixture$tracking$stage, unit_key = fixture$tracking$unit_key
  ))
  reconcile_worker_status(fixture$db)
  row <- get_tracked_job_status("912", sqlite_db = fixture$db)
  expect_identical(row$status, "QUEUED")
  expect_true(all(is.na(row[c("output_manifest", "exit_code", "runtime_receipt_path", "time_ended")])))
})

test_that("output recovery handles corrupt JSON, BSD runtime names, and aroma lock preflight", {
  fixture <- make_submission_fixture()
  dir <- file.path(fixture$root, "postproc")
  dir.create(dir)
  env <- list(out_dir = dir, stream_name = "clean", sub_id = "01", postprocess_bids_desc = "clean")
  writeLines("{truncated", file.path(dir, ".postprocess_clean_array_summary.json"))
  expect_null(verified_postprocess_outputs(dir, env))

  # Spool-less recovery matches BSD/non-numeric BG_EXECUTION runtime receipts and handles corrupt extract_rois JSON.
  tracking <- fixture$tracking
  tracking$stage <- "fmriprep"
  tracking$scheduler <- "slurm"
  contract <- allocate_job_contract(fixture$db, tracking)
  marker <- file.path(fixture$root, ".fmriprep_sub-01_complete")
  output <- file.path(fixture$root, "fmriprep_out")
  dir.create(output)
  writeLines("bold", file.path(output, "sub-01_task-rest_desc-preproc_bold.nii.gz"))
  manifest <- write_job_manifest(contract, "true", "sbatch", "/fake/sbatch", "",
    c(complete_file = marker), FALSE, NULL, "afterok", "sbatch", tracking)
  tracking$job_manifest_path <- manifest$path
  tracking$job_manifest_checksum <- manifest$checksum
  register_job_submission(fixture$db, contract, tracking)
  bind_job_submission(fixture$db, contract$contract_id, "915")
  writeLines("{}", file.path(contract$directory, "runtime-1734117600N-0-1-2.json"))
  writeLines(c("2026-12-13 12:00:00", paste(contract$contract_id, "1734117600N-0-1-2", output, sep = "\t")), marker)
  con <- tracking_db_connect(fixture$db)
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  expect_type(verified_worker_outputs(con, contract$contract_id), "character")

  # Corrupt extract_rois _outputs.json returns NULL instead of throwing.
  ex_tracking <- fixture$tracking
  ex_tracking$stage <- "extract_rois"
  ex_tracking$unit_key <- "subject::01::::extract_rois::default"
  ex_contract <- allocate_job_contract(fixture$db, ex_tracking)
  ex_marker <- file.path(fixture$root, ".extract_sub-01_complete")
  writeLines("{broken", file.path(fixture$root, ".extract_sub-01_outputs.json"))
  ex_manifest <- write_job_manifest(ex_contract, "true", "sbatch", "/fake/sbatch", "",
    c(complete_file = ex_marker), FALSE, NULL, "afterok", "sbatch", ex_tracking)
  ex_tracking$job_manifest_path <- ex_manifest$path
  ex_tracking$job_manifest_checksum <- ex_manifest$checksum
  register_job_submission(fixture$db, ex_contract, ex_tracking)
  bind_job_submission(fixture$db, ex_contract$contract_id, "916")
  writeLines("{}", file.path(ex_contract$directory, "runtime-exec1.json"))
  writeLines(c("2026-12-13 12:00:00", paste(ex_contract$contract_id, "exec1", output, sep = "\t")), ex_marker)
  expect_null(verified_worker_outputs(con, ex_contract$contract_id))

  # Standalone aroma runs also check for stale heudiconv.lock.
  bids_dir <- file.path(fixture$root, "bids_lock_test")
  dir.create(bids_dir)
  writeLines("lock", file.path(bids_dir, "heudiconv.lock"))
  expect_match(project_bids_lock_issue(list(metadata = list(bids_directory = bids_dir)), "aroma"), "heudiconv.lock")
})

test_that("busy transactions roll back before retry and unrelated errors propagate", {
  fixture <- make_submission_fixture()
  calls <- 0L
  suppressMessages(job_submission_transaction(fixture$db, function(con) {
    calls <<- calls + 1L
    expect_lte(DBI::dbGetQuery(con, "PRAGMA busy_timeout")[[1L]], 250L)
    DBI::dbExecute(con, "CREATE TABLE retry_probe (id INTEGER PRIMARY KEY)")
    if (calls == 1L) stop("database is locked")
    DBI::dbExecute(con, "INSERT INTO retry_probe VALUES (1)")
  }))
  expect_identical(calls, 2L)
  expect_error(retry_sqlite_busy(function() {
    calls <<- calls + 1L
    stop("no such table")
  }), "no such table")
  expect_identical(calls, 3L)
})

test_that("a delayed start fills in its timestamp without reversing a direct exit", {
  fixture <- make_submission_fixture()
  attempt <- register_submission_fixture(fixture)
  contract <- attempt$contract$contract_id
  set_job_submission_state(fixture$db, contract, "SUBMITTING")
  directory <- worker_fallback_dir(fixture$db)
  withr::local_envvar(c(sqlite_db = fixture$db, BG_FALLBACK_DIR = directory,
    BG_WORKER_JOB_ID = "991", BG_ATTEMPT_ID = contract, BG_TASK_ID = "allocation",
    BG_EXECUTION = "123-0-1", BG_RESTART = "0", BG_SQLITE_RETRY_SECONDS = "0",
    BG_EVENT_STAGE = fixture$tracking$stage, BG_EVENT_UNIT = utils::URLencode(fixture$tracking$unit_key)))
  holder <- job_submission_connect(fixture$db)
  on.exit(DBI::dbDisconnect(holder))
  DBI::dbExecute(holder, "BEGIN IMMEDIATE")
  tryCatch(expect_message(write_worker_status("991", "STARTED"), "saving fallback"),
    finally = DBI::dbRollback(holder))
  expect_length(list.files(directory), 1L)
  write_worker_status("991", "EXIT", code = "7")
  query <- "SELECT status, time_started, exit_code FROM main.job_tracking WHERE job_id='991'"
  direct <- DBI::dbGetQuery(holder, query)
  expect_identical(direct$status, "FAILED")
  expect_true(is.na(direct$time_started))
  expect_identical(reconcile_worker_status(fixture$db), 1L)
  expect_length(list.files(directory), 0L)
  replayed <- DBI::dbGetQuery(holder, query)
  expect_false(is.na(replayed$time_started))
  expect_identical(replayed$status, "FAILED")
  expect_equal(replayed$exit_code, 7L)
  expect_identical(reconcile_worker_status(fixture$db), 0L)
})

test_that("sealed helpers persist manifests directly with an unusable inherited R_HOME", {
  skip_on_os("windows")
  skip_if(!nzchar(Sys.which("md5sum")))
  fixture <- make_submission_fixture()
  tracking <- fixture$tracking
  contract <- allocate_job_contract(fixture$db, tracking)
  payload <- file.path(fixture$root, "payload.sh")
  output <- file.path(fixture$root, "outputs")
  dir.create(output)
  writeLines("synthetic", file.path(output, "image.nii"))
  writeLines(c("#!/bin/bash", "set -eu", 'source "$pkg_dir/shell_functions"',
    paste('bg_report_status --job_id "$SLURM_JOB_ID" --sqlite_db "$sqlite_db"',
          '--status COMPLETED --output_dir', shQuote(output))), payload)
  execution <- prepare_job_execution(contract, payload, "sbatch",
    c(sqlite_db = fixture$db, upd_job_status_path = system.file("upd_job_status.R", package = "BrainGnomes")))
  manifest <- write_job_manifest(contract, execution$script, "sbatch", "/fake/sbatch", "",
    execution$environment, FALSE, NULL, "afterok", "fixture", tracking)
  tracking$job_manifest_path <- manifest$path
  tracking$job_manifest_checksum <- manifest$checksum
  register_job_submission(fixture$db, contract, tracking)
  set_job_submission_state(fixture$db, contract$contract_id, "SUBMITTING")
  log <- system2("bash", shQuote(execution$script), stdout = TRUE, stderr = TRUE,
    env = c("R_HOME=/missing", "RSCRIPT_BIN=", "SLURM_JOB_ID=992",
            "SLURM_ARRAY_JOB_ID=", "SLURM_ARRAY_TASK_ID="))
  expect_null(attr(log, "status"), info = paste(log, collapse = "\n"))
  con <- tracking_db_connect(fixture$db)
  on.exit(DBI::dbDisconnect(con))
  expect_false(DBI::dbExistsTable(con, "worker_events"))
  row <- DBI::dbGetQuery(con, "SELECT * FROM main.job_tracking WHERE job_id='992'")
  expect_identical(row$status, "COMPLETED")
  expect_equal(row$exit_code, 0L)
  expect_false(is.na(row$time_started))
  expect_match(row$output_manifest, "image.nii", fixed = TRUE)
  expect_false(dir.exists(execution$fallback_dir))
})

test_that("retry clamping, signal budget cap, normalized DB paths, corrupt runtime JSON, and empty manifests work cleanly", {
  fixture <- make_submission_fixture()

  # Keep real jitter but simulate elapsed time. On a busy runner the OS
  # can wake a real sleep after this deliberately short deadline.
  elapsed <- 0
  retry <- retry_sqlite_busy
  environment(retry) <- list2env(list(
    proc.time = function() c(elapsed = elapsed),
    Sys.sleep = function(seconds) elapsed <<- elapsed + seconds
  ), parent = environment(retry))
  attempts <- 0L
  suppressMessages(res <- retry(function() {
    attempts <<- attempts + 1L
    if (attempts == 1L) stop("database is locked")
    "ok"
  }, timeout = 0.2))
  expect_identical(res, "ok")
  expect_identical(attempts, 2L)
  expect_gt(elapsed, 0)
  expect_lte(elapsed, 0.2 - 0.02)

  # Signal termination caps retry budget to <= 5s (well inside Slurm KillWait).
  attempt <- register_submission_fixture(fixture)
  contract <- attempt$contract$contract_id
  set_job_submission_state(fixture$db, contract, "SUBMITTING")
  seen_timeout <- NA_real_
  withr::with_envvar(c(
    sqlite_db = fixture$db, BG_FALLBACK_DIR = worker_fallback_dir(fixture$db),
    BG_WORKER_JOB_ID = "993", BG_ATTEMPT_ID = contract, BG_TASK_ID = "allocation",
    BG_EXECUTION = "sig-exec", BG_RESTART = "0", BG_SQLITE_RETRY_SECONDS = "40",
    BG_EVENT_STAGE = fixture$tracking$stage, BG_EVENT_UNIT = utils::URLencode(fixture$tracking$unit_key)
  ), {
    with_mocked_bindings(job_submission_transaction = function(sqlite_db, action, timeout = 40) {
      seen_timeout <<- timeout
      stop("database is locked")
    }, {
      suppressMessages(write_worker_status("993", "EXIT", code = "143", signal = "TERM"))
    })
  })
  expect_lte(seen_timeout, 5)
  unlink(worker_fallback_dir(fixture$db), recursive = TRUE)

  # Corrupt runtime JSON returns NULL outside any SQLite transaction without failing status updates.
  bad_rt <- file.path(fixture$root, "runtime-corrupt.json")
  writeLines("{truncated", bad_rt)
  expect_null(read_runtime_receipt_info(bad_rt))

  # Normalized/symlink DB paths and empty output_manifest route through direct worker status.
  other_tr <- fixture$tracking
  other_tr$unit_key <- "subject::09::::fmriprep::default"
  attempt2 <- register_submission_fixture(fixture, other_tr)
  set_job_submission_state(fixture$db, attempt2$contract$contract_id, "SUBMITTING")
  db_alias <- file.path(dirname(fixture$db), ".", basename(fixture$db))
  withr::local_envvar(c(
    sqlite_db = fixture$db, BG_FALLBACK_DIR = worker_fallback_dir(fixture$db),
    BG_WORKER_JOB_ID = "994", BG_ATTEMPT_ID = attempt2$contract$contract_id,
    BG_TASK_ID = "allocation", BG_EXECUTION = "alias-exec", BG_RESTART = "0",
    BG_SQLITE_RETRY_SECONDS = "5", BG_EVENT_STAGE = other_tr$stage,
    BG_EVENT_UNIT = utils::URLencode(other_tr$unit_key)
  ))
  update_tracked_job_status(db_alias, "994", "COMPLETED", output_manifest = "", strict = TRUE)
  row <- get_tracked_job_status("994", sqlite_db = fixture$db)
  expect_identical(row$status, "COMPLETED")
  expect_true(is.na(row$output_manifest))

  # Array task STARTED updates do not thrash runtime_receipt_path once started.
  arr_tr <- fixture$tracking
  arr_tr$job_role <- "array"
  arr_tr$unit_key <- "subject::10::::postprocess::clean"
  attempt3 <- register_submission_fixture(fixture, arr_tr)
  set_job_submission_state(fixture$db, attempt3$contract$contract_id, "SUBMITTING")
  rt0 <- list(path = "/tmp/rt0.json", checksum = "aaa", host = "node0", contract_status = "VERIFIED")
  rt1 <- list(path = "/tmp/rt1.json", checksum = "bbb", host = "node1", contract_status = "VERIFIED")
  withr::with_envvar(c(
    sqlite_db = fixture$db, BG_FALLBACK_DIR = worker_fallback_dir(fixture$db),
    BG_WORKER_JOB_ID = "995", BG_ATTEMPT_ID = attempt3$contract$contract_id,
    BG_TASK_ID = "0", BG_EXECUTION = "arr-0", BG_RESTART = "0",
    BG_EVENT_STAGE = arr_tr$stage, BG_EVENT_UNIT = utils::URLencode(arr_tr$unit_key)
  ), write_worker_status("995", "STARTED", runtime_info = rt0))
  withr::with_envvar(c(
    sqlite_db = fixture$db, BG_FALLBACK_DIR = worker_fallback_dir(fixture$db),
    BG_WORKER_JOB_ID = "995", BG_ATTEMPT_ID = attempt3$contract$contract_id,
    BG_TASK_ID = "1", BG_EXECUTION = "arr-1", BG_RESTART = "0",
    BG_EVENT_STAGE = arr_tr$stage, BG_EVENT_UNIT = utils::URLencode(arr_tr$unit_key)
  ), write_worker_status("995", "STARTED", runtime_info = rt1))
  arr_row <- get_tracked_job_status("995", sqlite_db = fixture$db)
  expect_identical(arr_row$status, "STARTED")
  expect_identical(arr_row$runtime_receipt_path, "/tmp/rt0.json")
})
