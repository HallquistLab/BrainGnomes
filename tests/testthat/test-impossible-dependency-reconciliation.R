test_that("dependent Slurm submissions pass --kill-on-invalid-dep=yes unless explicitly overridden", {
  root <- tempfile("kill_dep_")
  dir.create(root, recursive = TRUE)
  on.exit(unlink(root, recursive = TRUE, force = TRUE), add = TRUE)

  script <- file.path(root, "worker.sbatch")
  writeLines(c("#!/usr/bin/env bash", "exit 0"), script)
  Sys.chmod(script, mode = "0755")

  captured_calls <- list()
  run_sub <- function(scheduler, wait_jobs = NULL, sched_args = NULL) {
    captured_calls <<- list()
    testthat::with_mocked_bindings(
      system2 = function(command, args = character(), stdout = "", stderr = "", ...) {
        captured_calls[[length(captured_calls) + 1L]] <<- list(command = command, args = args)
        if (checkmate::test_string(stdout, min.chars = 1L)) {
          writeLines(if (scheduler == "sbatch") "Submitted batch job 9001" else "9001.pbs", stdout)
        }
        0L
      },
      .package = "base",
      cluster_job_submit(
        script,
        scheduler = scheduler,
        sched_args = sched_args,
        wait_jobs = wait_jobs,
        echo = FALSE
      )
    )
    paste(c(captured_calls[[1L]]$command, captured_calls[[1L]]$args), collapse = " ")
  }

  # Dependent Slurm job gets --dependency and --kill-on-invalid-dep=yes
  cmd_dep <- run_sub("sbatch", wait_jobs = c("101", "102"), sched_args = "--mem=4G")
  expect_true(grepl("--dependency=afterok:101:102", cmd_dep, fixed = TRUE))
  expect_true(grepl("--kill-on-invalid-dep=yes", cmd_dep, fixed = TRUE))

  # Independent Slurm job does NOT get --kill-on-invalid-dep=yes
  cmd_indep <- run_sub("sbatch", wait_jobs = NULL, sched_args = "--mem=4G")
  expect_false(grepl("--kill-on-invalid-dep", cmd_indep, fixed = TRUE))

  # Explicit user override is preserved without duplication
  cmd_override <- run_sub("sbatch", wait_jobs = "101", sched_args = "--mem=4G --kill-on-invalid-dep=no")
  expect_true(grepl("--kill-on-invalid-dep=no", cmd_override, fixed = TRUE))
  expect_false(grepl("--kill-on-invalid-dep=yes", cmd_override, fixed = TRUE))

  # PBS/TORQUE submissions do not receive Slurm's --kill-on-invalid-dep flag
  cmd_pbs <- run_sub("qsub", wait_jobs = "101", sched_args = "-l mem=4gb")
  expect_true(grepl("-W depend=afterok:101", cmd_pbs, fixed = TRUE))
  expect_false(grepl("--kill-on-invalid-dep", cmd_pbs, fixed = TRUE))

  # Scheduler arg registry recognizes --kill-on-invalid-dep
  spec <- slurm_option_lookup("--kill-on-invalid-dep")
  expect_false(is.null(spec))
  expect_identical(spec$key, "kill-on-invalid-dep")
})

test_that("slurm_job_status enriches queued jobs with squeue pending reasons and handles arrays and squeue failures", {
  # 1. Mixed queued reasons + non-queued jobs + array task collapse
  squeue_calls <- 0L
  obs <- testthat::with_mocked_bindings(
    Sys.which = function(names) {
      stats::setNames(paste0("/usr/bin/", names), names)
    },
    system2 = function(command, args = character(), ...) {
      if (identical(command, "sacct")) {
        return(c(
          "JobID|Submit|Timelimit|Start|End|State",
          "201|2026-01-01T00:00:00|01:00:00|Unknown|Unknown|PENDING",
          "202|2026-01-01T00:00:00|01:00:00|Unknown|Unknown|PENDING",
          "203|2026-01-01T00:00:00|01:00:00|2026-01-01T00:01:00|Unknown|RUNNING",
          "204_0|2026-01-01T00:00:00|01:00:00|Unknown|Unknown|PENDING",
          "204_1|2026-01-01T00:00:00|01:00:00|Unknown|Unknown|PENDING",
          "205_0|2026-01-01T00:00:00|01:00:00|Unknown|Unknown|PENDING",
          "205_1|2026-01-01T00:00:00|01:00:00|Unknown|Unknown|PENDING"
        ))
      }
      if (identical(command, "squeue")) {
        squeue_calls <<- squeue_calls + 1L
        return(c(
          "201|PENDING|(DependencyNeverSatisfied)|afterok:100(failed)",
          "202|PENDING|Priority|(null)",
          "204_0|PENDING|DependencyNeverSatisfied|afterok:100",
          "204_1|PENDING|DependencyNeverSatisfied|afterok:100",
          "205_0|PENDING|DependencyNeverSatisfied|afterok:100",
          "205_1|PENDING|Resources|(null)"
        ))
      }
      stop("Unexpected command: ", command)
    },
    .package = "base",
    scheduler_job_status(c("201", "202", "203", "204", "205"), scheduler = "slurm")
  )

  expect_identical(squeue_calls, 1L)
  expect_identical(obs$scheduler_status, c("QUEUED", "QUEUED", "RUNNING", "QUEUED", "QUEUED"))
  expect_identical(obs$scheduler_reason[[1L]], "DependencyNeverSatisfied")
  expect_true(grepl("DependencyNeverSatisfied", obs$query_detail[[1L]], fixed = TRUE))
  expect_true(grepl("afterok:100", obs$query_detail[[1L]], fixed = TRUE))
  expect_identical(obs$scheduler_reason[[2L]], "Priority")
  expect_true(is.na(obs$scheduler_reason[[3L]]))
  # Array 204: all tasks DependencyNeverSatisfied -> DependencyNeverSatisfied
  expect_identical(obs$scheduler_reason[[4L]], "DependencyNeverSatisfied")
  # Array 205: mixed tasks -> NOT collapsed to DependencyNeverSatisfied
  expect_false(identical(obs$scheduler_reason[[5L]], "DependencyNeverSatisfied"))

  # 2. Failing squeue degrades cleanly to conservative QUEUED observation
  obs_nosq <- testthat::with_mocked_bindings(
    Sys.which = function(names) stats::setNames(paste0("/usr/bin/", names), names),
    system2 = function(command, args = character(), ...) {
      if (identical(command, "sacct")) {
        return(c("JobID|Submit|Timelimit|Start|End|State", "301|2026-01-01T00:00:00|01:00:00|Unknown|Unknown|PENDING"))
      }
      structure("squeue timeout", status = 1L)
    },
    .package = "base",
    scheduler_job_status("301", scheduler = "slurm")
  )
  expect_identical(obs_nosq$scheduler_status, "QUEUED")
  expect_true(is.na(obs_nosq$scheduler_reason))
})

test_that("reconcile_tracked_jobs handles dry-run, confirmed cancel, pending cancel, conflicts, PBS, and idempotence", {
  root <- tempfile("reconcile_dep_")
  dir.create(root, recursive = TRUE)
  on.exit(unlink(root, recursive = TRUE, force = TRUE), add = TRUE)
  db <- file.path(root, "jobs.sqlite")
  create_tracking_db(db)
  ensure_tracking_db_schema(db)

  insert_row <- function(job_id, contract_id, unit_key, stage, sub_id, scheduler = "slurm",
                         status = "QUEUED", failure_category = NA_character_, stream = NA_character_) {
    con <- job_submission_connect(db)
    on.exit(DBI::dbDisconnect(con), add = TRUE)
    DBI::dbExecute(con, paste(
      "INSERT INTO job_tracking (job_id, contract_id, unit_key, stage, stream, sub_id, job_role,",
      "scheduler, status, failure_category, sequence_id) VALUES (?, ?, ?, ?, ?, ?, 'subject', ?, ?, ?, 'run-1')"
    ), params = list(job_id, contract_id, unit_key, stage, stream, sub_id, scheduler, status, failure_category))
  }

  insert_row("100", "c-100", "fmriprep:01", "fmriprep", "01", "slurm", "FAILED")
  insert_row("101", "c-101", "aroma:01", "aroma", "01", "slurm", "QUEUED")
  insert_row("102", "c-102", "postprocess:01:s1", "postprocess", "01", "slurm", "QUEUED", stream = "s1")
  insert_row("103", "c-103", "aroma:02", "aroma", "02", "slurm", "QUEUED")
  insert_row("104", "c-104", "aroma:03", "aroma", "03", "torque", "QUEUED")
  insert_row("105", "c-105", "aroma:04", "aroma", "04", "slurm", "QUEUED", failure_category = "STATUS_CONFLICT")

  # 1. Dry-run is strictly read-only and never calls scancel
  cancel_calls <- list()
  obs_dry <- testthat::with_mocked_bindings(
    scheduler_job_status = function(job_ids, scheduler = "local", user = NULL) {
      if (identical(scheduler, "torque")) {
        return(data.frame(
          job_id = job_ids, scheduler = "torque",
          scheduler_status = rep("QUEUED", length(job_ids)),
          scheduler_raw_status = rep("Q", length(job_ids)),
          scheduler_reason = rep(NA_character_, length(job_ids)),
          query_detail = rep(NA_character_, length(job_ids)),
          stringsAsFactors = FALSE
        ))
      }
      reasons <- ifelse(job_ids %in% c("101", "102", "105"), "DependencyNeverSatisfied", "Priority")
      data.frame(
        job_id = job_ids, scheduler = "slurm",
        scheduler_status = rep("QUEUED", length(job_ids)),
        scheduler_raw_status = rep("PENDING", length(job_ids)),
        scheduler_reason = reasons,
        query_detail = rep(NA_character_, length(job_ids)),
        stringsAsFactors = FALSE
      )
    },
    cancel_slurm_jobs = function(job_ids, query_timeout = 15L) {
      cancel_calls[[length(cancel_calls) + 1L]] <<- job_ids
      list(ok = TRUE, detail = "")
    },
    reconcile_tracked_jobs(db, dry_run = TRUE)
  )
  expect_length(cancel_calls, 0L)
  expect_identical(obs_dry$action[obs_dry$job_id == "101"], "CANCEL_IMPOSSIBLE_DEPENDENCY")
  expect_identical(obs_dry$action[obs_dry$job_id == "102"], "CANCEL_IMPOSSIBLE_DEPENDENCY")
  expect_identical(obs_dry$action[obs_dry$job_id == "103"], "UNCHANGED")
  expect_identical(obs_dry$action[obs_dry$job_id == "104"], "UNCHANGED")
  expect_identical(obs_dry$action[obs_dry$job_id == "105"], "REVIEW_STATUS_CONFLICT")
  expect_true(all(!obs_dry$applied))

  # 2. Applied reconciliation: 101 confirmed CANCELLED, 102 still awaiting confirmation (CANCELLATION_PENDING)
  # 103 (Priority), 104 (torque), and 105 (STATUS_CONFLICT) are never cancelled.
  query_round <- 0L
  obs_apply <- testthat::with_mocked_bindings(
    scheduler_job_status = function(job_ids, scheduler = "local", user = NULL) {
      if (identical(scheduler, "torque")) {
        return(data.frame(
          job_id = job_ids, scheduler = "torque",
          scheduler_status = rep("QUEUED", length(job_ids)),
          scheduler_raw_status = rep("Q", length(job_ids)),
          scheduler_reason = rep(NA_character_, length(job_ids)),
          query_detail = rep(NA_character_, length(job_ids)),
          stringsAsFactors = FALSE
        ))
      }
      query_round <<- query_round + 1L
      if (query_round == 1L) {
        reasons <- ifelse(job_ids %in% c("101", "102", "105"), "DependencyNeverSatisfied", "Priority")
        return(data.frame(
          job_id = job_ids, scheduler = "slurm",
          scheduler_status = rep("QUEUED", length(job_ids)),
          scheduler_raw_status = rep("PENDING", length(job_ids)),
          scheduler_reason = reasons,
          query_detail = rep(NA_character_, length(job_ids)),
          stringsAsFactors = FALSE
        ))
      }
      # Post-scancel confirmation check: 101 is CANCELLED, 102 is still QUEUED (accounting lag)
      st <- ifelse(job_ids == "101", "CANCELLED", "QUEUED")
      data.frame(
        job_id = job_ids, scheduler = "slurm",
        scheduler_status = st, scheduler_raw_status = st,
        scheduler_reason = rep(NA_character_, length(job_ids)),
        query_detail = rep(NA_character_, length(job_ids)),
        stringsAsFactors = FALSE
      )
    },
    cancel_slurm_jobs = function(job_ids, query_timeout = 15L) {
      cancel_calls[[length(cancel_calls) + 1L]] <<- sort(job_ids)
      list(ok = TRUE, detail = "")
    },
    reconcile_tracked_jobs(db, dry_run = FALSE)
  )

  expect_identical(cancel_calls, list(c("101", "102")))
  expect_true(obs_apply$applied[obs_apply$job_id == "101"])
  expect_identical(obs_apply$scheduler_status[obs_apply$job_id == "101"], "CANCELLED")
  expect_false(obs_apply$applied[obs_apply$job_id == "102"])
  expect_identical(obs_apply$action[obs_apply$job_id == "102"], "CANCELLATION_PENDING")

  con <- job_submission_connect(db)
  rows <- tryCatch(DBI::dbGetQuery(con, "SELECT job_id, status, scheduler_terminal_state, failure_category FROM job_tracking ORDER BY job_id"),
                   finally = DBI::dbDisconnect(con))
  r101 <- rows[rows$job_id == "101", ]
  r102 <- rows[rows$job_id == "102", ]
  expect_identical(r101$status, "FAILED_BY_EXT")
  expect_identical(r101$scheduler_terminal_state, "CANCELLED")
  expect_identical(r101$failure_category, "DEPENDENCY")
  # 102 stays QUEUED until Slurm confirms termination (duplicate-submission protection)
  expect_identical(r102$status, "QUEUED")
  expect_true(is.na(r102$scheduler_terminal_state))

  # 3. Second reconciliation after accounting catches up confirms 102 without calling scancel again;
  # 101 is already terminal so it is not queried or modified again.
  cancel_calls2 <- list()
  queried_ids <- character()
  obs_second <- testthat::with_mocked_bindings(
    scheduler_job_status = function(job_ids, scheduler = "local", user = NULL) {
      queried_ids <<- c(queried_ids, job_ids)
      st <- ifelse(job_ids == "102", "CANCELLED", "QUEUED")
      data.frame(
        job_id = job_ids, scheduler = scheduler,
        scheduler_status = st, scheduler_raw_status = st,
        scheduler_reason = rep(NA_character_, length(job_ids)),
        query_detail = rep(NA_character_, length(job_ids)),
        stringsAsFactors = FALSE
      )
    },
    cancel_slurm_jobs = function(job_ids, query_timeout = 15L) {
      cancel_calls2[[length(cancel_calls2) + 1L]] <<- job_ids
      list(ok = TRUE, detail = "")
    },
    reconcile_tracked_jobs(db, dry_run = FALSE)
  )
  expect_false("101" %in% queried_ids)
  expect_length(cancel_calls2, 0L)
  expect_true(obs_second$applied[obs_second$job_id == "102"])

  # 4. cancel_slurm_jobs rejects malformed job IDs safely
  bad_cancel <- cancel_slurm_jobs(c("123; rm -rf /"))
  expect_false(bad_cancel$ok)
  expect_true(grepl("non-Slurm", bad_cancel$detail))

  # 5. Reconciled FAILED_BY_EXT job is eligible for retry_request_from_jobs(include_blocked = TRUE)
  con2 <- job_submission_connect(db)
  all_rows <- tryCatch(DBI::dbGetQuery(con2, "SELECT * FROM job_tracking"), finally = DBI::dbDisconnect(con2))
  req_blocked <- retry_request_from_jobs(all_rows, include_blocked = TRUE)
  expect_true(all(c("fmriprep", "aroma") %in% req_blocked$steps))
  expect_true("01" %in% req_blocked$subject_filter)
})

test_that("preflight and inspect_project surface IMPOSSIBLE_DEPENDENCY and unblock after confirmed cancellation", {
  root <- tempfile("preflight_dep_")
  dir.create(root, recursive = TRUE)
  on.exit(unlink(root, recursive = TRUE, force = TRUE), add = TRUE)
  db <- file.path(root, "jobs.sqlite")
  log_dir <- file.path(root, "logs")
  dir.create(log_dir, recursive = TRUE)
  create_tracking_db(db)
  ensure_tracking_db_schema(db)

  con <- job_submission_connect(db)
  DBI::dbExecute(con, paste(
    "INSERT INTO job_tracking (job_id, contract_id, unit_key, stage, sub_id, job_role,",
    "scheduler, status, sequence_id, time_submitted) VALUES",
    "('501', 'c-501', 'aroma:01', 'aroma', '01', 'subject', 'slurm', 'QUEUED', 'run-1', '2026-01-01 00:00:00')"
  ))
  DBI::dbDisconnect(con)

  scfg <- structure(list(
    metadata = list(
      project_name = "dep_proj",
      project_directory = root,
      log_directory = log_dir,
      sqlite_db = db
    ),
    compute_environment = list(scheduler = "slurm")
  ), class = c("bg_project_cfg", "list"))

  execution <- structure(list(
    steps = "aroma",
    step_flags = c(aroma = TRUE),
    subjects = data.frame(sub_id = "01", ses_id = NA_character_, stringsAsFactors = FALSE),
    work_units = data.frame(stage = "aroma", stream = NA_character_, sub_id = "01", ses_id = NA_character_, stringsAsFactors = FALSE),
    scope_deferred = FALSE
  ), class = c("bg_project_execution", "list"))

  # 1. inspect_project(refresh = TRUE) flags IMPOSSIBLE_DEPENDENCY, increments n_active_attention,
  # and diagnosis_active_issues includes it
  insp <- testthat::with_mocked_bindings(
    scheduler_job_status = function(job_ids, scheduler = "local", user = NULL) {
      data.frame(
        job_id = job_ids, scheduler = "slurm",
        scheduler_status = rep("QUEUED", length(job_ids)),
        scheduler_raw_status = rep("PENDING", length(job_ids)),
        scheduler_reason = rep("DependencyNeverSatisfied", length(job_ids)),
        query_detail = rep("Pending reason: DependencyNeverSatisfied.", length(job_ids)),
        stringsAsFactors = FALSE
      )
    },
    inspect_project(scfg, refresh = TRUE)
  )
  expect_identical(insp$active$health[[1L]], "IMPOSSIBLE_DEPENDENCY")
  expect_true(insp$active$stale[[1L]])
  expect_identical(insp$overview$n_active_attention, 1L)
  expect_identical(nrow(diagnosis_active_issues(insp)), 1L)

  # 2. Live prepare_project_submission STILL blocks with CANCELLATION_PENDING if Slurm
  # has not confirmed terminal cancellation yet (preventing duplicate submissions)
  expect_error(
    testthat::with_mocked_bindings(
      scheduler_job_status = function(job_ids, scheduler = "local", user = NULL) {
        data.frame(
          job_id = job_ids, scheduler = "slurm",
          scheduler_status = rep("QUEUED", length(job_ids)),
          scheduler_raw_status = rep("PENDING", length(job_ids)),
          scheduler_reason = rep("DependencyNeverSatisfied", length(job_ids)),
          query_detail = rep("Pending reason: DependencyNeverSatisfied.", length(job_ids)),
          stringsAsFactors = FALSE
        )
      },
      cancel_slurm_jobs = function(job_ids, query_timeout = 15L) list(ok = TRUE, detail = ""),
      prepare_project_submission(scfg, execution, dry_run = FALSE)
    ),
    class = "bg_submission_preflight_error"
  )

  # 3. Live prepare_project_submission auto-cancels confirmed DependencyNeverSatisfied and clears blockers
  q_n <- 0L
  preflight_res <- testthat::with_mocked_bindings(
    scheduler_job_status = function(job_ids, scheduler = "local", user = NULL) {
      q_n <<- q_n + 1L
      if (q_n == 1L) {
        return(data.frame(
          job_id = job_ids, scheduler = "slurm",
          scheduler_status = rep("QUEUED", length(job_ids)),
          scheduler_raw_status = rep("PENDING", length(job_ids)),
          scheduler_reason = rep("DependencyNeverSatisfied", length(job_ids)),
          query_detail = rep("Pending reason: DependencyNeverSatisfied.", length(job_ids)),
          stringsAsFactors = FALSE
        ))
      }
      data.frame(
        job_id = job_ids, scheduler = "slurm",
        scheduler_status = rep("CANCELLED", length(job_ids)),
        scheduler_raw_status = rep("CANCELLED", length(job_ids)),
        scheduler_reason = rep(NA_character_, length(job_ids)),
        query_detail = rep(NA_character_, length(job_ids)),
        stringsAsFactors = FALSE
      )
    },
    cancel_slurm_jobs = function(job_ids, query_timeout = 15L) list(ok = TRUE, detail = ""),
    prepare_project_submission(scfg, execution, dry_run = FALSE)
  )
  expect_identical(nrow(preflight_res$blockers), 0L)
  expect_identical(nrow(preflight_res$repairs), 1L)
  expect_identical(preflight_res$repairs$job_id[[1L]], "501")
})
