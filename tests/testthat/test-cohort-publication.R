test_that("publication preserves sessions, freezes readers and quarantines failed conversions", {
  skip_on_os("windows")  # The publisher requires POSIX fcntl locks.
  skip_if(Sys.which("python3") == "")
  base <- withr::local_tempdir()
  root <- file.path(base, "bids")
  dir.create(root)
  for (dir in c("sub-A/ses-old", "sub-B", "sub-C")) {
    dir.create(file.path(root, dir), recursive = TRUE)
    writeLines("old", file.path(root, dir, "old.nii"))
  }
  writeLines(c("participant_id\tage", "sub-B\t23"), file.path(root, "participants.tsv"))
  tool <- system.file("bids_generation.py", package = "BrainGnomes")
  units <- list()
  for (session in c("one", "two")) {
    stage <- file.path(base, paste0("stage-", session))
    unit <- file.path(stage, "dataset", "sub-A", paste0("ses-", session))
    dir.create(unit, recursive = TRUE)
    writeLines("new", file.path(unit, "test.nii"))
    writeLines(c("participant_id\tage", "sub-A\t30"), file.path(stage, "dataset", "participants.tsv"))
    expect_equal(system2("python3", c(tool, "ready", stage, "A", session, session)), 0)
    units[[length(units) + 1L]] <- list(sub_id = "A", ses_id = session,
      stage = stage, route = "conversion", successful = TRUE, attempt = session,
      marker = file.path(base, paste0(session, "_complete")))
  }
  units <- c(units, list(list(sub_id = "B", route = "existing"), list(sub_id = "C", route = "conversion")))
  input <- file.path(base, "plan.json")
  plan <- list(generation = "test-run", root = root, overwrite = FALSE, units = units)
  jsonlite::write_json(plan, input, auto_unbox = TRUE)
  expect_equal(system2("python3", c(tool, "publish", input)), 0)
  report <- jsonlite::read_json(file.path(base, "publication.json"), simplifyVector = TRUE)
  expect_setequal(report$eligible, c("A", "B"))
  expect_named(report$rejected, "C")
  expect_setequal(list.dirs(file.path(root, "sub-A"), full.names = FALSE, recursive = FALSE),
    c("ses-old", "ses-one", "ses-two"))
  expect_setequal(readLines(file.path(root, "participants.tsv")), c("participant_id\tage", "sub-A\t30", "sub-B\t23"))
  expect_true(file.exists(file.path(base, c("one_complete", "two_complete"))) |> all())
  expect_false(is.na(parse_complete_time(file.path(base, "one_complete"))))
  # Generation views use same-filesystem hard links (zero byte copies) and omit
  # .heudiconv caches; completed swap backups are reclaimed once durable.
  same_inode <- function(a, b) {
    out <- system2("python3", c(
      "-c", shQuote("import os, sys; sa, sb = os.stat(sys.argv[1]), os.stat(sys.argv[2]); print(int(sa.st_dev == sb.st_dev and sa.st_ino == sb.st_ino))"),
      shQuote(a), shQuote(b)
    ), stdout = TRUE)
    identical(trimws(paste(out, collapse = "")), "1")
  }
  expect_true(same_inode(file.path(root, "sub-B", "old.nii"), file.path(report$dataset, "sub-B", "old.nii")))
  expect_true(same_inode(file.path(root, "sub-A", "ses-one", "test.nii"), file.path(report$dataset, "sub-A", "ses-one", "test.nii")))
  expect_false(dir.exists(file.path(report$work, "backup")))
  # Cooperating replacement (unlink + replace, as used by publishers) leaves the
  # frozen generation view untouched while sharing inodes for unchanged files.
  replacement_tmp <- file.path(root, "sub-B", ".old.nii.tmp")
  writeLines("later writer", replacement_tmp)
  expect_true(file.rename(replacement_tmp, file.path(root, "sub-B", "old.nii")))
  expect_identical(readLines(file.path(report$dataset, "sub-B", "old.nii")), "old")
  expect_equal(system2("python3", c(tool, "publish", input)), 0)
  expect_identical(jsonlite::read_json(file.path(base, "publication.json"))$work, report$work)

  # Simulate SIGKILL between the old participant rename and its replacement.
  journal <- file.path(dirname(root), ".bids.braingnomes", "publication.json")
  file.copy(file.path(report$work, "published.json"), journal)
  file.rename(file.path(root, "sub-A"), file.path(report$work, "publish", "sub-A"))
  expect_false(dir.exists(file.path(root, "sub-A")))
  expect_equal(system2("python3", c(tool, "publish", input)), 0)
  expect_true(file.exists(file.path(root, "sub-A", "ses-one", "test.nii")))
  expect_false(file.exists(journal))

  # Legacy HeuDiConv can update both participant data and shared metadata
  # in place. Its exclusive lock must isolate the old view and reusable stage.
  helper <- system.file("shell_functions", package = "BrainGnomes")
  lock <- 'source "$1"; pkg_dir=$(dirname "$1"); bg_bids_lock "$2" exclusive'
  expect_equal(system2("bash", shQuote(c("-c", lock, "test", helper, root))), 0)
  expect_false(file.exists(file.path(dirname(journal), "linked-files")))
  converted <- file.path("sub-A", "ses-one", "test.nii")
  writeLines("legacy", file.path(root, converted))
  expect_identical(readLines(file.path(report$dataset, converted)), "new")
  expect_identical(readLines(file.path(units[[1]]$stage, "dataset", converted)), "new")

  # A conflicting shared file must fail before the canonical tree is touched.
  writeLines(c("participant_id\tage", "sub-A\t44"), file.path(root, "participants.tsv"))
  expect_true("sub-A\t30" %in% readLines(file.path(report$dataset, "participants.tsv")))
  writeLines("new", file.path(root, converted))
  plan$generation <- "next-run"
  jsonlite::write_json(plan, input, auto_unbox = TRUE)
  failure <- suppressWarnings(system2("python3", c(tool, "publish", input), stderr = TRUE, stdout = TRUE))
  expect_match(paste(failure, collapse = "\n"), "Conflicting participants.tsv")
  expect_false(file.exists(journal))
  expect_identical(readLines(file.path(root, "participants.tsv"))[2L], "sub-A\t44")
})

test_that("failed generation validation releases no consumers", {
  run <- withr::local_tempdir()
  plan <- list(scfg = list(metadata = list()), generation = "run1", run = run)
  write_json_atomic(list(generation = "run1", eligible = "A", dataset = run), file.path(run, "publication.json"))
  launches <- 0L
  local_mocked_bindings(submit_subjects = function(...) launches <<- launches + 1L)
  expect_error(run_generation_controller(plan, "bids_release"), "did not authorize")
  writeLines("old-run", file.path(run, "bids-validated"))
  expect_error(run_generation_controller(plan, "bids_release"), "did not authorize")
  writeLines("run1", file.path(run, "bids-validated"))
  local_mocked_bindings(generation_allocation = function(...) "validator",
    get_tracked_job_status = function(...) data.frame(status = "FAILED"))
  expect_error(run_generation_controller(plan, "bids_release"), "did not complete successfully")
  expect_identical(launches, 0L)
})

test_that("cohort graph freezes exact conversions and retains BIDS-only and completed subjects", {
  root <- withr::local_tempdir()
  dir.create(file.path(root, "bids"))
  scfg <- structure(list(metadata = list(bids_directory = file.path(root, "bids"),
    log_directory = root), bids_conversion = list(enable = TRUE)), class = "bg_project_cfg")
  subjects <- data.frame(sub_id = c("raw", "done", "bids"), ses_id = NA_character_,
    dicom_sub_dir = c(root, root, NA), dicom_ses_dir = NA_character_,
    bids_sub_dir = c(NA, root, root), bids_ses_dir = NA_character_)
  dir.create(file.path(root, "bids", "sub-done"))
  dir.create(file.path(root, "sub-done"))
  file.create(file.path(root, "sub-done", ".bids_conversion_sub-done_complete"))
  captured <- NULL
  local_mocked_bindings(process_subject = function(...) structure("100", contract_id = "exact-uuid"),
    submit_generation_controller = function(plan, phase, parents) {
      captured <<- list(plan = plan, phase = phase, parents = parents)
      "publisher"
    })
  submit_subjects(scfg, c(bids_conversion = TRUE, fmriprep = TRUE), resolved_subjects = subjects,
    sequence_id = "run-one", preflight_checked = TRUE)
  expect_identical(captured$parents, "100")
  expect_identical(captured$phase, "bids_publication")
  expect_identical(captured$plan$units[[1]]$attempt, "exact-uuid")
  expect_identical(vapply(captured$plan$units, "[[", "", "route"), c("conversion", "existing", "existing"))
  # Re-entering the deferred submitter must use its previous exact attempts.
  local_mocked_bindings(process_subject = function(...) stop("Duplicate conversion"))
  submit_subjects(scfg, c(bids_conversion = TRUE, fmriprep = TRUE), resolved_subjects = subjects,
    sequence_id = "run-one", preflight_checked = TRUE)
  expect_identical(captured$parents, "100")
})

test_that("a competing publisher recovers a killed swap and retains both reader views", {
  skip_on_os("windows")
  skip_if(Sys.which("python3") == "")
  helper <- system.file("bids_generation.py", package = "BrainGnomes")
  fixture <- test_path("fixtures", "bids-generation-overlap.py")
  expect_equal(system2("python3", shQuote(c(fixture, helper))), 0L)
})

test_that("publication merges sessions.tsv, replaces ses- caches, quarantines per-subject defects and reuses unpublished stages", {
  skip_on_os("windows")  # The publisher requires POSIX fcntl locks.
  skip_if(Sys.which("python3") == "")
  base <- withr::local_tempdir()
  root <- file.path(base, "bids")
  dir.create(file.path(root, "sub-A", "ses-old"), recursive = TRUE)
  writeLines("old", file.path(root, "sub-A", "ses-old", "old.nii"))
  writeLines(c("session_id\tnotes", "ses-old\tbaseline"), file.path(root, "sub-A", "sub-A_sessions.tsv"))
  dir.create(file.path(root, ".heudiconv", "A", "ses-one", "info"), recursive = TRUE)
  writeLines("old-cache", file.path(root, ".heudiconv", "A", "ses-one", "info", "dicominfo.tsv"))
  writeLines(c("participant_id\tage", "sub-A\t29"), file.path(root, "participants.tsv"))
  tool <- system.file("bids_generation.py", package = "BrainGnomes")

  # Multi-session participant with concurrent sub-A_sessions.tsv and ses- HeuDiConv caches,
  # plus a second participant whose conversion emits an unselected session (must be quarantined alone).
  units <- list()
  for (session in c("one", "two")) {
    stage <- file.path(base, paste0("stage-", session))
    unit <- file.path(stage, "dataset", "sub-A", paste0("ses-", session))
    dir.create(unit, recursive = TRUE)
    writeLines("new", file.path(unit, "test.nii"))
    writeLines(c("session_id\tnotes", paste0("ses-", session, "\tvisit-", session)),
      file.path(stage, "dataset", "sub-A", "sub-A_sessions.tsv"))
    cache <- file.path(stage, "dataset", ".heudiconv", "A", paste0("ses-", session), "info")
    dir.create(cache, recursive = TRUE)
    writeLines(paste0("new-cache-", session), file.path(cache, "dicominfo.tsv"))
    writeLines(c("participant_id\tage", "sub-A\t30"), file.path(stage, "dataset", "participants.tsv"))
    expect_equal(system2("python3", c(tool, "ready", stage, "A", session, session)), 0)
    units[[length(units) + 1L]] <- list(sub_id = "A", ses_id = session,
      stage = stage, route = "conversion", successful = TRUE, attempt = session,
      marker = file.path(base, "logs", "sub-A", paste0(session, "_complete")))
  }
  bad_stage <- file.path(base, "stage-bad")
  dir.create(file.path(bad_stage, "dataset", "sub-B", "ses-one"), recursive = TRUE)
  dir.create(file.path(bad_stage, "dataset", "sub-B", "ses-unexpected"), recursive = TRUE)
  writeLines("bad", file.path(bad_stage, "dataset", "sub-B", "ses-one", "test.nii"))
  expect_equal(system2("python3", c(tool, "ready", bad_stage, "B", "one", "bad")), 0)
  units[[length(units) + 1L]] <- list(sub_id = "B", ses_id = "one",
    stage = bad_stage, route = "conversion", successful = TRUE, attempt = "bad",
    marker = file.path(base, "logs", "sub-B", "bad_complete"))

  input <- file.path(base, "plan.json")
  plan <- list(generation = "multi-ses", root = root, overwrite = TRUE, units = units)
  jsonlite::write_json(plan, input, auto_unbox = TRUE)
  expect_equal(system2("python3", c(tool, "publish", input)), 0)
  report <- jsonlite::read_json(file.path(base, "publication.json"), simplifyVector = TRUE)
  expect_identical(report$eligible, "A")
  expect_named(report$rejected, "B")
  expect_match(report$rejected[["B"]], "unselected session")
  expect_setequal(readLines(file.path(root, "sub-A", "sub-A_sessions.tsv")),
    c("session_id\tnotes", "ses-old\tbaseline", "ses-one\tvisit-one", "ses-two\tvisit-two"))
  expect_identical(readLines(file.path(root, ".heudiconv", "A", "ses-one", "info", "dicominfo.tsv")), "new-cache-one")
  expect_setequal(readLines(file.path(root, "participants.tsv")), c("participant_id\tage", "sub-A\t30"))
  expect_true(file.exists(file.path(base, "logs", "sub-A", "one_complete")))
  expect_false(dir.exists(file.path(report$dataset, ".heudiconv")))
  expect_false(dir.exists(file.path(report$work, "backup")))

  # Staged conversion reuse must work immediately after ready(), before publish() ever runs.
  raw <- file.path(base, "raw")
  dir.create(raw)
  writeLines("dicom", file.path(raw, "slice.dcm"))
  heuristic <- file.path(base, "heuristic.py")
  container <- file.path(base, "heudiconv.sif")
  writeLines("h", heuristic)
  writeLines("c", container)
  withr::local_envvar(loc_sub_dicoms = raw, heudiconv_heuristic = heuristic,
    heudiconv_container = container, reuse_conversion = "1", heudiconv_clear_cache = "0")
  first <- file.path(base, "unpublished-first")
  dir.create(file.path(first, "dataset"), recursive = TRUE)
  expect_silent(check_cohort_python_runtime())
  expect_equal(system2("python3", c(tool, "prepare", first, root, "A", "one")), 0)
  expect_true(file.exists(file.path(first, "dataset", ".heudiconv", "A", "ses-one", "info", "dicominfo.tsv")))
  dir.create(file.path(first, "dataset", "sub-A", "ses-one"), recursive = TRUE)
  writeLines("nii", file.path(first, "dataset", "sub-A", "ses-one", "img.nii"))
  expect_equal(system2("python3", c(tool, "ready", first, "A", "one", "att-1")), 0)
  second <- file.path(base, "unpublished-second")
  dir.create(file.path(second, "dataset"), recursive = TRUE)
  expect_equal(system2("python3", c(tool, "prepare", second, root, "A", "one")), 0)
  expect_true(file.exists(file.path(second, "reused.json")))
  reused_same_inode <- system2("python3", c(
    "-c", shQuote("import os, sys; sa, sb = os.stat(sys.argv[1]), os.stat(sys.argv[2]); print(int(sa.st_dev == sb.st_dev and sa.st_ino == sb.st_ino))"),
    shQuote(file.path(first, "dataset", "sub-A", "ses-one", "img.nii")),
    shQuote(file.path(second, "dataset", "sub-A", "ses-one", "img.nii"))
  ), stdout = TRUE)
  expect_identical(trimws(paste(reused_same_inode, collapse = "")), "1")
})

test_that("generation controller records scheduler metadata and batches pending conversion reconciliation", {
  root <- withr::local_tempdir()
  db <- file.path(root, "tracking.sqlite")
  create_tracking_db(db)
  run_dir <- file.path(root, "runs", "gen1")
  dir.create(run_dir, recursive = TRUE)
  scfg <- structure(list(
    metadata = list(bids_directory = root, log_directory = root, sqlite_db = db),
    compute_environment = list(scheduler = "slurm")
  ), class = "bg_project_cfg")
  plan <- list(scfg = scfg, generation = "gen1", run = run_dir, path = file.path(run_dir, "plan.rds"))
  captured <- NULL
  local_mocked_bindings(cluster_job_submit = function(..., tracking_args = NULL) {
    captured <<- tracking_args
    "700"
  })
  expect_identical(submit_generation_controller(plan, "bids_publication", c("10", "11")), "700")
  expect_identical(captured$scheduler, "slurm")
  expect_identical(captured$n_nodes, 1L)
  expect_identical(captured$n_cpus, 1)
  expect_identical(captured$mem_total, 4)

  # Verify run_generation_controller batches reconciliation of pending conversions into one call.
  reconcile_calls <- list()
  for (idx in 1:2) {
    tr <- list(sequence_id = "gen1", stage = "bids_conversion", sub_id = paste0("0", idx),
      unit_key = paste0("subject::0", idx, "::::bids_conversion::"), job_role = "subject",
      scheduler = "slurm", attempt = 1L)
    c_obj <- allocate_job_contract(db, tr)
    m <- write_job_manifest(c_obj, "true", "sbatch", "/fake/sbatch", "", character(), FALSE, NULL, "afterok", "cmd", tr)
    tr$job_manifest_path <- m$path
    tr$job_manifest_checksum <- m$checksum
    register_job_submission(db, c_obj, tr)
    bind_job_submission(db, c_obj$contract_id, as.character(800L + idx))
    plan$units[[idx]] <- list(sub_id = tr$sub_id, ses_id = NULL, attempt = c_obj$contract_id, route = "conversion")
  }
  plan$root <- root
  plan$stage <- file.path(root, "stage")
  local_mocked_bindings(
    reconcile_tracked_jobs = function(sqlite_db, ..., jobs = NULL) {
      reconcile_calls[[length(reconcile_calls) + 1L]] <<- jobs
      data.frame()
    }
  )
  local_mocked_bindings(system2 = function(...) 1L, .package = "base")
  expect_error(run_generation_controller(plan, "bids_publication"), "BIDS publication failed")
  expect_length(reconcile_calls, 1L)
  expect_equal(nrow(reconcile_calls[[1L]]), 2L)
})

test_that("debug mode works end-to-end with staged conversions without mutating BIDS or authorizing real runs", {
  skip_on_os("windows")
  skip_if(Sys.which("bash") == "")
  root <- withr::local_tempdir()
  bids_dir <- file.path(root, "bids")
  dicom_dir <- file.path(root, "dicoms", "sub-01")
  stage_dir <- file.path(root, "stage")
  run_dir <- file.path(root, "runs", "dbg1")
  dir.create(bids_dir, recursive = TRUE)
  dir.create(dicom_dir, recursive = TRUE)
  dir.create(stage_dir, recursive = TRUE)
  dir.create(run_dir, recursive = TRUE)
  container <- file.path(root, "heudiconv.sif")
  heuristic <- file.path(root, "heuristic.py")
  validator <- file.path(root, "bids-validator")
  writeLines("img", container)
  writeLines("# heuristic", heuristic)
  writeLines(c("#!/bin/sh", "exit 0"), validator)
  Sys.chmod(validator, "0755")

  pkg_dir <- system.file(package = "BrainGnomes")
  if (dir.exists(file.path(pkg_dir, "inst"))) pkg_dir <- file.path(pkg_dir, "inst")
  conv_script <- file.path(pkg_dir, "hpc_scripts", "bids_conversion_subject.sbatch")
  val_script <- file.path(pkg_dir, "hpc_scripts", "bids_validation.sbatch")

  # Debug cohort conversion skips prepare/ready, produces no ready.json, and exits 0.
  conv_env <- c(
    paste0("pkg_dir=", pkg_dir),
    paste0("heudiconv_container=", container),
    paste0("loc_sub_dicoms=", dicom_dir),
    paste0("loc_bids_root=", bids_dir),
    paste0("heudiconv_heuristic=", heuristic),
    "sub_id=01",
    paste0("complete_file=", file.path(root, "complete")),
    paste0("stdout_log=", file.path(root, "conv-%j.out")),
    paste0("stderr_log=", file.path(root, "conv-%j.err")),
    paste0("conversion_stage=", stage_dir),
    "BG_ATTEMPT_ID=att-dbg",
    "BG_EXECUTION=exec-dbg",
    "SLURM_JOB_ID=101",
    "SLURM_MEM_PER_NODE=4096",
    "SLURM_JOB_CPUS_PER_NODE=1",
    "debug_pipeline=1",
    "sqlite_db=",
    paste0("BG_FALLBACK_DIR=", run_dir)
  )
  conv_res <- system2("bash", shQuote(conv_script), env = conv_env, stdout = TRUE, stderr = TRUE)
  expect_true(is.null(attr(conv_res, "status")) || identical(attr(conv_res, "status"), 0L))
  expect_false(file.exists(file.path(stage_dir, "att-dbg", "exec-dbg", "ready.json")))
  expect_length(list.files(bids_dir, all.files = TRUE, no.. = TRUE), 0L)

  # A legacy debug job also runs lock-free. Leave caches and markers alone.
  cache <- file.path(bids_dir, ".heudiconv", "01")
  dir.create(cache, recursive = TRUE)
  writeLines("cached", file.path(cache, "info"))
  legacy_env <- c(conv_env[!startsWith(conv_env, "conversion_stage=")], "heudiconv_clear_cache=1")
  for (suffix in c("sbatch", "pbs")) {
    script <- file.path(pkg_dir, "hpc_scripts", paste0("bids_conversion_subject.", suffix))
    result <- system2("bash", shQuote(script), stdout = TRUE, stderr = TRUE,
      env = c(legacy_env, "PBS_JOBID=101.pbs", paste0("PBS_O_WORKDIR=", root)))
    expect_null(attr(result, "status"))
    expect_true(file.exists(file.path(cache, "info")))
    expect_false(dir.exists(file.path(bids_dir, "sub-01")))
  }

  # Debug gated bids_validation exits 0 without writing generation_evidence.
  evidence <- file.path(run_dir, "bids-validated")
  val_env <- c(
    paste0("pkg_dir=", pkg_dir),
    paste0("bids_validator=", validator),
    paste0("bids_dir=", bids_dir),
    paste0("stdout_log=", file.path(root, "val-%j.out")),
    paste0("stderr_log=", file.path(root, "val-%j.err")),
    paste0("generation_evidence=", evidence),
    "generation_id=dbg1",
    "SLURM_JOB_ID=102",
    "debug_pipeline=1",
    "sqlite_db=",
    paste0("BG_FALLBACK_DIR=", run_dir)
  )
  val_res <- system2("bash", shQuote(val_script), env = val_env, stdout = TRUE, stderr = TRUE)
  expect_true(is.null(attr(val_res, "status")) || identical(attr(val_res, "status"), 0L))
  expect_false(file.exists(evidence))

  # Debug controller writes debug publication.json, releases debug consumers,
  # and cannot authorize a non-debug release.
  scfg <- structure(list(
    debug = TRUE,
    metadata = list(bids_directory = bids_dir, log_directory = root, sqlite_db = file.path(root, "db.sqlite")),
    compute_environment = list(scheduler = "slurm", bids_validator = validator)
  ), class = "bg_project_cfg")
  subjects <- data.frame(
    sub_id = "01", ses_id = NA_character_,
    dicom_sub_dir = dicom_dir, dicom_ses_dir = NA_character_,
    bids_sub_dir = file.path(bids_dir, "sub-01"), bids_ses_dir = NA_character_,
    stringsAsFactors = FALSE
  )
  plan <- list(
    scfg = scfg, subjects = subjects, steps = c(bids_conversion = TRUE, fmriprep = TRUE),
    generation = "dbg1", run = run_dir, root = bids_dir,
    parent_ids = NULL, postprocess_streams = NULL, extract_streams = NULL
  )
  val_submitted <- FALSE
  rel_submitted <- FALSE
  local_mocked_bindings(
    generation_allocation = function(...) NULL,
    run_bids_validation = function(...) { val_submitted <<- TRUE; "201" },
    submit_generation_controller = function(plan, phase, parents) { rel_submitted <<- identical(phase, "bids_release"); "202" }
  )
  expect_message(run_generation_controller(plan, "bids_publication"), "debug mode")
  expect_true(val_submitted)
  expect_true(rel_submitted)
  pub <- jsonlite::read_json(file.path(run_dir, "publication.json"), simplifyVector = TRUE)
  expect_true(isTRUE(pub$debug))

  released_debug <- NULL
  local_mocked_bindings(
    generation_allocation = function(...) "201",
    get_tracked_job_status = function(...) data.frame(status = "COMPLETED", stringsAsFactors = FALSE),
    submit_subjects = function(scfg, ...) { released_debug <<- isTRUE(scfg$debug); invisible(NULL) }
  )
  run_generation_controller(plan, "bids_release")
  expect_true(released_debug)

  real_plan <- plan
  real_plan$scfg$debug <- FALSE
  expect_error(run_generation_controller(real_plan, "bids_release"), "Debug publication cannot authorize non-debug")
})

test_that("cohort stages integrate with resources, preview, inspect_project, and Python preflight", {
  root <- withr::local_tempdir()
  bids_dir <- file.path(root, "bids")
  log_dir <- file.path(root, "logs")
  dicom_dir <- file.path(root, "dicoms")
  dir.create(bids_dir)
  dir.create(log_dir)
  dir.create(dicom_dir)
  scfg <- structure(list(
    metadata = list(
      bids_directory = bids_dir, log_directory = log_dir, dicom_directory = dicom_dir,
      fmriprep_directory = file.path(root, "fmriprep"),
      templateflow_home = file.path(root, "tf")
    ),
    compute_environment = list(scheduler = "slurm"),
    bids_conversion = list(enable = TRUE, ncores = 1, memgb = 8, nhours = 1),
    bids_validation = list(memgb = 6),
    fmriprep = list(enable = TRUE, ncores = 4, memgb = 16, nhours = 6)
  ), class = "bg_project_cfg")

  expect_equal(stage_resource(scfg, "bids_publication"), c(ncores = 1, memgb = 4, nhours = 2))
  expect_equal(stage_resource(scfg, "bids_validation"), c(ncores = 1, memgb = 6, nhours = 2))
  expect_equal(stage_resource(scfg, "bids_release"), c(ncores = 1, memgb = 4, nhours = 2))

  execution <- structure(list(
    steps = c("bids_conversion", "fmriprep"),
    step_flags = c(bids_conversion = TRUE, fmriprep = TRUE),
    postprocess_streams = character(),
    extract_streams = character(),
    subjects = data.frame(
      sub_id = "01", ses_id = NA_character_,
      dicom_sub_dir = file.path(dicom_dir, "sub-01"), dicom_ses_dir = NA_character_,
      bids_sub_dir = file.path(bids_dir, "sub-01"), bids_ses_dir = NA_character_,
      stringsAsFactors = FALSE
    ),
    work_units = NULL,
    scope_deferred = FALSE,
    force = FALSE
  ), class = "bg_project_execution")
  jobs <- build_project_jobs(scfg, execution)
  preview <- build_project_preview(scfg, execution, jobs)
  pub_row <- preview$work[preview$work$stage == "bids_publication", , drop = FALSE]
  val_row <- preview$work[preview$work$stage == "bids_validation", , drop = FALSE]
  rel_row <- preview$work[preview$work$stage == "bids_release", , drop = FALSE]
  expect_identical(pub_row$input_directory, bids_dir)
  expect_identical(pub_row$output_root, bids_dir)
  expect_equal(pub_row$memgb, 4)
  expect_identical(val_row$input_directory, bids_dir)
  expect_identical(val_row$output_root, log_dir)
  expect_equal(val_row$memgb, 6)
  expect_identical(rel_row$input_directory, bids_dir)
  expect_identical(rel_row$output_root, log_dir)
  expect_equal(rel_row$nhours, 2)

  expect_identical(unname(.job_stage(c("bids_publication_gen1", "bids_release_gen1"))),
                   c("bids_publication", "bids_release"))
  expect_identical(.job_role(c("bids_publication_gen1", "bids_release_gen1"), c(NA_character_, NA_character_)),
                   c("controller", "controller"))

  # Preflight Python >= 3.9 checks (both direct helper and validate_project_config)
  local_mocked_bindings(Sys.which = function(x) setNames("", x), .package = "base")
  expect_error(check_cohort_python_runtime("3.9"), "requires python3")
  val_missing <- validate_project_config(scfg, quiet = TRUE, steps = execution$steps)
  expect_false(val_missing$valid)
  expect_true(any(grepl("requires python3", val_missing$issues$message, fixed = TRUE)))

  local_mocked_bindings(
    Sys.which = function(x) setNames("/usr/bin/python3", x),
    system2 = function(...) "3.8.18",
    .package = "base"
  )
  expect_error(check_cohort_python_runtime("3.9"), "found 3.8.18")

  local_mocked_bindings(
    Sys.which = function(x) setNames("/usr/bin/python3", x),
    system2 = function(...) "3.11.4",
    .package = "base"
  )
  expect_identical(check_cohort_python_runtime("3.9"), "3.11.4")
})

test_that("a broken stage or unselected metadata cannot affect another participant", {
  skip_on_os("windows")  # The publisher requires POSIX fcntl locks.
  skip_if(Sys.which("python3") == "")
  base <- withr::local_tempdir()
  root <- file.path(base, "bids")
  dir.create(root)
  tool <- system.file("bids_generation.py", package = "BrainGnomes")
  # Keep an older cache alias for the selected session and an unrelated session.
  for (name in c("one", "ses-old")) {
    dir.create(file.path(root, ".heudiconv", "A", name), recursive = TRUE)
  }
  units <- lapply(c("A", "B", "C", "D", "E"), function(subject) {
    stage <- file.path(base, subject)
    tree <- file.path(stage, "dataset")
    participant <- file.path(tree, paste0("sub-", subject))
    dir.create(file.path(participant, "ses-one"), recursive = TRUE)
    writeLines("image", file.path(participant, "ses-one", "image.nii"))
    if (subject == "A") dir.create(file.path(tree, ".heudiconv", "A", "ses-one"), recursive = TRUE)
    if (subject == "B") dir.create(file.path(tree, ".heudiconv", "A", "ses-old"), recursive = TRUE)
    if (subject == "C") writeLines(c("participant_id", "sub-A"), file.path(tree, "participants.tsv"))
    expect_equal(system2("python3", shQuote(c(tool, "ready", stage, subject, "one", subject))), 0L)
    if (subject == "D") writeLines("{}", file.path(stage, "ready.json"))
    list(sub_id = subject, ses_id = "one", stage = stage, attempt = subject,
      execution = if (subject == "E") "another-restart" else subject,
      marker = file.path(base, paste0(subject, "_complete")), successful = TRUE, route = "conversion")
  })
  input <- file.path(base, "publish.json")
  jsonlite::write_json(list(root = root, generation = "scoped", units = units, overwrite = TRUE),
    input, auto_unbox = TRUE)
  expect_equal(system2("python3", shQuote(c(tool, "publish", input))), 0L)
  report <- jsonlite::read_json(file.path(base, "publication.json"), simplifyVector = TRUE)
  expect_identical(report$eligible, "A")
  expect_setequal(names(report$rejected), c("B", "C", "D", "E"))
  expect_match(report$rejected$E, "execution")
  expect_false(file.exists(file.path(root, "participants.tsv")))
  expect_setequal(list.files(file.path(root, ".heudiconv", "A")), c("ses-old", "ses-one"))
})

test_that("BIDS readers hold the canonical lock without flock and honor debug mode", {
  skip_on_os("windows")
  commands <- Sys.which(c("python3", "mkdir", "touch", "dirname", "basename"))
  skip_if(any(commands == "") || Sys.which("bash") == "")
  base <- withr::local_tempdir()
  root <- file.path(base, "actual dataset")
  alias <- file.path(base, "alias")
  bin <- file.path(base, "bin")
  dir.create(root)
  dir.create(bin)
  expect_true(file.symlink(root, alias))
  expect_true(all(file.symlink(commands, file.path(bin, names(commands)))))
  script <- file.path(base, "reader.sh")
  writeLines(c(
    'set -eu',
    'source "$1"',
    'PATH=$3',
    'generation_id=missing',
    'debug_pipeline=1 bg_bids_reader "$2/missing"',
    'unset generation_id',
    'bg_bids_reader "$2"',
    # A new open file description must contend with the shell-held lock.
    'python3 - "$4" <<\'PY\'',
    'import fcntl, sys',
    'with open(sys.argv[1], "a+") as lock:',
    '    try:',
    '        fcntl.flock(lock, fcntl.LOCK_EX | fcntl.LOCK_NB)',
    '    except BlockingIOError:',
    '        pass',
    '    else:',
    '        raise AssertionError("reader released the lock too early")',
    'PY',
    'BG_FALLBACK_DIR=spool BG_WORKER_JOB_ID=123 upd_job_status_path=helper RSCRIPT_BIN=echo',
    'bg_report_status --status=started --job_id=123',
    'bg_report_status --job_id 456 --status STARTED'
  ), script)
  helper <- system.file("shell_functions", package = "BrainGnomes")
  lock <- file.path(base, ".actual dataset.braingnomes", "lock")
  result <- system2("bash", shQuote(c(script, helper, alias, bin, lock)), stdout = TRUE, stderr = TRUE)
  expect_identical(result, "helper --job_id 456 --status STARTED")

  # Immutable generation views bind read-only without creating a spurious
  # .dataset.braingnomes/lock directory beside the view.
  build_dir <- file.path(base, "build-test")
  view_dir <- file.path(build_dir, "dataset")
  dir.create(view_dir, recursive = TRUE)
  evidence <- file.path(base, "bids-validated")
  writeLines("gen-42", evidence)
  view_script <- file.path(base, "view-reader.sh")
  writeLines(c(
    'set -eu',
    'source "$1"',
    'generation_id=gen-42',
    'generation_evidence="$3"',
    'bg_bids_reader "$2"',
    'printf "%s\n" "$bg_bids_bind"'
  ), view_script)
  view_res <- system2("bash", shQuote(c(view_script, helper, view_dir, evidence)), stdout = TRUE, stderr = TRUE)
  expect_identical(view_res, paste0(view_dir, ":", view_dir, ":ro"))
  expect_false(dir.exists(file.path(build_dir, ".dataset.braingnomes")))
})

test_that("deferred submission drops only confirmed successful Slurm setup jobs", {
  db <- tempfile()
  create_tracking_db(db)
  cfg <- list(metadata = list(sqlite_db = db), compute_environment = list(scheduler = "slurm"))
  for (id in c("1", "2", "3", "4")) {
    stage <- if (id == "1") "fsaverage_setup" else "prefetch_templates"
    insert_tracked_job(db, id, list(job_name = stage, stage = stage,
      sequence_id = if (id == "4") "other" else "run", scheduler = "slurm",
      status = if (id == "3") "RUNNING" else "COMPLETED"))
  }
  states <- c("COMPLETED", "RUNNING", "COMPLETED")
  local_mocked_bindings(scheduler_job_status = function(job_ids, scheduler) {
    data.frame(job_id = job_ids, scheduler_status = states[as.integer(job_ids)])
  })
  expect_identical(pending_setup_dependencies(cfg, "run", c("1", "2", "3", "4")), c("2", "3", "4"))
  expect_null(pending_setup_dependencies(cfg, "run", "1"))
  states[1] <- "UNAVAILABLE"
  expect_identical(pending_setup_dependencies(cfg, "run", "1"), "1")
  states[1] <- "FAILED"
  expect_error(pending_setup_dependencies(cfg, "run", "1"), "required setup job failed")
  cfg$compute_environment$scheduler <- "torque"
  expect_identical(pending_setup_dependencies(cfg, "run", "1"), "1")
})

test_that("afterany joins keep unconfirmed and unrelated Slurm conversions", {
  db <- tempfile()
  create_tracking_db(db)
  cfg <- list(metadata = list(sqlite_db = db), compute_environment = list(scheduler = "slurm"))
  statuses <- c("COMPLETED", "FAILED", "RUNNING", "CANCELLED", "COMPLETED", "COMPLETED")
  for (i in seq_along(statuses)) {
    insert_tracked_job(db, as.character(i), list(job_name = "convert", stage = "bids_conversion",
      sequence_id = if (i == 6) "other" else "run", scheduler = "slurm", status = statuses[i]))
  }
  local_mocked_bindings(scheduler_job_status = function(job_ids, scheduler) {
    states <- c("COMPLETED", "FAILED", "COMPLETED", "RUNNING", "UNAVAILABLE", "COMPLETED")
    data.frame(job_id = job_ids, scheduler_status = states[as.integer(job_ids)])
  })
  ids <- as.character(seq_along(statuses))
  expect_identical(pending_conversion_dependencies(cfg, "run", ids), ids[3:6])
  expect_null(pending_conversion_dependencies(cfg, "run", ids[1:2]))
  cfg$compute_environment$scheduler <- "torque"
  expect_identical(pending_conversion_dependencies(cfg, "run", ids), ids)
})

test_that("direct conversion locks one participant and protects previously validated files", {
  skip_on_os("windows")
  skip_if(Sys.which("python3") == "" || Sys.which("bash") == "")
  helper <- system.file("shell_functions", package = "BrainGnomes")
  fixture <- test_path("fixtures", "bids-participant-overlap.py")
  expect_equal(system2("python3", shQuote(c(fixture, helper))), 0L)
})
