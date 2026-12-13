test_that("publication preserves sessions, freezes readers and quarantines failed conversions", {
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
  writeLines("later writer", file.path(root, "sub-B", "old.nii"))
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

  # A conflicting shared file must fail before the canonical tree is touched.
  writeLines(c("participant_id\tage", "sub-A\t44"), file.path(root, "participants.tsv"))
  plan$generation <- "next-run"
  jsonlite::write_json(plan, input, auto_unbox = TRUE)
  failure <- suppressWarnings(system2("python3", c(tool, "publish", input), stderr = TRUE, stdout = TRUE))
  expect_match(paste(failure, collapse = "\n"), "Conflicting participants.tsv")
  expect_false(file.exists(journal))
  expect_identical(readLines(file.path(root, "participants.tsv"))[2L], "sub-A\t44")
})

test_that("failed generation validation releases no consumers", {
  run <- withr::local_tempdir()
  plan <- list(scfg = list(metadata = list()), gated = TRUE, generation = "run1", run = run)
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
    log_directory = root), bids_conversion = list(cohort_publication = TRUE)), class = "bg_project_cfg")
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
  expect_true(captured$plan$gated)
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
  expect_equal(system2("python3", c(tool, "prepare", first, root, "A", "one")), 0)
  expect_true(file.exists(file.path(first, "dataset", ".heudiconv", "A", "ses-one", "info", "dicominfo.tsv")))
  dir.create(file.path(first, "dataset", "sub-A", "ses-one"), recursive = TRUE)
  writeLines("nii", file.path(first, "dataset", "sub-A", "ses-one", "img.nii"))
  expect_equal(system2("python3", c(tool, "ready", first, "A", "one", "att-1")), 0)
  second <- file.path(base, "unpublished-second")
  dir.create(file.path(second, "dataset"), recursive = TRUE)
  expect_equal(system2("python3", c(tool, "prepare", second, root, "A", "one")), 0)
  expect_true(file.exists(file.path(second, "reused.json")))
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
  plan$gated <- FALSE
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
