# Create a synthetic project with two sessions and a BIDS-only participant.
dicom_project <- function(root) {
  cfg <- setup_project(project_name = "screen", project_directory = root, interactive = FALSE)
  cfg$compute_environment$scheduler <- "slurm"
  cfg$compute_environment$heudiconv_container <- file.path(root, "image.sif")
  cfg$bids_conversion <- list(enable = TRUE, dicom_preflight = "full",
    sub_regex = "^raw-", sub_id_match = "raw-([0-9]+)",
    ses_regex = "^visit-", ses_id_match = "visit-(.*)",
    heuristic_file = file.path(root, "rule.py"), memgb = 4, ncores = 1, nhours = 1,
    overwrite = FALSE, clear_cache = FALSE, cli_options = "--grouping all")
  file.create(cfg$bids_conversion$heuristic_file, cfg$compute_environment$heudiconv_container)
  for (unit in c("raw-01/visit-a", "raw-01/visit-b", "raw-02")) {
    dir.create(file.path(cfg$metadata$dicom_directory, unit), recursive = TRUE)
  }
  dir.create(file.path(cfg$metadata$bids_directory, "sub-01", "ses-a"), recursive = TRUE)
  dir.create(file.path(cfg$metadata$bids_directory, "sub-03"), recursive = TRUE)
  dir.create(file.path(cfg$metadata$log_directory, "runs", "one"), recursive = TRUE)
  cfg
}

# Return a collision for visit a and advisory repeats for the other inputs.
mock_dicom_results <- function(scfg, units, mode) {
  bad <- units$ses_id %in% "a"
  data.frame(groups = ifelse(bad, 2L, 1L), series = 2L, line = 0L,
    status = ifelse(bad, "quarantine", "warning"), repeated_t1w = TRUE,
    t1w_series = "1,4", issue = ifelse(bad, "duplicate_study_session", ""))
}

test_that("standalone discovery filters raw sessions and surfaces repeat series", {
  cfg <- dicom_project(withr::local_tempdir())
  local_mocked_bindings(run_dicom_inspector = mock_dicom_results)
  expect_message(report <- preflight_dicoms(cfg, data.frame(sub_id = "01", ses_id = "b")),
    "sub-01 ses-b .*T1w series 1,4")
  expect_equal(report$status, "warning")
  expect_equal(basename(report$input_directory), "visit-b")
  expect_error(preflight_dicoms(cfg, "03"), "No DICOM")
  expect_error(preflight_dicoms(cfg, mode = "fast"), "full")
  expect_equal(dicom_preflight_mode(list()), "off")
  expect_error(dicom_preflight_mode(list(bids_conversion = list(dicom_preflight = TRUE))))
  expect_false(needs_dicom_preflight(cfg, "mriqc"))
  expect_true("submit_subjects" %in% active_implicit_stages(cfg, "bids_conversion"))
})

test_that("directory collisions are caught before dispatch even with screening off", {
  cfg <- dicom_project(withr::local_tempdir())
  cfg$bids_conversion$dicom_preflight <- "off"
  selection <- data.frame(sub_id = c("02", "02"))
  expect_equal(nrow(discover_project_subjects(cfg, "bids_conversion", selection)), 1L)
  overlapping <- data.frame(sub_id = c("02", "02"), ses_id = c("", "b"))
  expect_error(check_conversion_targets(overlapping), "sessionless")
  overlapping$ses_id <- c("a", "..")
  expect_error(check_conversion_targets(overlapping), "letters and digits")
  dir.create(file.path(cfg$metadata$dicom_directory, "raw-02-repeat"))
  subjects <- discover_project_subjects(cfg, "bids_conversion", selection)
  expect_equal(nrow(subjects), 2L)
  expect_error(submit_subjects(cfg, c(bids_conversion = TRUE, fmriprep = TRUE),
    resolved_subjects = subjects, sequence_id = "one", preflight_checked = TRUE),
    "Multiple inputs map to the same BIDS")
})

test_that("quarantine is private, scoped and requires explicit validated BIDS substitution", {
  cfg <- dicom_project(withr::local_tempdir())
  cfg$force <- TRUE
  subjects <- discover_project_subjects(cfg, "bids_conversion")
  local_mocked_bindings(run_dicom_inspector = mock_dicom_results)
  steps <- c(bids_conversion = TRUE, fmriprep = FALSE)
  path <- file.path(cfg$metadata$log_directory, "runs", "one", "dicom-preflight.json")
  result <- screen_pending_dicoms(cfg, subjects, steps, "one", NULL)
  expect_equal(result$sub_id, c("01", "02", "03"))
  expect_equal(result$ses_id[1], "b")
  if (.Platform$OS.type == "unix") expect_equal(as.integer(file.mode(path)), 384L)
  report <- jsonlite::read_json(path, simplifyVector = TRUE)
  expect_equal(report$route, c("withheld", "conversion", "conversion"))
  expect_error(screen_pending_dicoms(cfg, subjects[1, ], steps, "one", NULL), "withheld all")
  steps["fmriprep"] <- TRUE
  result <- screen_pending_dicoms(cfg, subjects, steps, "one", NULL)
  expect_equal(result$sub_id, c("02", "03"))
  cfg$bids_conversion$preflight_existing_bids <- "01"
  result <- screen_pending_dicoms(cfg, subjects, steps, "one", NULL)
  expect_equal(result$sub_id, subjects$sub_id)
  expect_true(is.na(result$dicom_ses_dir[1]))
  expect_equal(result$dicom_ses_dir[2], subjects$dicom_ses_dir[2])
  report <- jsonlite::read_json(path, simplifyVector = TRUE)
  expect_equal(report$route[1], "existing_pending_validation")
  expect_equal(report$existing_bids_directory[1], result$bids_ses_dir[1])
  cfg$bids_conversion$preprocessing_start <- "per_participant"
  expect_equal(screen_pending_dicoms(cfg, subjects, steps, "one", NULL)$sub_id, c("02", "03"))
})

test_that("preflight honors exact retries, completion markers and duplicate directory identities", {
  cfg <- dicom_project(withr::local_tempdir())
  subjects <- discover_project_subjects(cfg, "bids_conversion")
  steps <- c(bids_conversion = TRUE)
  retry <- data.frame(stage = "bids_conversion", sub_id = "01", ses_id = "b", stream = NA_character_)
  seen <- NULL
  local_mocked_bindings(run_dicom_inspector = function(scfg, units, mode) {
    seen <<- units
    mock_dicom_results(scfg, units, mode)
  })
  screen_pending_dicoms(cfg, subjects, steps, "one", retry)
  expect_equal(seen$ses_id, "b")
  seen <- NULL
  directory <- file.path(cfg$metadata$log_directory, "sub-01")
  dir.create(directory)
  file.create(file.path(directory, ".bids_conversion_sub-01_ses-b_complete"))
  # A stale marker without its output directory must not bypass screening.
  screen_pending_dicoms(cfg, subjects, steps, "one", retry)
  expect_equal(seen$ses_id, "b")
  seen <- NULL
  dir.create(file.path(cfg$metadata$bids_directory, "sub-01", "ses-b"))
  screen_pending_dicoms(cfg, subjects, steps, "one", retry)
  expect_null(seen)
  dir.create(file.path(cfg$metadata$dicom_directory, "raw-02-copy"))
  expect_equal(preflight_dicoms(cfg, "02")$status, rep("quarantine", 2))
})

test_that("dry runs avoid headers and live submission defers screening to a single controller", {
  cfg <- dicom_project(withr::local_tempdir())
  snap <- NULL
  local_mocked_bindings(
    run_dicom_inspector = function(...) stop("unexpected header scan"),
    cluster_job_submit = function(..., env_variables, wait_jobs) {
      expect_null(wait_jobs)
      snap <<- readRDS(env_variables[["snapshot_rds"]])
      "123"
    }
  )
  plan <- run_project(cfg, steps = "bids_conversion", dry_run = TRUE)
  expect_null(snap)
  expect_equal(plan$jobs$stage, c("submit_subjects", "bids_conversion"))
  expect_equal(plan$jobs$depends_on[2], "submit_subjects")
  run_project(cfg, steps = "bids_conversion", subject_filter = "02")
  expect_equal(snap$resolved_subjects$sub_id, "02")
  dir.create(file.path(cfg$metadata$dicom_directory, "raw-04"))
  expect_equal(realize_deferred_subjects(snap)$sub_id, "02")
})

test_that("the container request is read-only and uses shared conversion arguments", {
  skip_on_os("windows")
  cfg <- dicom_project(withr::local_tempdir())
  runtime <- withr::local_tempfile()
  writeLines(c("#!/bin/sh", 'set -eu', 'test "$1" = exec',
    'case "$*" in *:ro*:ro*) ;; *) exit 3;; esac',
    'grep -q -- "--grouping all" "$TMPDIR/input.json"',
    'grep -q -- "--bids" "$TMPDIR/input.json"',
    'test -f "$TMPDIR/dicom_preflight.py"',
    'echo \'[{"groups":1,"series":2,"line":0,"issue":"","status":"warning","repeated_t1w":true,"t1w_series":"2,3"}]\' > "$TMPDIR/results.json"'), runtime)
  Sys.chmod(runtime, "0700")
  local_mocked_bindings(find_container_runtime = function() runtime)
  expect_equal(preflight_dicoms(cfg, "02")$t1w_series, "2,3")
})

test_that("post-sync discovery screens new inputs before dispatching a gated generation", {
  cfg <- dicom_project(withr::local_tempdir())
  cfg$force <- TRUE
  snapshot <- list(scfg = cfg, steps = c(flywheel_sync = TRUE, bids_conversion = TRUE, mriqc = TRUE),
    sequence_id = "one", subject_filter = c("01", "04"))
  dir.create(file.path(cfg$metadata$dicom_directory, "raw-04"))
  seen <- NULL
  local_mocked_bindings(
    record_run_scope_realization = function(...) NULL,
    run_dicom_inspector = function(scfg, units, mode) {
      seen <<- units$sub_id
      mock_dicom_results(scfg, units, mode)
    },
    submit_bids_generation = function(scfg, subjects, ...) subjects
  )
  snapshot$resolved_subjects <- realize_deferred_subjects(snapshot)
  snapshot$preflight_checked <- TRUE
  result <- do.call(submit_subjects, snapshot)
  expect_equal(seen, c("01", "01", "04"))
  expect_equal(result$sub_id, "04")
})

test_that("synthetic DICOM headers pass the real HeuDiConv image checks", {
  image <- Sys.getenv("BG_TEST_HEUDICONV_IMAGE")
  skip_if(!nzchar(image), "Set BG_TEST_HEUDICONV_IMAGE inside a compute allocation")
  runtime <- find_container_runtime()
  skip_if(is.null(runtime), "Requires Singularity or Apptainer")
  script <- system.file("dicom_preflight.py", package = "BrainGnomes", mustWork = TRUE)
  fixture <- normalizePath(test_path("fixtures", "preflight_image.py"), mustWork = TRUE)
  args <- c("exec", "--cleanenv", "--containall",
    "-B", paste0(dirname(script), ":/inspector:ro"), "-B", paste0(dirname(fixture), ":/fixtures:ro"),
    image, "python", "-B", "/fixtures/preflight_image.py", "/inspector/dicom_preflight.py")
  expect_equal(system2(runtime, container_shell_words(args)), 0L)
})

test_that("HeuDiConv preserves notop for curated BIDS metadata", {
  for (flag in c("--bids notop", "-b notop", "--bids=notop")) {
    cfg <- list(bids_conversion = list(cli_options = paste(flag, "-g all")))
    expect_equal(heudiconv_options(cfg), paste(flag, "-g all"))
    cfg$bids_conversion$overwrite <- TRUE
    expect_equal(heudiconv_options(cfg), paste(flag, "-g all --overwrite"))
  }
  for (flag in c("", "--bids", "-b", "-b notop", "--bids notop", "--bids=notop")) {
    cfg <- list(bids_conversion = list(cli_options = paste(flag, "-g all"), overwrite = TRUE))
    attr(cfg, "per_participant") <- TRUE
    # The CLI merger may move --overwrite before the managed BIDS option.
    options <- heudiconv_options(cfg)
    expect_match(options, "--bids notop", fixed = TRUE)
    expect_equal(strsplit(options, " ", fixed = TRUE)[[1L]] |> sort(),
      sort(c("-g", "all", "--overwrite", "--bids", "notop")))
  }
  expect_equal(heudiconv_options(list()), "--bids")
  expect_equal(heudiconv_options(list(bids_conversion = list(cli_options = "", overwrite = TRUE))),
    "--bids --overwrite")
  expect_equal(heudiconv_options(list(bids_conversion = list(cli_options = NA_character_))), "--bids")
})
