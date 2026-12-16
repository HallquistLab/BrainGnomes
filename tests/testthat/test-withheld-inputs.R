# Create a tracked controller with one excluded participant and one healthy input.
withheld_fixture <- function(root) {
  cfg <- setup_project(project_name = "screen", project_directory = root, interactive = FALSE)
  cfg$compute_environment$scheduler <- "slurm"
  cfg$compute_environment$heudiconv_container <- file.path(root, "image.sif")
  cfg$compute_environment$fmriprep_container <- file.path(root, "image.sif")
  cfg$compute_environment$bids_validator <- unname(Sys.which("Rscript"))
  cfg$bids_conversion <- list(enable = TRUE, sub_regex = "^raw-", sub_id_match = "raw-([0-9]+)",
    ses_regex = "^visit-", ses_id_match = "visit-(.*)", heuristic_file = file.path(root, "rule.py"),
    memgb = 4, ncores = 1, nhours = 1, overwrite = FALSE, clear_cache = FALSE)
  cfg$fmriprep <- list(enable = TRUE, fs_license_file = file.path(root, "license"),
    memgb = 8, ncores = 2, nhours = 1, output_spaces = "MNI152NLin2009cAsym")
  file.create(file.path(root, c("license", "image.sif", "rule.py")))
  for (unit in c("raw-01/visit-a", "raw-01/visit-b", "raw-02")) {
    dir.create(file.path(cfg$metadata$dicom_directory, unit), recursive = TRUE)
  }
  cfg <- write_project_config(cfg, overwrite = TRUE)
  create_tracking_db(cfg$metadata$sqlite_db)
  insert_tracked_job(cfg$metadata$sqlite_db, "10", list(job_name = "submit_subjects",
    sequence_id = "one", scheduler = "slurm", status = "COMPLETED"))
  path <- run_provenance_directory(cfg, "one")
  dir.create(path, recursive = TRUE, showWarnings = FALSE)
  subjects <- data.frame(sub_id = c("01", "01", "02"), ses_id = c("a", "b", NA_character_))
  jsonlite::write_json(list(schema_version = "brain-gnomes-run-provenance-v1", run_id = "one",
    request = list(steps = c("bids_conversion", "fmriprep")), execution = list(subjects = subjects)),
    file.path(path, "provenance.json"), auto_unbox = TRUE, na = "null")
  jsonlite::write_json(data.frame(subjects, input_directory = "sensitive-path",
    status = c("quarantine", "ok", "warning"), route = c("withheld", "withheld", "conversion"),
    issue = c("duplicate_output", "", "")), file.path(path, "dicom-preflight.json"), na = "null")
  cfg
}

test_that("mixed runs default to a shared validation gate with explicit overrides", {
  cfg <- withheld_fixture(withr::local_tempdir())
  mixed <- c("bids_conversion", "fmriprep")
  expect_identical(preprocessing_start(cfg, mixed), "after_all")
  expect_null(preprocessing_start(cfg, "bids_conversion"))
  expect_null(preprocessing_start(cfg, c(bids_conversion = FALSE, fmriprep = TRUE)))
  expect_identical(preprocessing_start(cfg, c(bids_conversion = TRUE, extract_rois = TRUE)), "after_all")
  local_mocked_bindings(check_cohort_python_runtime = function(...) TRUE)
  plan <- plan_project(cfg, mixed, quiet = TRUE)
  expect_equal(sum(plan$jobs$stage == "bids_validation"), 1)
  expect_match(plan$jobs$depends_on[plan$jobs$stage == "fmriprep"], "bids_release")
  expect_true("bids_publication" %in% plan$preview$work$stage)
  cfg$compute_environment$bids_validator <- NULL
  expect_error(plan_project(cfg, mixed, quiet = TRUE), "executable.*bids_validator")
  expect_true(validate_project_config(cfg, quiet = TRUE, steps = "bids_conversion")$valid)
  for (schedule in c("after_all", "per_participant")) {
    cfg$bids_conversion$preprocessing_start <- schedule
    expect_null(preprocessing_start(cfg, "bids_conversion"))
    expect_null(preprocessing_start(cfg, "fmriprep"))
    expect_false("bids_publication" %in% plan_project(cfg, "bids_conversion", quiet = TRUE)$jobs$stage)
  }
})

test_that("withheld sessions appear without fabricated jobs or private paths", {
  cfg <- withheld_fixture(withr::local_tempdir())
  x <- inspect_project(cfg, "one")
  expect_equal(x$overview$n_subjects, 1)
  expect_equal(x$overview$n_withheld, 1)
  expect_equal(x$overview$overall_status, "WITHHELD")
  expect_equal(nrow(x$jobs), 1L)
  expect_equal(nrow(x$attempts), 1L)
  expect_equal(x$subjects$status, rep("WITHHELD", 2L))
  expect_equal(summary(x, "withheld")$issue, c("duplicate_output", "other_session_withheld"))
  expect_false("input_directory" %in% names(x$withheld))
  single <- inspect_project(cfg, subject_id = "sub-01")
  expect_equal(single$overview$n_jobs, 0)
  expect_equal(single$overview$n_runs, 1)
  diag <- diagnose_project(single, interactive = FALSE)
  expect_identical(diag$withheld, single$withheld)
  expect_equal(nrow(diag$failures), 0L)
  expect_silent(invisible(capture.output(suppressMessages(print(diag)))))
  expect_equal(nrow(diagnose_project(x, job_id = "10", interactive = FALSE)$withheld), 0L)
  expect_error(inspect_project(cfg, "one", subject_id = "99"), "No tracked jobs")
})

test_that("withheld retries are opt-in and limited to the original and unsuperseded scope", {
  cfg <- withheld_fixture(withr::local_tempdir())
  local_mocked_bindings(check_cohort_python_runtime = function(...) TRUE)
  expect_error(retry_project_run(cfg, "one"), "include_withheld")
  invisible(capture.output(plan <- retry_project_run(cfg, "one", include_withheld = TRUE)))
  units <- plan$request$work_units
  expect_setequal(units$stage, c("bids_conversion", "fmriprep"))
  expect_identical(unique(units$sub_id), "01")
  expect_setequal(units$ses_id[units$stage == "bids_conversion"], c("a", "b"))
  expect_equal(sum(units$stage == "fmriprep"), 1L)
  expect_equal(plan$config$bids_conversion$dicom_preflight, "full")
  expect_true("submit_subjects" %in% plan$jobs$stage)
  expect_true(plan$provenance_context$include_withheld)
  saved <- file.path(cfg$metadata$project_directory, "retry.yaml")
  write_project_plan(plan, saved)
  local_mocked_bindings(run_project = function(scfg, ...) dicom_preflight_mode(scfg))
  expect_identical(submit_project_plan(saved), "full")
  for (ses in c("a", "b")) {
    insert_tracked_job(cfg$metadata$sqlite_db, paste0("20", ses), list(
      job_name = paste0("bids_conversion_sub-01_ses-", ses), sequence_id = "two",
      stage = "bids_conversion", sub_id = "01", ses_id = ses, scheduler = "slurm", status = "COMPLETED"))
    if (ses == "a") {
      expect_equal(inspect_project(cfg)$withheld$ses_id, "b")
      expect_error(retry_project_run(cfg, "one", include_withheld = TRUE), "superseded")
    }
  }
  project <- inspect_project(cfg)
  expect_equal(nrow(project$withheld), 0L)
  expect_equal(project$runs$n_withheld[project$runs$run_id == "one"], 1L)
  expect_equal(project$runs$status[project$runs$run_id == "one"], "WITHHELD")
  expect_equal(nrow(inspect_project(cfg, "one")$withheld), 2L)
  expect_error(retry_project_run(cfg, "one", include_withheld = TRUE), "No retryable")
  expect_error(submit_project_plan(saved), "Retry scope has changed")
})

test_that("a malformed historical DICOM report cannot drive a retry", {
  cfg <- withheld_fixture(withr::local_tempdir())
  writeLines("{", file.path(run_provenance_directory(cfg, "one"), "dicom-preflight.json"))
  expect_warning(x <- inspect_project(cfg), "Cannot read DICOM")
  expect_equal(nrow(x$jobs), 1L)
  expect_error(suppressWarnings(retry_project_run(cfg, "one", include_withheld = TRUE)), "Cannot read DICOM")
})

test_that("current reports must agree with the original pre-screening selection", {
  cfg <- withheld_fixture(withr::local_tempdir())
  path <- file.path(run_provenance_directory(cfg, "one"), "dicom-preflight.json")
  report <- jsonlite::read_json(path, simplifyVector = TRUE)
  report$run_id <- "one"
  jsonlite::write_json(report, path, na = "null")
  expect_identical(unique(withheld_retry_units(cfg, "one")$sub_id), "01")
  report$ses_id[1] <- "unrequested"
  jsonlite::write_json(report, path, na = "null")
  expect_error(withheld_retry_units(cfg, "one"), "original subject selection")
  report$status[1] <- "ok"
  jsonlite::write_json(report, path, na = "null")
  expect_error(withheld_retry_units(cfg, "one"), "Cannot read DICOM")
})

test_that("an exact conversion retry cannot silently use BIDS when raw inputs disappear", {
  cfg <- withheld_fixture(withr::local_tempdir())
  local_mocked_bindings(check_cohort_python_runtime = function(...) TRUE)
  dir.create(file.path(cfg$metadata$bids_directory, "sub-01", "ses-a"), recursive = TRUE)
  expect_true(file.rename(file.path(cfg$metadata$dicom_directory, "raw-01", "visit-a"),
    file.path(cfg$metadata$dicom_directory, "raw-01", "unavailable")))
  expect_error(retry_project_run(cfg, "one", include_withheld = TRUE), "Missing DICOM")
})

test_that("exact and streamed retries retain session-specific source selections", {
  cfg <- withheld_fixture(withr::local_tempdir())
  file <- run_provenance_file(cfg, "one")
  record <- jsonlite::read_json(file, simplifyVector = TRUE)
  record$request$steps <- c("flywheel_sync", "bids_conversion", "postprocess", "extract_rois")
  record$request$postprocess_streams <- c("alpha", "beta")
  record$request$extract_streams <- "roi"
  jsonlite::write_json(record, file, auto_unbox = TRUE, na = "null")
  units <- withheld_retry_units(cfg, "one")
  expect_equal(nrow(units), 8L)
  expect_false(any(units$stage == "flywheel_sync"))
  exact <- units[is.na(units$stream) | units$stream == "roi" |
    (units$ses_id == "a" & units$stream == "alpha"), , drop = FALSE]
  record$request$work_units <- exact
  jsonlite::write_json(record, file, auto_unbox = TRUE, na = "null")
  expect_identical(withheld_retry_units(cfg, "one"), normalize_retry_work_units(exact))
})

test_that("CLI exposes withheld sessions and full-screen retry previews", {
  cfg <- withheld_fixture(withr::local_tempdir())
  root <- cfg$metadata$project_directory
  result <- run_brain_gnomes_cli(c("status", root, "--view=withheld", "--format=json"))
  expect_equal(result$status, 0L, info = paste(result$stderr, collapse = "\n"))
  held <- jsonlite::fromJSON(paste(result$stdout, collapse = "\n"))
  expect_equal(held$sub_id, c("01", "01"))
  expect_false("input_directory" %in% names(held))
  # Use a prepared dataset so this CLI test also runs without POSIX Python.
  cfg$bids_conversion$preprocessing_start <- "per_participant"
  dir.create(cfg$metadata$bids_directory, recursive = TRUE, showWarnings = FALSE)
  writeLines('{"Name":"fixture","BIDSVersion":"1.9.0"}',
    file.path(cfg$metadata$bids_directory, "dataset_description.json"))
  write_project_config(cfg, overwrite = TRUE)
  result <- run_brain_gnomes_cli(c("retry", root, "--run=one", "--include-withheld",
    "--dry-run", "--format=json"))
  expect_equal(result$status, 0L, info = paste(result$stderr, collapse = "\n"))
  plan <- jsonlite::fromJSON(paste(result$stdout, collapse = "\n"))
  expect_identical(unique(plan$request$work_units$sub_id), "01")
  expect_true("submit_subjects" %in% plan$jobs$stage)
})

test_that("per-participant scheduling is explicit and validation is a report", {
  cfg <- withheld_fixture(withr::local_tempdir())
  mixed <- c("bids_conversion", "fmriprep")
  local_mocked_bindings(prompt_input = function(prompt, default, ...) {
    expect_equal(prompt, "When should preprocessing start?")
    expect_equal(default, 1L)
    2L
  })
  cfg <- setup_preprocessing_start(cfg)
  expect_equal(cfg$bids_conversion$preprocessing_start, "per_participant")
  expect_error(plan_project(cfg, mixed, quiet = TRUE), "dataset_description.json")
  root <- cfg$metadata$bids_directory
  dir.create(root, recursive = TRUE, showWarnings = FALSE)
  writeLines("{}", file.path(root, "dataset_description.json"))
  expect_error(plan_project(cfg, mixed, quiet = TRUE), "Name and BIDSVersion")
  writeLines('{"Name":"example","BIDSVersion":"1.9.0"}', file.path(root, "dataset_description.json"))
  plan <- plan_project(cfg, mixed, quiet = TRUE)
  expect_identical(plan$preview$preprocessing_start, "per_participant")
  expect_output(print_project_preview(plan$preview), "each participant")
  expect_equal(plan$jobs$depends_on[plan$jobs$stage == "bids_validation"], "afterany:bids_conversion")
  expect_match(plan$jobs$depends_on[plan$jobs$stage == "fmriprep"], "bids_conversion")
  expect_false(any(c("bids_publication", "bids_release") %in% plan$jobs$stage))
  expect_true("bids_validation" %in% active_implicit_stages(cfg, mixed))
  expect_false("bids_validation" %in% active_implicit_stages(cfg, "fmriprep"))
  expect_false("bids_validation" %in% active_implicit_stages(cfg, "bids_conversion"))
  cfg$compute_environment$bids_validator <- NULL
  expect_error(plan_project(cfg, mixed, quiet = TRUE), "executable.*bids_validator")
  cfg$bids_conversion$preprocessing_start <- "typo"
  expect_error(preprocessing_start(cfg, mixed), "after_all")
})

test_that("independent submissions wait for all sessions of only their own participant", {
  cfg <- withheld_fixture(withr::local_tempdir())
  cfg$bids_conversion$preprocessing_start <- "per_participant"
  cfg$bids_conversion$cli_options <- c("--minmeta", "-b", "--bids=notop")
  cfg$fmriprep$cli_options <- "--skip-bids-validation"
  cfg$debug <- FALSE
  root <- cfg$metadata$bids_directory
  dir.create(file.path(root, "sub-03"), recursive = TRUE)
  writeLines('{"Name":"example","BIDSVersion":"1.9.0"}', file.path(root, "dataset_description.json"))
  subjects <- data.frame(sub_id = c("01", "01", "02", "03"), ses_id = c("a", "b", NA, NA),
    dicom_sub_dir = c("raw-01", "raw-01", "raw-02", NA), dicom_ses_dir = c("a", "b", NA, NA),
    bids_sub_dir = c(NA, NA, NA, file.path(root, "sub-03")), bids_ses_dir = NA_character_)
  previous <- cfg
  previous$metadata$log_directory <- withr::local_tempdir()
  get_subject_logger(previous, "01")
  calls <- list()
  local_mocked_bindings(cluster_job_submit = function(..., env_variables, tracking_args, wait_jobs,
      wait_signal = "afterok") {
    calls[[length(calls) + 1L]] <<- list(stage = tracking_args$stage, waits = wait_jobs,
      condition = wait_signal, env = env_variables)
    as.character(length(calls))
  })
  steps <- c(bids_conversion = TRUE, fmriprep = TRUE)
  submit_subjects(cfg, steps, resolved_subjects = subjects, sequence_id = "two",
    parent_ids = "setup", preflight_checked = TRUE)
  expect_true(file.exists(file.path(cfg$metadata$log_directory, "bids_validation_log.txt")))
  expect_identical(vapply(calls, "[[", "", "stage"),
    c("bids_conversion", "bids_conversion", "fmriprep", "bids_conversion", "fmriprep", "fmriprep", "bids_validation"))
  expect_null(calls[[1]]$waits)
  expect_equal(calls[[3]]$waits, c("setup", "1", "2"))
  expect_identical(calls[[1]]$env[["ses_id"]], "a")
  expect_identical(calls[[2]]$env[["ses_id"]], "b")
  expect_false("ses_id" %in% names(calls[[3]]$env))
  expect_equal(calls[[5]]$waits, c("setup", "4"))
  expect_equal(calls[[6]]$waits, "setup")
  expect_equal(calls[[7]]$waits, c("1", "2", "4"))
  expect_equal(calls[[7]]$condition, "afterany")
  expect_match(calls[[7]]$env[["outfile"]], "bids-validation.html$")
  expect_equal(calls[[7]]$env[["BG_VALIDATION_REPORT_ONLY"]], "1")
  expect_equal(calls[[1]]$env[["cli_options"]], "--minmeta --bids notop")
  expect_equal(normalizePath(dirname(calls[[1]]$env[["log_file"]])),
    normalizePath(file.path(cfg$metadata$log_directory, "sub-01")))
  expect_equal(calls[[3]]$env[["BG_PER_PARTICIPANT"]], "1")
  options <- strsplit(calls[[3]]$env[["cli_options"]], " ", fixed = TRUE)[[1]]
  expect_equal(sum(options == "--skip-bids-validation"), 1L)
  expect_null(attr(cfg, "per_participant"))
  expect_identical(heudiconv_options(cfg), "--minmeta -b --bids=notop")
})

test_that("publication exclusions stay visible and cannot expand DICOM retries", {
  cfg <- withheld_fixture(withr::local_tempdir())
  path <- run_provenance_directory(cfg, "one")
  jsonlite::write_json(list(generation = "one", eligible = I("03"),
    rejected = list("02" = "private diagnostic path")), file.path(path, "publication.json"),
    auto_unbox = TRUE)
  x <- inspect_project(cfg, "one")
  expect_equal(x$overview$n_withheld, 2L)
  subject <- inspect_project(cfg, "one", subject_id = "02")
  expect_identical(subject$overview$overall_status, "WITHHELD")
  expect_identical(subject$withheld$issue, "publication_rejected")
  expect_identical(unique(withheld_retry_units(cfg, "one")$sub_id), "01")
  later <- run_provenance_directory(cfg, "two")
  dir.create(later)
  jsonlite::write_json(list(generation = "two", eligible = I("02"), rejected = setNames(list(), character())),
    file.path(later, "publication.json"), auto_unbox = TRUE)
  reports <- project_withheld_inputs(cfg, c("two", "one"), x$jobs, "02")
  expect_equal(nrow(reports$current), 0L)
  expect_equal(nrow(reports$history), 1L)
  writeLines('{"generation":"two","eligible":[true],"rejected":{}}', file.path(later, "publication.json"))
  expect_warning(invalid <- read_publication_decisions(later, "two"), "Cannot read")
  expect_null(invalid)
})
