# Comprehensive tests for centralized scheduler argument resolution,
# implicit stage registration, conflict detection, SBATCH env defaults,
# PBS/Torque equivalents, nested submissions, preview/contract/invocation parity,
# and provenance redaction.

make_sched_test_cfg <- function(root, scheduler = "slurm",
                                project_sched_args = c("-p general", "--reservation=bench")) {
  try(lgr::get_logger("sub/01")$remove_appender("subject_logger"), silent = TRUE)
  try(lgr::get_logger("flywheel_sync")$remove_appender("flywheel"), silent = TRUE)
  withr::defer(
    try(lgr::get_logger("sub/01")$remove_appender("subject_logger"), silent = TRUE),
    envir = parent.frame()
  )
  withr::defer(
    try(lgr::get_logger("flywheel_sync")$remove_appender("flywheel"), silent = TRUE),
    envir = parent.frame()
  )
  dir.create(root, recursive = TRUE, showWarnings = FALSE)
  cfg <- setup_project(project_name = "schedtest", project_directory = root, interactive = FALSE)
  cfg$compute_environment$scheduler <- scheduler
  cfg$compute_environment$scheduler_args <- project_sched_args

  # Create dummy executables / containers / inputs for validation & submission
  dummy_file <- function(name, executable = FALSE) {
    path <- file.path(root, name)
    dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
    writeLines("#!/bin/sh\nexit 0", path)
    if (executable) Sys.chmod(path, "0755")
    path
  }
  container <- dummy_file("containers/app.sif")
  license <- dummy_file("license.txt")
  heuristic <- dummy_file("heuristic.py")
  # On Windows an extensionless shell script fails file.access(path, 1)
  # even after chmod. This fixture checks the path without running it.
  validator <- if (.Platform$OS.type == "windows") unname(Sys.which("Rscript")) else
    dummy_file("bin/bids-validator", executable = TRUE)
  flywheel <- dummy_file("bin/flyw", executable = TRUE)

  cfg$compute_environment$fmriprep_container <- container
  cfg$compute_environment$heudiconv_container <- container
  cfg$compute_environment$mriqc_container <- container
  cfg$compute_environment$aroma_container <- container
  cfg$compute_environment$fsl_container <- container
  cfg$compute_environment$bids_validator <- validator
  cfg$compute_environment$flywheel <- flywheel

  dir.create(file.path(cfg$metadata$bids_directory, "sub-01", "func"), recursive = TRUE, showWarnings = FALSE)
  dir.create(file.path(cfg$metadata$dicom_directory, "sub-01"), recursive = TRUE, showWarnings = FALSE)
  cfg$metadata$flywheel_sync_directory <- file.path(root, "flywheel_sync")
  dir.create(cfg$metadata$flywheel_sync_directory, recursive = TRUE, showWarnings = FALSE)

  cfg$fmriprep <- list(
    enable = TRUE, output_spaces = "MNI152NLin2009cAsym",
    fs_license_file = license, ncores = 4, memgb = 32, nhours = 12,
    cli_options = NA_character_, sched_args = NA_character_
  )
  cfg$bids_conversion <- list(
    enable = TRUE,
    sub_regex = "^sub-([0-9]+)$", sub_id_match = "([0-9]+)",
    ses_regex = NA_character_, ses_id_match = NA_character_,
    heuristic_file = heuristic, overwrite = FALSE, clear_cache = FALSE,
    ncores = 1, memgb = 8, nhours = 2,
    cli_options = NA_character_, sched_args = NA_character_
  )
  cfg$bids_validation <- list(
    enable = TRUE, outfile = "bids_validator_output.html",
    ncores = 1, memgb = 4, nhours = 1,
    cli_options = NA_character_, sched_args = NA_character_
  )
  cfg$postprocess <- list(
    enable = TRUE,
    clean = list(
      input_regex = "desc:preproc suffix:bold", bids_desc = "clean",
      keep_intermediates = FALSE, overwrite = FALSE, tr = 2,
      validate_postproc_steps = FALSE, stop_on_failed_validation = FALSE,
      force_processing_order = FALSE,
      temporal_filter = list(enable = FALSE),
      spatial_smooth = list(enable = FALSE),
      intensity_normalize = list(enable = FALSE),
      confound_calculate = list(enable = FALSE),
      scrubbing = list(enable = FALSE),
      confound_regression = list(enable = FALSE),
      apply_mask = list(enable = FALSE),
      apply_aroma = list(enable = FALSE),
      ncores = 2, memgb = 16, nhours = 4,
      cli_options = NA_character_, sched_args = NA_character_
    )
  )
  cfg$flywheel_sync <- list(
    enable = FALSE, source_url = "fw://group/project", save_audit_logs = FALSE,
    ncores = 1, memgb = 8, nhours = 4,
    cli_options = NA_character_, sched_args = NA_character_
  )
  cfg
}

make_recording_scheduler <- function(dir, binary = "sbatch", counter_start = 1000L) {
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  log_file <- file.path(dir, paste0(binary, "_calls.jsonl"))
  counter_file <- file.path(dir, paste0(binary, "_counter.txt"))
  writeLines(as.character(counter_start), counter_file)
  bin_path <- file.path(dir, binary)
  py <- Sys.which("python3")
  if (!nzchar(py)) skip("python3 required for recording mock scheduler")

  script <- c(
    paste0("#!", py),
    "import json, os, sys",
    paste0("log_file = ", jsonlite::toJSON(log_file, auto_unbox = TRUE)),
    paste0("counter_file = ", jsonlite::toJSON(counter_file, auto_unbox = TRUE)),
    paste0("binary = ", jsonlite::toJSON(binary, auto_unbox = TRUE)),
    "with open(counter_file, 'r') as f:",
    "    jid = int(f.read().strip()) + 1",
    "with open(counter_file, 'w') as f:",
    "    f.write(str(jid))",
    "sbatch_env = {k: v for k, v in os.environ.items() if k.startswith('SBATCH_') or k == 'PBS_ACCOUNT'}",
    "rec = {'job_id': str(jid), 'binary': binary, 'argv': sys.argv[1:], 'sched_env': sbatch_env}",
    "with open(log_file, 'a') as f:",
    "    f.write(json.dumps(rec) + '\\n')",
    "if binary == 'sbatch':",
    "    print(f'Submitted batch job {jid}')",
    "else:",
    "    print(f'{jid}.pbs.local')"
  )
  writeLines(script, bin_path)
  Sys.chmod(bin_path, "0755")
  list(bin_dir = dir, bin_path = bin_path, log_file = log_file)
}

read_recorded_calls <- function(log_file) {
  if (!file.exists(log_file)) return(list())
  lines <- readLines(log_file, warn = FALSE)
  lines <- lines[nzchar(lines)]
  lapply(lines, function(line) jsonlite::fromJSON(line, simplifyVector = TRUE))
}

count_flag_occurrences <- function(argv, patterns) {
  sum(vapply(argv, function(tok) any(vapply(patterns, function(p) grepl(p, tok), logical(1))), logical(1)))
}

test_that("precedence, empty inheritance, option normalization, repeatable options, and quoting work on Slurm", {
  scfg <- list(
    compute_environment = list(
      scheduler = "slurm",
      scheduler_args = c(
        "#SBATCH -p general",
        "--reservation bench",
        "-A labacct",
        "--mail-type=FAIL",
        '--comment="cohort run 1"'
      )
    ),
    fmriprep = list(
      ncores = 4, nhours = 12, memgb = 32,
      sched_args = c("--partition=highmem", "--mail-type=END", "--mail-type=FAIL")
    ),
    mriqc = list(
      ncores = 2, nhours = 4, memgb = 16,
      sched_args = ""
    )
  )
  class(scfg) <- c("bg_project_cfg", "list")

  # Stage overriding only partition preserves reservation, account, comment, and repeatable mail-type
  fp <- resolve_job_sched_args(
    scfg, "fmriprep",
    jobid_str = "fmriprep_sub-01",
    stdout_log = "/tmp/my logs/fmriprep-%j.out",
    stderr_log = "/tmp/my logs/fmriprep-%j.err"
  )
  expect_equal(count_flag_occurrences(fp$args, c("^--partition=", "^-p$")), 1L)
  expect_true("--partition=highmem" %in% fp$args)
  expect_equal(count_flag_occurrences(fp$args, "^--reservation="), 1L)
  expect_true("--reservation=bench" %in% fp$args)
  expect_true("--account=labacct" %in% fp$args)
  expect_true("--comment=cohort run 1" %in% fp$args)
  expect_identical(sum(fp$args == "--mail-type=FAIL"), 1L)
  expect_identical(sum(fp$args == "--mail-type=END"), 1L)
  expect_true("--output=/tmp/my logs/fmriprep-%j.out" %in% fp$args)
  expect_match(fp$command_string, "--comment='cohort run 1'", fixed = TRUE)
  expect_match(fp$command_string, "--output='/tmp/my logs/fmriprep-%j.out'", fixed = TRUE)

  # Empty stage sched_args inherits project-wide partition and reservation
  mq <- resolve_job_sched_args(scfg, "mriqc")
  expect_true("--partition=general" %in% mq$args)
  expect_true("--reservation=bench" %in% mq$args)
  expect_equal(count_flag_occurrences(mq$args, c("^--partition=", "^-p$")), 1L)

  # Equivalent spellings (-pgeneral, --partition general, -n 8, --mem-per-cpu overriding --mem)
  scfg$mriqc$sched_args <- c("-pfast", "--ntasks=8", "--mem-per-cpu=4g", "--no-requeue")
  scfg$compute_environment$scheduler_args <- c("--partition general", "--requeue", "--reservation=bench")
  mq2 <- resolve_job_sched_args(scfg, "mriqc", overrides = c("--partition", "override_part"))
  expect_true("--partition=override_part" %in% mq2$args)
  expect_equal(count_flag_occurrences(mq2$args, c("^--partition=", "^-p$")), 1L)
  expect_equal(sum(mq2$args == "-n"), 1L)
  expect_identical(mq2$args[match("-n", mq2$args) + 1L], "8")
  expect_true("--mem-per-cpu=4g" %in% mq2$args)
  expect_false(any(startsWith(mq2$args, "--mem=")))
  expect_true("--no-requeue" %in% mq2$args)
  expect_false("--requeue" %in% mq2$args)
})

test_that("PBS/Torque resource arguments, -W attributes, and precedence merge cleanly", {
  scfg <- list(
    compute_environment = list(
      scheduler = "torque",
      scheduler_args = c(
        "#PBS -q general",
        "-A labacct",
        "-W x=FLAGS:ADVRES:bench,group_list=lab",
        "-l feature=avx2"
      )
    ),
    fmriprep = list(
      ncores = 4, nhours = 2, memgb = 16,
      sched_args = c("-qhighmem", "-l walltime=06:00:00,mem=32gb", "-W group_list=imaging")
    ),
    mriqc = list(
      ncores = 2, nhours = 1, memgb = 8,
      sched_args = NULL
    )
  )
  class(scfg) <- c("bg_project_cfg", "list")

  fp <- resolve_job_sched_args(scfg, "fmriprep", jobid_str = "fmriprep_sub-01")
  # Single walltime and mem reflecting stage sched_args overrides
  expect_identical(sum(fp$args == "walltime=06:00:00"), 1L)
  expect_false("walltime=02:00:00" %in% fp$args)
  expect_identical(sum(fp$args == "mem=32gb"), 1L)
  expect_false("mem=16gb" %in% fp$args)
  expect_true("nodes=1:ppn=4" %in% fp$args)
  expect_true("feature=avx2" %in% fp$args)
  # Queue overridden once; reservation -W preserved; group_list updated
  q_idx <- which(fp$args == "-q")
  expect_length(q_idx, 1L)
  expect_identical(fp$args[q_idx + 1L], "highmem")
  expect_true("x=FLAGS:ADVRES:bench" %in% fp$args)
  expect_true("group_list=imaging" %in% fp$args)
  expect_false("group_list=lab" %in% fp$args)

  # Empty stage inherits project queue, reservation, and account
  mq <- resolve_job_sched_args(scfg, "mriqc")
  expect_identical(mq$args[match("-q", mq$args) + 1L], "general")
  expect_true("x=FLAGS:ADVRES:bench" %in% mq$args)
  expect_true("nodes=1:ppn=2" %in% mq$args)
  expect_true("mem=8gb" %in% mq$args)

  # PBS pmem replaces mem in memory conflict group
  scfg$mriqc$sched_args <- "-l pmem=4gb"
  mq_pmem <- resolve_job_sched_args(scfg, "mriqc")
  expect_true("pmem=4gb" %in% mq_pmem$args)
  expect_false("mem=8gb" %in% mq_pmem$args)
})

test_that("controller-owned options raise explicit conflict errors in resolution and validation", {
  root <- tempfile("sched-conflict-")
  withr::defer(unlink(root, recursive = TRUE, force = TRUE))
  cfg <- make_sched_test_cfg(root, scheduler = "slurm")

  for (bad in c("--dependency=afterok:123", "-d afterok:123", "--export=ALL",
                "--wrap='echo hi'", "--output=/tmp/a.out", "-e /tmp/a.err",
                "-J custom", "--array=0-3")) {
    cfg_bad <- cfg
    cfg_bad$compute_environment$scheduler_args <- bad
    expect_error(
      get_job_sched_args(cfg_bad, "fmriprep"),
      regexp = "conflicts with controller-owned",
      info = paste("Slurm project conflict:", bad)
    )
    v <- validate_project_config(cfg_bad, quiet = TRUE, steps = "fmriprep")
    expect_false(v$valid, info = paste("Validation should reject:", bad))
    expect_true("compute_environment/scheduler_args" %in% v$issues$field)
  }

  # Stage-level conflict on implicit stage is also caught by validation
  cfg_imp <- cfg
  cfg_imp$prefetch_templates <- list(sched_args = "--dependency=afterok:999")
  v_imp <- validate_project_config(cfg_imp, quiet = TRUE, steps = "fmriprep")
  expect_false(v_imp$valid)
  expect_true("prefetch_templates/sched_args" %in% v_imp$issues$field)

  # PBS/Torque controller-owned conflicts
  cfg_pbs <- make_sched_test_cfg(file.path(root, "pbs"), scheduler = "torque", project_sched_args = "-q general")
  for (bad in c("-W depend=afterok:10", "-W group_list=lab,depend=afterany:11",
                "-v FOO=bar", "-o /tmp/a", "-e /tmp/b", "-N custom", "-t 0-3")) {
    cfg_bad <- cfg_pbs
    cfg_bad$fmriprep$sched_args <- bad
    expect_error(
      get_job_sched_args(cfg_bad, "fmriprep"),
      regexp = "conflicts with controller-owned",
      info = paste("PBS stage conflict:", bad)
    )
  }

  # Direct cluster_job_submit rejects dependency/export/wrap but allows job-name/output/array
  script <- file.path(root, "job.sh")
  writeLines("#!/bin/sh\nexit 0", script)
  expect_error(
    cluster_job_submit(script, scheduler = "slurm", sched_args = "--dependency=afterok:1", echo = FALSE),
    regexp = "conflicts with controller-owned"
  )
  expect_error(
    cluster_job_submit(script, scheduler = "slurm", sched_args = "--export=ALL", echo = FALSE),
    regexp = "conflicts with controller-owned"
  )
  expect_error(
    cluster_job_submit(script, scheduler = "torque", sched_args = "-W depend=afterok:1", echo = FALSE),
    regexp = "conflicts with controller-owned"
  )
})

test_that("Slurm SBATCH_* environment defaults fill omissions and are overridden predictably by explicit config", {
  skip_on_os("windows")
  root <- tempfile("sched-env-")
  withr::defer(unlink(root, recursive = TRUE, force = TRUE))
  rec <- make_recording_scheduler(file.path(root, "mockbin"), binary = "sbatch")

  cfg <- make_sched_test_cfg(
    file.path(root, "proj"), scheduler = "slurm",
    project_sched_args = c("-p cfg_part", "--reservation=cfg_res")
  )
  script <- file.path(root, "worker.sh")
  writeLines("#!/bin/sh\nexit 0", script)

  withr::local_envvar(c(
    PATH = paste(rec$bin_dir, Sys.getenv("PATH"), sep = .Platform$path.sep),
    SBATCH_PARTITION = "env_part",
    SBATCH_RESERVATION = "env_res",
    SBATCH_QOS = "env_qos",
    SBATCH_MEM_PER_CPU = "4G",
    SBATCH_EXPORT = "NONE"
  ))

  res <- resolve_job_sched_args(cfg, "fmriprep", jobid_str = "fmriprep_sub-01")
  # Explicit config wins over SBATCH_PARTITION, SBATCH_RESERVATION, SBATCH_MEM_PER_CPU
  expect_true("--partition=cfg_part" %in% res$args)
  expect_false("--partition=env_part" %in% res$args)
  expect_true("--reservation=cfg_res" %in% res$args)
  expect_false("--reservation=env_res" %in% res$args)
  expect_true("--mem=32g" %in% res$args)
  expect_false(any(startsWith(res$args, "--mem-per-cpu=")))
  # Omitted QOS is filled from SBATCH_QOS
  expect_true("--qos=env_qos" %in% res$args)
  expect_true(all(c("SBATCH_PARTITION", "SBATCH_RESERVATION", "SBATCH_MEM_PER_CPU") %in% res$env_overridden))

  # Live mocked submission must unset conflicting SBATCH_* in the sbatch child process
  # and restore them in the parent R process afterward.
  jid <- cluster_job_submit(
    script, scheduler = "slurm", sched_args = res$command_string,
    echo = FALSE, tracking_sqlite_db = cfg$metadata$sqlite_db,
    tracking_args = list(stage = "fmriprep", sub_id = "01", job_role = "subject",
                         sequence_id = "run-env-1", job_name = "fmriprep_sub-01")
  )
  expect_true(nzchar(jid))
  # Parent R env must be preserved
  expect_identical(Sys.getenv("SBATCH_PARTITION"), "env_part")
  expect_identical(Sys.getenv("SBATCH_MEM_PER_CPU"), "4G")
  expect_identical(Sys.getenv("SBATCH_EXPORT"), "NONE")

  calls <- read_recorded_calls(rec$log_file)
  expect_length(calls, 1L)
  call_argv <- calls[[1L]]$argv
  expect_true("--partition=cfg_part" %in% call_argv)
  expect_true("--reservation=cfg_res" %in% call_argv)
  expect_true("--qos=env_qos" %in% call_argv)
  expect_true("--mem=32g" %in% call_argv)
  expect_false(any(startsWith(call_argv, "--mem-per-cpu=")))
  # Conflicting SBATCH_* env vars were unset in sbatch child environment
  expect_length(calls[[1L]]$sched_env, 0L)
})

test_that("implicit stages register in load, validation, preview, and merge defaults instead of clobbering config", {
  root <- tempfile("sched-implicit-")
  withr::defer(unlink(root, recursive = TRUE, force = TRUE))
  cfg <- make_sched_test_cfg(root, scheduler = "slurm",
                             project_sched_args = c("-p general", "--reservation=bench"))

  # This test exercises scheduler configuration on all platforms. Only the
  # cohort worker runtime probe requires Python with POSIX fcntl.
  local_mocked_bindings(check_cohort_python_runtime = function(...) invisible("3.9"))

  # Configure legacy `fsaverage` alias and explicit overrides on implicit stages
  cfg$fsaverage <- list(memgb = 12, sched_args = "--qos=short")
  cfg$prefetch_templates <- list(memgb = 24, nhours = 1)
  cfg$submit_subjects <- list(memgb = 6, sched_args = "-p controller_part")
  cfg$bids_publication <- list(memgb = 10)
  cfg$postprocess_sentinel <- list(memgb = 3L, sched_args = "--qos=sentinel_qos")

  yaml_path <- write_project_config(cfg, overwrite = TRUE)
  loaded <- load_project(yaml_path, validate = TRUE)
  expect_true(attr(loaded, "validation")$valid,
    info = paste(capture.output(print(attr(loaded, "validation")$issues)), collapse = "\n"))
  # Legacy fsaverage migrated cleanly into fsaverage_setup
  expect_false("fsaverage" %in% names(loaded))
  expect_equal(loaded$fsaverage_setup$memgb, 12)
  expect_equal(loaded$fsaverage_setup$sched_args, "--qos=short")

  # Defaults are merged rather than clobbering configured fields
  fs_res <- resolve_job_sched_args(loaded, "fsaverage_setup")
  expect_true("--mem=12g" %in% fs_res$args)
  expect_true("--time=00:09:00" %in% fs_res$args) # preserved default nhours=0.15
  expect_true("--qos=short" %in% fs_res$args)
  expect_true("--partition=general" %in% fs_res$args)
  expect_true("--reservation=bench" %in% fs_res$args)

  pf_res <- resolve_job_sched_args(loaded, "prefetch_templates")
  expect_true("--mem=24g" %in% pf_res$args)
  expect_true("--time=01:00:00" %in% pf_res$args)
  expect_true("--partition=general" %in% pf_res$args)
  expect_true("--reservation=bench" %in% pf_res$args)

  ss_res <- resolve_job_sched_args(loaded, "submit_subjects")
  expect_true("--mem=6g" %in% ss_res$args)
  expect_true("--partition=controller_part" %in% ss_res$args)
  expect_true("--reservation=bench" %in% ss_res$args)

  # Sentinel inherits postprocess stream partition override, keeps lightweight memory/time,
  # and applies explicit postprocess_sentinel overrides.
  loaded$postprocess$clean$sched_args <- "-p pp_part --mem=64g"
  sent_res <- resolve_job_sched_args(loaded, "postprocess_sentinel", stream = "clean")
  expect_true("--partition=pp_part" %in% sent_res$args)
  expect_true("--reservation=bench" %in% sent_res$args)
  expect_true("--mem=3g" %in% sent_res$args) # sentinel override, NOT stream's 64g!
  expect_true("--time=00:15:00" %in% sent_res$args)
  expect_true("--qos=sentinel_qos" %in% sent_res$args)

  # Scoped preflight must check overrides on the implicit cohort validator.
  # Conversion alone does not consume those settings.
  gated <- loaded
  gated$bids_validation <- list(enable = FALSE, sched_args = "--export=ALL", memgb = -1)
  selection <- resolve_project_selection(gated, c("bids_conversion", "fmriprep"))
  issues <- attr(suppressMessages(validate_project(gated, quiet = TRUE, selection = selection)), "gaps")
  expect_true(all(c("bids_validation/memgb", "bids_validation/sched_args") %in% issues))
  conversion <- resolve_project_selection(gated, "bids_conversion")
  expect_true(validate_project(gated, quiet = TRUE, selection = conversion))

  # Invalid implicit resource bounds fail validation
  loaded$prefetch_templates$memgb <- -10
  v_bad <- validate_project_config(loaded, quiet = TRUE, steps = "fmriprep")
  expect_false(v_bad$valid)
  expect_true("prefetch_templates/memgb" %in% v_bad$issues$field)
})

test_that("dry-run preview, job contracts, provenance, and mocked live invocations agree across explicit, implicit, sentinel, and nested child jobs", {
  skip_on_os("windows")
  root <- tempfile("sched-e2e-")
  withr::defer(unlink(root, recursive = TRUE, force = TRUE))
  rec <- make_recording_scheduler(file.path(root, "mockbin"), binary = "sbatch")
  withr::local_envvar(c(PATH = paste(rec$bin_dir, Sys.getenv("PATH"), sep = .Platform$path.sep)))

  cfg <- make_sched_test_cfg(
    file.path(root, "proj"), scheduler = "slurm",
    project_sched_args = c("-p general", "--reservation=bench", '--comment="cohort run 1"')
  )
  # Stage overriding only partition
  cfg$fmriprep$sched_args <- "-p gpu_part"
  cfg$postprocess$clean$sched_args <- "--mail-type=BEGIN,END"
  cfg$flywheel_sync$enable <- TRUE
  cfg$prefetch_templates <- list(memgb = 20)
  cfg$fsaverage_setup <- list(memgb = 10)
  cfg$submit_subjects <- list(memgb = 6)

  # 1. Dry-run preview covers explicit + implicit stages + sentinel auxiliary job
  plan_direct <- run_project(
    cfg, steps = c("bids_conversion", "fmriprep", "postprocess"),
    postprocess_streams = "clean", dry_run = TRUE
  )
  expect_s3_class(plan_direct, "bg_project_plan")
  expected_stages <- c(
    "fsaverage_setup", "prefetch_templates", "bids_conversion",
    "bids_publication", "bids_validation", "bids_release",
    "fmriprep", "postprocess"
  )
  expect_true(all(expected_stages %in% plan_direct$jobs$stage))

  for (idx in seq_len(nrow(plan_direct$jobs))) {
    st <- plan_direct$jobs$stage[[idx]]
    toks <- tokenize_scheduler_args(plan_direct$jobs$scheduler_args[[idx]], scheduler = "slurm")
    expect_equal(count_flag_occurrences(toks, c("^--partition=", "^-p$")), 1L, info = st)
    expect_equal(count_flag_occurrences(toks, "^--reservation="), 1L, info = st)
    expect_true("--reservation=bench" %in% toks, info = st)
    expected_part <- if (st == "fmriprep") "--partition=gpu_part" else "--partition=general"
    expect_true(expected_part %in% toks, info = st)
    expect_true("--comment=cohort run 1" %in% toks, info = st)
  }
  expect_equal(nrow(plan_direct$preview$auxiliary_jobs), 1L)
  aux_toks <- tokenize_scheduler_args(plan_direct$preview$auxiliary_jobs$scheduler_args[[1L]], scheduler = "slurm")
  expect_true("--partition=general" %in% aux_toks)
  expect_true("--reservation=bench" %in% aux_toks)
  expect_true("--mem=2g" %in% aux_toks)

  # Also check deferred flywheel_sync preview includes submit_subjects
  plan_fw <- plan_project(cfg, steps = c("flywheel_sync", "fmriprep"), quiet = TRUE)
  expect_true("submit_subjects" %in% plan_fw$jobs$stage)
  ss_toks <- tokenize_scheduler_args(
    plan_fw$jobs$scheduler_args[plan_fw$jobs$stage == "submit_subjects"],
    scheduler = "slurm"
  )
  expect_true("--partition=general" %in% ss_toks)
  expect_true("--reservation=bench" %in% ss_toks)
  expect_true("--mem=6g" %in% ss_toks)

  # 2. Mocked live submission for deferred flywheel_sync + fsaverage + prefetch + submit_subjects
  #    and for direct fmriprep + postprocess (controller + sentinel) + nested submit_job.R child array!
  run_fw <- run_project(cfg, steps = c("flywheel_sync", "fmriprep"), log_level = "WARN")
  prov_fw <- get_run_provenance(cfg, run_fw$run_id)
  expect_true(length(prov_fw$submission$submitted_commands) >= 4L)

  # Compare every submitted job's preview, contract manifest, provenance, and captured sbatch argv
  calls_fw <- read_recorded_calls(rec$log_file)
  expect_equal(length(calls_fw), 4L) # flywheel_sync, fsaverage_setup, prefetch_templates, submit_subjects

  tracked <- get_tracked_job_status(sequence_id = run_fw$run_id, sqlite_db = cfg$metadata$sqlite_db)
  expect_equal(nrow(tracked), 4L)

  for (i in seq_len(nrow(tracked))) {
    jid <- as.character(tracked$job_id[[i]])
    m <- jsonlite::read_json(tracked$job_manifest_path[[i]], simplifyVector = TRUE)
    call_rec <- Filter(function(c) identical(c$job_id, jid), calls_fw)[[1L]]

    # Contract argument_vector matches the exact argv received by sbatch
    expect_identical(as.character(m$scheduler$argument_vector), as.character(call_rec$argv))
    # Partition & reservation appear exactly once
    expect_equal(count_flag_occurrences(call_rec$argv, c("^--partition=", "^-p$")), 1L)
    expect_equal(count_flag_occurrences(call_rec$argv, "^--reservation="), 1L)
    expect_true("--partition=general" %in% call_rec$argv)
    expect_true("--reservation=bench" %in% call_rec$argv)
    expect_true("--comment=cohort run 1" %in% call_rec$argv)
  }

  # Verify merged implicit stage memory values actually reached sbatch!
  find_call_for_stage <- function(stage_name) {
    idx <- which(tracked$stage == stage_name)
    expect_length(idx, 1L)
    jid <- as.character(tracked$job_id[[idx]])
    Filter(function(c) identical(c$job_id, jid), calls_fw)[[1L]]$argv
  }
  expect_true("--mem=10g" %in% find_call_for_stage("fsaverage_setup"))
  expect_true("--mem=20g" %in% find_call_for_stage("prefetch_templates"))
  expect_true("--mem=6g" %in% find_call_for_stage("subject_submission"))

  # Mark deferred-run jobs COMPLETED before launching the direct subject run
  for (jid in tracked$job_id) {
    update_tracked_job_status(job_id = as.character(jid), sqlite_db = cfg$metadata$sqlite_db, status = "COMPLETED")
  }

  # 3. Direct submission of fmriprep (partition override) + postprocess (controller + sentinel)
  dir.create(file.path(cfg$metadata$fmriprep_directory, "sub-01", "func"), recursive = TRUE, showWarnings = FALSE)
  file.create(file.path(cfg$metadata$fmriprep_directory, "sub-01", "func", "sub-01_task-rest_desc-preproc_bold.nii.gz"))
  # Mark fsaverage & prefetch already satisfied via direct run with only postprocess + fmriprep
  run_sub <- run_project(cfg, steps = c("fmriprep", "postprocess"), postprocess_streams = "clean", log_level = "WARN")
  all_calls <- read_recorded_calls(rec$log_file)
  sub_tracked <- get_tracked_job_status(sequence_id = run_sub$run_id, sqlite_db = cfg$metadata$sqlite_db)

  fp_row <- sub_tracked[sub_tracked$stage == "fmriprep", , drop = FALSE]
  expect_equal(nrow(fp_row), 1L)
  fp_call <- Filter(function(c) identical(c$job_id, as.character(fp_row$job_id[[1L]])), all_calls)[[1L]]$argv
  expect_true("--partition=gpu_part" %in% fp_call)
  expect_equal(count_flag_occurrences(fp_call, c("^--partition=", "^-p$")), 1L)
  expect_true("--reservation=bench" %in% fp_call)
  expect_equal(count_flag_occurrences(fp_call, "^--reservation="), 1L)

  sent_row <- sub_tracked[sub_tracked$stage == "postprocess" & sub_tracked$job_role == "sentinel", , drop = FALSE]
  expect_equal(nrow(sent_row), 1L)
  sent_call <- Filter(function(c) identical(c$job_id, as.character(sent_row$job_id[[1L]])), all_calls)[[1L]]$argv
  expect_true("--partition=general" %in% sent_call)
  expect_true("--reservation=bench" %in% sent_call)
  expect_true("--mem=2g" %in% sent_call)
  expect_true("--time=00:15:00" %in% sent_call)

  # 4. Nested dynamic child submission through inst/submit_job.R
  pp_ctrl_row <- sub_tracked[sub_tracked$stage == "postprocess" & sub_tracked$job_role == "controller", , drop = FALSE]
  pp_manifest <- jsonlite::read_json(pp_ctrl_row$job_manifest_path[[1L]], simplifyVector = TRUE)
  # Exercise the actual wrapper export, not a substitute value from SQLite.
  argv <- pp_manifest$scheduler$argument_vector
  expect_false(any(grepl("sched_args=", argv, fixed = TRUE)))
  setup <- grep("^export sched_args=", readLines(pp_manifest$execution$script), value = TRUE)
  expect_length(setup, 1L)
  parent_options <- system2("bash", c("-c", shQuote(paste(setup, '&& echo "$sched_args"'))), stdout = TRUE)
  runtime <- pp_manifest$execution$runtime
  child_script <- file.path(root, "postprocess_image.sbatch")
  writeLines("#!/bin/bash\nexit 0", child_script)
  withr::local_envvar(c(
    BG_RUNTIME_BUNDLE = runtime$directory,
    BG_RUNTIME_LIBRARY = runtime$library,
    BG_RUNTIME_SOURCE = if (is.null(runtime$source)) "" else runtime$source,
    BG_RUNTIME_LOADER = runtime$loader,
    pkg_dir = runtime$helpers
  ))
  child_out <- system2(
    file.path(R.home("bin"), "Rscript"),
    c(
      shQuote(file.path(runtime$helpers, "submit_job.R")),
      "--script", shQuote(child_script),
      "--scheduler", "slurm",
      "--sqlite_db", shQuote(cfg$metadata$sqlite_db),
      "--sequence_id", shQuote(run_sub$run_id),
      "--contract_directory", shQuote(dirname(dirname(pp_ctrl_row$job_manifest_path[[1L]]))),
      "--scheduler_options", shQuote(parent_options),
      "--array", "0-2%2",
      "--stage", "postprocess",
      "--stream", "clean",
      "--sub_id", "01",
      "--job_role", "array",
      "--job_name", "postprocess_clean_array",
      "--stdout_log", shQuote(file.path(cfg$metadata$log_directory, "sub-01", "arr-%A_%a.out")),
      "--stderr_log", shQuote(file.path(cfg$metadata$log_directory, "sub-01", "arr-%A_%a.err")),
      "--parent_job_id", as.character(pp_ctrl_row$job_id[[1L]]),
      "--child_level", "2"
    ),
    stdout = TRUE, stderr = TRUE
  )
  expect_null(attr(child_out, "status"), info = paste(child_out, collapse = "\n"))
  child_jid <- tail(child_out[nzchar(child_out)], 1L)
  all_calls <- read_recorded_calls(rec$log_file)
  child_call <- Filter(function(c) identical(c$job_id, child_jid), all_calls)[[1L]]$argv

  # Child inherits partition, reservation, and quoted comment; replaces job-name/output/error/array once
  expect_equal(count_flag_occurrences(child_call, c("^--partition=", "^-p$")), 1L)
  expect_true("--partition=general" %in% child_call)
  expect_equal(count_flag_occurrences(child_call, "^--reservation="), 1L)
  expect_true("--reservation=bench" %in% child_call)
  expect_true("--comment=cohort run 1" %in% child_call)
  expect_true("--mail-type=BEGIN,END" %in% child_call)
  expect_equal(count_flag_occurrences(child_call, "^--job-name="), 1L)
  expect_true("--job-name=postprocess_clean_array" %in% child_call)
  expect_true("--array=0-2%2" %in% child_call)
})

test_that("provenance and job contracts redact sensitive values in argument_vector and rendered command", {
  skip_on_os("windows")
  root <- tempfile("sched-redact-")
  withr::defer(unlink(root, recursive = TRUE, force = TRUE))
  rec <- make_recording_scheduler(file.path(root, "mockbin"), binary = "sbatch")
  withr::local_envvar(c(PATH = paste(rec$bin_dir, Sys.getenv("PATH"), sep = .Platform$path.sep)))

  cfg <- make_sched_test_cfg(
    file.path(root, "proj"), scheduler = "slurm",
    project_sched_args = c("-p general", "--comment='API_KEY=secret_comment_val private_tail,hidden_end'")
  )
  script <- file.path(root, "secret_job.sh")
  writeLines("#!/bin/sh\nexit 0", script)

  jid <- cluster_job_submit(
    script,
    scheduler = "slurm",
    sched_args = get_job_sched_args(cfg, "fmriprep"),
    env_variables = c(API_TOKEN = "super_secret_token_999", SAFE_VAR = "visible_value",
                      sched_args = get_job_sched_args(cfg, "fmriprep")),
    echo = FALSE,
    tracking_sqlite_db = cfg$metadata$sqlite_db,
    tracking_args = list(
      job_name = "fmriprep_sub-01", sequence_id = "run-secret",
      scheduler_options = get_job_sched_args(cfg, "fmriprep"),
      stage = "fmriprep", sub_id = "01", job_role = "subject"
    )
  )
  row <- get_tracked_job_status(jid, sqlite_db = cfg$metadata$sqlite_db)
  manifest <- jsonlite::read_json(row$job_manifest_path[[1L]], simplifyVector = TRUE)

  execution <- resolve_project_execution(cfg, steps = "fmriprep")
  provenance <- record_run_provenance(cfg, "run-secret", execution)
  plan <- run_project(cfg, steps = "fmriprep", dry_run = TRUE)
  recorded <- c(attr(jid, "cmd"), row$scheduler_options, readLines(row$job_manifest_path[[1L]]),
                plan$jobs$scheduler_args, plan$preview$work$scheduler_args,
                readLines(provenance), readLines(file.path(dirname(provenance), "project_config.yaml")))
  expect_false(any(grepl("secret_comment_val|private_tail|hidden_end|super_secret_token_999", recorded)))
  arg_vec_txt <- paste(manifest$scheduler$argument_vector, collapse = " ")
  expect_false(grepl("super_secret_token_999", arg_vec_txt, fixed = TRUE))
  expect_false(grepl("secret_comment_val", arg_vec_txt, fixed = TRUE))
  expect_match(arg_vec_txt, "<redacted>", fixed = TRUE)
  expect_match(arg_vec_txt, "visible_value", fixed = TRUE)

  expect_false(grepl("super_secret_token_999", manifest$scheduler$arguments, fixed = TRUE))
  expect_false(grepl("secret_comment_val", manifest$scheduler$arguments, fixed = TRUE))
  expect_false(grepl("super_secret_token_999", manifest$execution$rendered_submission_command, fixed = TRUE))
  expect_false(grepl("secret_comment_val", manifest$execution$rendered_submission_command, fixed = TRUE))
})

test_that("empty configuration resolves cleanly with defaults on Slurm and PBS/Torque", {
  withr::local_envvar(c(
    SBATCH_PARTITION = NA, SBATCH_RESERVATION = NA, SBATCH_ACCOUNT = NA,
    SBATCH_QOS = NA, SBATCH_TIMELIMIT = NA, SBATCH_MEM_PER_NODE = NA,
    SBATCH_MEM_PER_CPU = NA, PBS_ACCOUNT = NA
  ))
  root <- tempfile("sched-empty-")
  withr::defer(unlink(root, recursive = TRUE, force = TRUE))

  cfg_slurm <- make_sched_test_cfg(file.path(root, "s"), scheduler = "slurm", project_sched_args = NULL)
  expect_identical(
    get_job_sched_args(cfg_slurm, "fsaverage_setup"),
    "-N 1 -n 1 --time=00:09:00 --mem=8g --job-name=fsaverage_setup"
  )
  expect_identical(
    get_job_sched_args(cfg_slurm, "fmriprep"),
    "-N 1 -n 4 --time=12:00:00 --mem=32g --job-name=fmriprep"
  )

  cfg_pbs <- make_sched_test_cfg(file.path(root, "p"), scheduler = "torque", project_sched_args = "")
  expect_identical(
    get_job_sched_args(cfg_pbs, "fsaverage_setup"),
    "-l nodes=1:ppn=1 -l walltime=00:09:00 -l mem=8gb -N fsaverage_setup"
  )
  expect_identical(
    get_job_sched_args(cfg_pbs, "fmriprep"),
    "-l nodes=1:ppn=4 -l walltime=12:00:00 -l mem=32gb -N fmriprep"
  )
})

test_that("PBS/Torque mocked live submission, preview, contract, and nested child submission match", {
  skip_on_os("windows")
  root <- tempfile("sched-pbs-e2e-")
  withr::defer(unlink(root, recursive = TRUE, force = TRUE))
  rec <- make_recording_scheduler(file.path(root, "mockbin"), binary = "qsub", counter_start = 2000L)
  withr::local_envvar(c(
    PATH = paste(rec$bin_dir, Sys.getenv("PATH"), sep = .Platform$path.sep),
    PBS_ACCOUNT = "env_pbs_acct"
  ))

  cfg <- make_sched_test_cfg(
    file.path(root, "proj"), scheduler = "torque",
    project_sched_args = c("-q general", "-W x=FLAGS:ADVRES:bench", "-l feature=avx2")
  )
  cfg$fmriprep$sched_args <- c("-q highmem", "-l walltime=18:00:00")

  plan <- run_project(cfg, steps = c("fmriprep", "postprocess"), postprocess_streams = "clean", dry_run = TRUE)
  fp_prev <- tokenize_scheduler_args(plan$jobs$scheduler_args[plan$jobs$stage == "fmriprep"], scheduler = "torque")
  expect_identical(fp_prev[match("-q", fp_prev) + 1L], "highmem")
  expect_true("x=FLAGS:ADVRES:bench" %in% fp_prev)
  expect_true("walltime=18:00:00" %in% fp_prev)
  expect_false("walltime=12:00:00" %in% fp_prev)
  expect_identical(fp_prev[match("-A", fp_prev) + 1L], "env_pbs_acct")

  dir.create(file.path(cfg$metadata$fmriprep_directory, "sub-01", "func"), recursive = TRUE, showWarnings = FALSE)
  run <- run_project(cfg, steps = c("fmriprep", "postprocess"), postprocess_streams = "clean", log_level = "WARN")
  calls <- read_recorded_calls(rec$log_file)
  tracked <- get_tracked_job_status(sequence_id = run$run_id, sqlite_db = cfg$metadata$sqlite_db)

  for (i in seq_len(nrow(tracked))) {
    jid <- as.character(tracked$job_id[[i]])
    m <- jsonlite::read_json(tracked$job_manifest_path[[i]], simplifyVector = TRUE)
    call_rec <- Filter(function(c) identical(c$job_id, sub("\\..*$", "", jid)), calls)[[1L]]
    expect_identical(as.character(m$scheduler$argument_vector), as.character(call_rec$argv))
    expect_equal(sum(call_rec$argv == "-q"), 1L)
    expect_true("x=FLAGS:ADVRES:bench" %in% call_rec$argv)
    expect_true("feature=avx2" %in% call_rec$argv)
    expect_identical(call_rec$argv[match("-A", call_rec$argv) + 1L], "env_pbs_acct")
    # PBS_ACCOUNT was unset in qsub child environment after explicit CLI resolution
    expect_length(call_rec$sched_env, 0L)
  }

  # Nested child submission on PBS via inst/submit_job.R
  pp_ctrl <- tracked[tracked$stage == "postprocess" & tracked$job_role == "controller", , drop = FALSE]
  pp_manifest <- jsonlite::read_json(pp_ctrl$job_manifest_path[[1L]], simplifyVector = TRUE)
  # Exercise the actual wrapper export, not a substitute value from SQLite.
  argv <- pp_manifest$scheduler$argument_vector
  expect_false(any(grepl("sched_args=", argv, fixed = TRUE)))
  setup <- grep("^export sched_args=", readLines(pp_manifest$execution$script), value = TRUE)
  expect_length(setup, 1L)
  parent_options <- system2("bash", c("-c", shQuote(paste(setup, '&& echo "$sched_args"'))), stdout = TRUE)
  runtime <- pp_manifest$execution$runtime
  child_script <- file.path(root, "postprocess_image.pbs")
  writeLines("#!/bin/bash\nexit 0", child_script)
  withr::local_envvar(c(
    BG_RUNTIME_BUNDLE = runtime$directory,
    BG_RUNTIME_LIBRARY = runtime$library,
    BG_RUNTIME_SOURCE = if (is.null(runtime$source)) "" else runtime$source,
    BG_RUNTIME_LOADER = runtime$loader,
    pkg_dir = runtime$helpers
  ))
  child_out <- system2(
    file.path(R.home("bin"), "Rscript"),
    c(
      shQuote(file.path(runtime$helpers, "submit_job.R")),
      "--script", shQuote(child_script),
      "--scheduler", "torque",
      "--sqlite_db", shQuote(cfg$metadata$sqlite_db),
      "--sequence_id", shQuote(run$run_id),
      "--contract_directory", shQuote(dirname(dirname(pp_ctrl$job_manifest_path[[1L]]))),
      "--scheduler_options", shQuote(parent_options),
      "--array", "0-2%2",
      "--stage", "postprocess",
      "--stream", "clean",
      "--sub_id", "01",
      "--job_role", "array",
      "--job_name", "postprocess_clean_array",
      "--stdout_log", shQuote(file.path(cfg$metadata$log_directory, "sub-01", "arr.out")),
      "--stderr_log", shQuote(file.path(cfg$metadata$log_directory, "sub-01", "arr.err")),
      "--parent_job_id", as.character(pp_ctrl$job_id[[1L]]),
      "--child_level", "2"
    ),
    stdout = TRUE, stderr = TRUE
  )
  expect_null(attr(child_out, "status"), info = paste(child_out, collapse = "\n"))
  child_jid <- tail(child_out[nzchar(child_out)], 1L)
  calls <- read_recorded_calls(rec$log_file)
  child_call <- Filter(function(c) identical(c$job_id, sub("\\..*$", "", child_jid)), calls)[[1L]]$argv
  expect_equal(sum(child_call == "-q"), 1L)
  expect_identical(child_call[match("-q", child_call) + 1L], "general")
  expect_true("x=FLAGS:ADVRES:bench" %in% child_call)
  expect_equal(sum(child_call == "-N"), 1L)
  expect_identical(child_call[match("-N", child_call) + 1L], "postprocess_clean_array")
  expect_identical(child_call[match("-t", child_call) + 1L], "0-2%2")
})

test_that("scheduler options preserve repetitions, precedence and job acknowledgements", {
  env <- c(SBATCH_GRES = "gpu:8", SBATCH_MEM_PER_GPU = "2g", SBATCH_DEPENDENCY = "afterok:1")
  res <- normalize_submission_sched_args("-vv --gres=gpu:2 --mem=8g", "slurm", env = env)
  expect_setequal(res$conflicting_env_vars, names(env))
  expect_identical(sum(res$args == "--verbose"), 2L)
  expect_setequal(res$args, c("--verbose", "--gres=gpu:2", "--mem=8g"))
  gpu <- normalize_submission_sched_args("--mem=8g --mem-per-gpu=4g", "slurm", env = character())
  expect_identical(gpu$args, "--mem-per-gpu=4g")
  for (bad in c("-p --dependency=afterok:1", "--partition=", "--time ''")) {
    expect_error(normalize_submission_sched_args(bad, "slurm"), "Missing value")
  }
  expect_error(normalize_submission_sched_args("-q -v X=1", "torque"), "Missing value")
  for (bad in c("-z", "-I", "-Vz", "-W block=true", "-Wgroup_list=lab,block=TRUE")) {
    expect_error(normalize_submission_sched_args(bad, "torque"), "controller-owned")
  }
  expect_identical(normalize_submission_sched_args("-Vh", "torque", env = character())$args,
                   normalize_submission_sched_args("-V -h", "torque", env = character())$args)
  expect_identical(normalize_submission_sched_args("-W block=false", "torque", env = character())$args,
                   c("-W", "block=false"))
  for (bad in c("-Q", "--quiet", "--test-only", "--wait")) {
    expect_error(normalize_submission_sched_args(bad, "slurm"), "controller-owned")
  }
})
