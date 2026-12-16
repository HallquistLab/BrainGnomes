test_that("container_tmp defaults, path resolution, serialization, and rebasing work", {
  root <- tempfile("ctmp_cfg_")
  dir.create(root, recursive = TRUE)
  on.exit(unlink(root, recursive = TRUE, force = TRUE), add = TRUE)
  root_norm <- normalizePath(root, winslash = "/", mustWork = TRUE)

  scfg <- list(
    metadata = list(
      project_name = "ctmp_proj",
      project_directory = ".",
      scratch_directory = "work/scratch",
      log_directory = "logs",
      bids_directory = "bids",
      fmriprep_directory = "fmriprep",
      templateflow_home = "templates"
    ),
    compute_environment = list(
      scheduler = "slurm"
    )
  )

  resolved <- resolve_project_paths(scfg, base_directory = root_norm)
  ctmp_default <- resolve_container_tmp_config(resolved, require_writable = FALSE)
  expect_identical(ctmp_default$mount_target, "/ctmp")
  expect_identical(
    ctmp_default$host_directory,
    file.path(root_norm, "work/scratch/container_tmp")
  )

  # Relative explicit container_tmp_directory resolves against project root and serializes back
  scfg$compute_environment$container_tmp_directory <- "custom_ctmp"
  scfg$compute_environment$container_tmp_mount <- "/bg_tmp"
  resolved_custom <- resolve_project_paths(scfg, base_directory = root_norm)
  expect_identical(
    resolved_custom$compute_environment$container_tmp_directory,
    file.path(root_norm, "custom_ctmp")
  )
  expect_identical(resolved_custom$compute_environment$container_tmp_mount, "/bg_tmp")

  yaml_path <- file.path(root_norm, "project_config.yaml")
  payload <- project_config_payload(resolved_custom, yaml_path)
  expect_identical(payload$compute_environment$container_tmp_directory, "custom_ctmp")
  expect_identical(payload$compute_environment$container_tmp_mount, "/bg_tmp")

  # Rebase template updates project-contained container_tmp_directory while keeping mount intact
  new_root <- tempfile("ctmp_rebase_")
  dir.create(new_root, recursive = TRUE)
  on.exit(unlink(new_root, recursive = TRUE, force = TRUE), add = TRUE)
  new_root_norm <- normalizePath(new_root, winslash = "/", mustWork = TRUE)

  rebased <- rebase_project_template(
    resolved_custom,
    new_root_norm,
    default_dirs = c(
      dicom_directory = "dicoms",
      bids_directory = "bids",
      fmriprep_directory = "fmriprep",
      mriqc_directory = "mriqc",
      postproc_directory = "postproc",
      rois_directory = "rois",
      log_directory = "logs",
      scratch_directory = "work",
      templateflow_home = "templates"
    )
  )
  expect_identical(
    rebased$compute_environment$container_tmp_directory,
    file.path(new_root_norm, "custom_ctmp")
  )
  expect_identical(rebased$compute_environment$container_tmp_mount, "/bg_tmp")

  # setup_compute_environment prompts and stores both fields
  scfg_setup <- list(
    metadata = list(project_directory = root_norm, scratch_directory = file.path(root_norm, "work")),
    compute_environment = list(
      scheduler = "slurm"
    )
  )
  answers <- c(file.path(root_norm, "alt_ctmp"), "/my_ctmp")
  ans_idx <- 0L
  out_setup <- testthat::with_mocked_bindings(
    prompt_input = function(...) {
      ans_idx <<- ans_idx + 1L
      answers[[ans_idx]]
    },
    setup_compute_environment(scfg_setup, fields = c(
      "compute_environment/container_tmp_directory",
      "compute_environment/container_tmp_mount"
    ))
  )
  expect_identical(out_setup$compute_environment$container_tmp_directory, file.path(root_norm, "alt_ctmp"))
  expect_identical(out_setup$compute_environment$container_tmp_mount, "/my_ctmp")
})

test_that("validate_container_tmp_mount rejects unsafe roots, bad syntax, long paths, and bind collisions", {
  expect_identical(validate_container_tmp_mount(NULL), "/ctmp")
  expect_identical(validate_container_tmp_mount("/ctmp/"), "/ctmp")
  expect_identical(validate_container_tmp_mount("/bg_tmp"), "/bg_tmp")

  # Relative, root, traversal, unsafe chars, too long
  expect_error(validate_container_tmp_mount("ctmp"), "absolute POSIX path")
  expect_error(validate_container_tmp_mount("/"), "cannot be the filesystem root")
  expect_error(validate_container_tmp_mount("/ctmp/../escape"), "traversal")
  expect_error(validate_container_tmp_mount("/ctmp/."), "traversal")
  expect_error(validate_container_tmp_mount("/ctmp:ro"), "unsafe characters")
  expect_error(validate_container_tmp_mount("/c tmp"), "unsafe characters")
  expect_error(validate_container_tmp_mount(paste0("/", strrep("a", 33L))), "too long")

  for (bad in c("/comma,x", "/glob*", "/semi;colon", paste0("/", strrep("\u754c", 31L)))) {
    expect_error(validate_container_tmp_mount(bad), "unsafe characters")
  }
  for (bad in c("/tmp/x,y", "/tmp/x:y", "/tmp/x\ny")) {
    expect_error(check_container_host_path(bad), "bind or export separators")
  }

  # Unsafe system paths including /tmp and /var/tmp
  for (bad in c("/tmp", "/tmp/sub", "/var", "/var/tmp", "/etc", "/usr", "/usr/local",
                "/opt/tmp", "/home/user", "/dev/shm", "/proc", "/sys", "/run", "/mnt/tmp")) {
    expect_error(validate_container_tmp_mount(bad), "unsafe system path", info = bad)
  }

  # Collisions with required binds (exact, parent, child, and host:dest bind spec)
  expect_error(
    validate_container_tmp_mount("/ctmp", bind_paths = c("/data/bids", "/ctmp")),
    "collides"
  )
  expect_error(
    validate_container_tmp_mount("/ctmp/sub", bind_paths = c("/ctmp")),
    "collides"
  )
  expect_error(
    validate_container_tmp_mount("/ctmp", bind_paths = c("/ctmp/sub")),
    "collides"
  )
  expect_error(
    validate_container_tmp_mount("/ctmp", bind_paths = c("/very/long/host/path:/ctmp:ro")),
    "collides"
  )
  expect_identical(
    validate_container_tmp_mount("/ctmp", bind_paths = c("/ctmp2", "/data/bids:/bids:ro")),
    "/ctmp"
  )
})

test_that("validate_project_config and submission preflight reject bad mount or unwritable container_tmp_directory", {
  skip_on_os("windows")
  skip_if(identical(Sys.info()[["user"]], "root"), "Root ignores directory write permissions")

  root <- tempfile("ctmp_val_")
  dir.create(root, recursive = TRUE)
  on.exit(unlink(root, recursive = TRUE, force = TRUE), add = TRUE)
  root <- normalizePath(root, winslash = "/", mustWork = TRUE)

  ro_dir <- file.path(root, "readonly_tmp")
  dir.create(ro_dir, recursive = TRUE)
  Sys.chmod(ro_dir, mode = "0555")
  on.exit(Sys.chmod(ro_dir, mode = "0755"), add = TRUE)

  make_cfg <- function(ctmp_dir = file.path(root, "scratch", "container_tmp"), ctmp_mount = "/ctmp") {
    structure(list(
      metadata = list(
        project_name = "val_proj",
        project_directory = root,
        dicom_directory = file.path(root, "dicoms"),
        bids_directory = file.path(root, "bids"),
        fmriprep_directory = file.path(root, "fmriprep"),
        mriqc_directory = file.path(root, "mriqc"),
        postproc_directory = file.path(root, "postproc"),
        scratch_directory = file.path(root, "scratch"),
        templateflow_home = file.path(root, "templates"),
        log_directory = file.path(root, "logs"),
        sqlite_db = file.path(root, "jobs.sqlite")
      ),
      compute_environment = list(
        scheduler = "slurm",
        container_tmp_directory = ctmp_dir,
        container_tmp_mount = ctmp_mount
      ),
      flywheel_sync = list(enable = FALSE),
      bids_conversion = list(enable = FALSE),
      bids_validation = list(enable = FALSE),
      fmriprep = list(enable = FALSE),
      mriqc = list(enable = FALSE),
      aroma = list(enable = FALSE),
      postprocess = list(enable = FALSE),
      extract_rois = list(enable = FALSE)
    ), class = c("bg_project_cfg", "list"))
  }

  # Invalid mount rejected by validate_project_config
  bad_mount <- make_cfg(ctmp_mount = "/tmp")
  expect_error(ensure_container_tmp_env(bad_mount), "unsafe system path")
  expect_error(ensure_container_tmp_env(bad_mount, c(container_tmp_directory = "/host,bad",
                                                     container_tmp_mount = "/ctmp")), "separators")
  res_bad_mount <- validate_project_config(bad_mount, quiet = TRUE)
  expect_false(isTRUE(res_bad_mount$valid))
  expect_true("compute_environment/container_tmp_mount" %in% res_bad_mount$issues$field)

  # Unwritable container_tmp_directory rejected by validate_project_config and submission preflight
  bad_dir <- make_cfg(ctmp_dir = ro_dir)
  res_bad_dir <- validate_project_config(bad_dir, quiet = TRUE)
  expect_false(isTRUE(res_bad_dir$valid))
  expect_true("compute_environment/container_tmp_directory" %in% res_bad_dir$issues$field)

  issues <- collect_submit_permission_issues(
    bad_dir,
    step_name = "fmriprep",
    sub_id = "01",
    stdout_log = file.path(root, "logs", "sub-01", "fmriprep.out"),
    stderr_log = file.path(root, "logs", "sub-01", "fmriprep.err"),
    sqlite_db = file.path(root, "jobs.sqlite")
  )
  expect_true(any(grepl("container temporary directory", issues, ignore.case = TRUE)))

  # Relative path rejected by assert_absolute_scheduler_paths
  expect_error(
    assert_absolute_scheduler_paths(c(container_tmp_directory = "relative/ctmp")),
    "must be absolute"
  )
  expect_error(
    assert_absolute_scheduler_paths(c(BG_CONTAINER_TMP_ROOT = "relative/ctmp")),
    "must be absolute"
  )
})

test_that("shell helper manages private dirs, long paths, Python Manager sockets, symlink aliases, array isolation, failure retention, and cleanup errors", {
  skip_on_os("windows")
  skip_if(identical(Sys.info()[["user"]], "root"), "Root ignores directory write permissions")

  pkg_inst <- normalizePath(
    system.file(package = "BrainGnomes"),
    winslash = "/",
    mustWork = TRUE
  )
  shell_fn <- file.path(pkg_inst, "shell_functions")
  if (!file.exists(shell_fn)) {
    shell_fn <- normalizePath(testthat::test_path("..", "..", "inst", "shell_functions"), mustWork = TRUE)
  }

  root <- tempfile("ctmp_sh_")
  dir.create(root, recursive = TRUE)
  on.exit(unlink(root, recursive = TRUE, force = TRUE), add = TRUE)
  root <- normalizePath(root, winslash = "/", mustWork = TRUE)

  # 1. Long host path (>120 chars) + compute-node symlink alias + success cleanup + receipt
  physical_base <- file.path(
    root,
    "very_long_cluster_storage_hierarchy_segment_one",
    "very_long_cluster_storage_hierarchy_segment_two",
    "container_tmp_base"
  )
  dir.create(physical_base, recursive = TRUE)
  expect_gt(nchar(physical_base), 120L)

  alias_base <- file.path(root, "compute_node_alias")
  file.symlink(physical_base, alias_base)

  receipt_dir <- file.path(root, "receipts_ok")
  dir.create(receipt_dir, recursive = TRUE)

  probe_script <- file.path(root, "probe_ok.sh")
  writeLines(c(
    "#!/usr/bin/env bash",
    "set -euo pipefail",
    sprintf("source %s", shQuote(shell_fn)),
    "export TMPDIR=$container_tmp_directory SINGULARITY_TMPDIR=''",
    "unset APPTAINER_TMPDIR BG_ACTIVE_CONTAINER_TMP_HOST",
    "bg_container_tmp_prepare /data/bids /data/out",
    "printf 'HOST_DIR=%s\\n' \"$bg_ctmp_host_dir\"",
    "printf 'MOUNT=%s\\n' \"$bg_ctmp_mount\"",
    "printf 'BIND=%s\\n' \"$bg_ctmp_bind\"",
    "printf 'TMPDIR=%s\\n' \"$TMPDIR\"",
    "printf 'APPTAINER_TMPDIR=%s\\n' \"$APPTAINER_TMPDIR\"",
    "printf 'SINGULARITY_TMPDIR=%s\\n' \"$SINGULARITY_TMPDIR\"",
    "printf 'APPTAINERENV_TMPDIR=%s\\n' \"$APPTAINERENV_TMPDIR\"",
    "printf 'SINGULARITYENV_TMPDIR=%s\\n' \"$SINGULARITYENV_TMPDIR\"",
    "printf 'RECEIPT=%s\\n' \"$bg_ctmp_receipt_path\"",
    "echo 'payload-data' > \"$bg_ctmp_host_dir/payload.txt\"",
    "test -f \"$bg_ctmp_host_dir/payload.txt\"",
    "bg_container_tmp_finish 0",
    '[[ "$TMPDIR" == "$container_tmp_directory" && -z "$SINGULARITY_TMPDIR" ]]',
    '[[ -z "${APPTAINER_TMPDIR+x}" && -z "${BG_ACTIVE_CONTAINER_TMP_HOST+x}" ]]',
    'rmdir "$(mktemp -d)"'
  ), probe_script)
  Sys.chmod(probe_script, mode = "0755")

  res_ok <- system2(
    "bash", probe_script, stdout = TRUE, stderr = TRUE,
    env = c(
      paste0("container_tmp_directory=", alias_base),
      "container_tmp_mount=/ctmp",
      paste0("BG_CONTAINER_TMP_RECEIPT_DIR=", receipt_dir),
      "BG_RUN_ID=run123456",
      "BG_ATTEMPT_ID=att987654",
      "SLURM_ARRAY_JOB_ID=445566",
      "SLURM_ARRAY_TASK_ID=3",
      "BG_EXECUTION=exec-ok-1"
    )
  )
  expect_null(attr(res_ok, "status"))
  kv <- function(lines, key) {
    hit <- lines[startsWith(lines, paste0(key, "="))]
    if (!length(hit)) return(NA_character_)
    sub(paste0("^", key, "="), "", hit[[1L]])
  }

  host_dir <- kv(res_ok, "HOST_DIR")
  expect_true(startsWith(host_dir, paste0(physical_base, "/bg-")))
  expect_false(dir.exists(host_dir))
  expect_identical(kv(res_ok, "MOUNT"), "/ctmp")
  expect_identical(kv(res_ok, "BIND"), paste0(host_dir, ":/ctmp"))
  expect_identical(kv(res_ok, "TMPDIR"), host_dir)
  expect_identical(kv(res_ok, "APPTAINER_TMPDIR"), host_dir)
  expect_identical(kv(res_ok, "SINGULARITY_TMPDIR"), host_dir)
  expect_identical(kv(res_ok, "APPTAINERENV_TMPDIR"), "/ctmp")
  expect_identical(kv(res_ok, "SINGULARITYENV_TMPDIR"), "/ctmp")

  receipt_path <- kv(res_ok, "RECEIPT")
  expect_true(file.exists(receipt_path))
  rec <- jsonlite::read_json(receipt_path, simplifyVector = TRUE)
  expect_identical(rec$schema_version, "brain-gnomes-container-tmp-receipt-v1")
  expect_identical(rec$configured_base_directory, alias_base)
  expect_identical(rec$resolved_base_directory, physical_base)
  expect_identical(rec$host_directory, host_dir)
  expect_identical(rec$container_mount, "/ctmp")
  expect_identical(rec$container_tmpdir, "/ctmp")
  expect_identical(as.integer(rec$payload_exit_code), 0L)
  expect_identical(rec$cleanup_action, "removed")
  expect_null(rec$cleanup_error)

  # 2. Python multiprocessing.Manager() socket path under short mount vs failing long host path
  python3 <- Sys.which("python3")
  if (nzchar(python3)) {
    py_dir <- file.path(physical_base, "py_long_host_dir")
    dir.create(py_dir, recursive = TRUE)
    # Create a short mount alias under /tmp (simulating container bind mount `/ctmp`)
    short_mount <- tempfile("bgc", tmpdir = "/tmp")
    file.symlink(py_dir, short_mount)
    on.exit(unlink(short_mount), add = TRUE)
    expect_lt(nchar(short_mount), 32L)

    py_probe <- paste(
      "import multiprocessing, os, tempfile",
      "m = multiprocessing.Manager()",
      "addr = m.address",
      "p = os.path.join(tempfile.gettempdir(), 'probe_write.txt')",
      "with open(p, 'w') as fh: fh.write('ok')",
      "print(addr)",
      "m.shutdown()",
      sep = "\n"
    )
    # Short mount succeeds and places AF_UNIX socket under the short mount
    py_ok <- system2(
      python3, c("-c", shQuote(py_probe)),
      env = c(paste0("TMPDIR=", short_mount)),
      stdout = TRUE, stderr = TRUE
    )
    expect_null(attr(py_ok, "status"))
    expect_true(any(startsWith(py_ok, paste0(short_mount, "/"))))
    expect_true(all(nchar(py_ok) < 104L))
    expect_true(file.exists(file.path(py_dir, "probe_write.txt")))

    # Same Manager call directly against the >120-char host path either fails
    # with AF_UNIX path-too-long (Python <=3.11) or escapes the bind to /tmp (Python 3.12+)
    py_fail <- suppressWarnings(system2(
      python3, c("-c", shQuote(py_probe)),
      env = c(paste0("TMPDIR=", py_dir)),
      stdout = TRUE, stderr = TRUE
    ))
    failed_or_escaped <- (!is.null(attr(py_fail, "status")) && attr(py_fail, "status") != 0L) ||
      !any(startsWith(py_fail, paste0(py_dir, "/")))
    expect_true(failed_or_escaped)
  }

  # 3. Concurrent array tasks (Slurm & PBS) isolate directories and clean only their own
  arr_base <- file.path(root, "array_base")
  dir.create(arr_base, recursive = TRUE)
  arr_script <- file.path(root, "array_worker.sh")
  writeLines(c(
    "#!/usr/bin/env bash",
    "set -euo pipefail",
    sprintf("source %s", shQuote(shell_fn)),
    "bg_container_tmp_prepare /data/bids",
    "echo \"task=${TASK_LABEL}\" > \"$bg_ctmp_host_dir/marker\"",
    "printf '%s\\n' \"$bg_ctmp_host_dir\" > \"$OUT_FILE\"",
    "if [[ \"${CLEAN_SELF:-1}\" == 1 ]]; then",
    "  bg_container_tmp_finish 0",
    "fi"
  ), arr_script)
  Sys.chmod(arr_script, mode = "0755")

  # Keep task 0 active (not cleaned yet), run tasks 1..3 (Slurm) & PBS task 2 that clean themselves
  out0 <- file.path(root, "task0.out")
  r0 <- system2("bash", arr_script, stdout = TRUE, stderr = TRUE, env = c(
    paste0("container_tmp_directory=", arr_base),
    "SLURM_ARRAY_JOB_ID=900", "SLURM_ARRAY_TASK_ID=0",
    "TASK_LABEL=t0", paste0("OUT_FILE=", out0), "CLEAN_SELF=0"
  ))
  expect_null(attr(r0, "status"))
  dir0 <- readLines(out0, n = 1L)
  expect_true(dir.exists(dir0))

  other_dirs <- character()
  for (tid in c("1", "2", "3")) {
    out_i <- file.path(root, paste0("task", tid, ".out"))
    ri <- system2("bash", arr_script, stdout = TRUE, stderr = TRUE, env = c(
      paste0("container_tmp_directory=", arr_base),
      "SLURM_ARRAY_JOB_ID=900", paste0("SLURM_ARRAY_TASK_ID=", tid),
      paste0("TASK_LABEL=t", tid), paste0("OUT_FILE=", out_i), "CLEAN_SELF=1"
    ))
    expect_null(attr(ri, "status"))
    other_dirs <- c(other_dirs, readLines(out_i, n = 1L))
  }
  out_pbs <- file.path(root, "task_pbs.out")
  rpbs <- system2("bash", arr_script, stdout = TRUE, stderr = TRUE, env = c(
    paste0("container_tmp_directory=", arr_base),
    "PBS_JOBID=777.pbs", "PBS_ARRAYID=4",
    "TASK_LABEL=pbs4", paste0("OUT_FILE=", out_pbs), "CLEAN_SELF=1"
  ))
  expect_null(attr(rpbs, "status"))
  other_dirs <- c(other_dirs, readLines(out_pbs, n = 1L))

  expect_identical(length(unique(c(dir0, other_dirs))), 5L)
  expect_true(dir.exists(dir0))
  expect_true(file.exists(file.path(dir0, "marker")))
  expect_true(all(!dir.exists(other_dirs)))

  # 4. Unwritable host base and mount collision fail loudly before container launch
  ro_base <- file.path(root, "ro_base")
  dir.create(ro_base, recursive = TRUE)
  Sys.chmod(ro_base, mode = "0555")
  on.exit(Sys.chmod(ro_base, mode = "0755"), add = TRUE)

  fail_prep_script <- file.path(root, "fail_prep.sh")
  writeLines(c(
    "#!/usr/bin/env bash",
    "set -euo pipefail",
    sprintf("source %s", shQuote(shell_fn)),
    "bg_container_tmp_prepare \"$@\""
  ), fail_prep_script)
  Sys.chmod(fail_prep_script, mode = "0755")

  res_ro <- suppressWarnings(system2(
    "bash", c(fail_prep_script, "/data/bids"),
    env = c(paste0("container_tmp_directory=", ro_base), "container_tmp_mount=/ctmp"),
    stdout = TRUE, stderr = TRUE
  ))
  expect_true(!is.null(attr(res_ro, "status")) && attr(res_ro, "status") != 0L)
  expect_true(any(grepl("not a writable directory", res_ro)))

  res_col <- suppressWarnings(system2(
    "bash", c(fail_prep_script, "/host/path:/ctmp"),
    env = c(paste0("container_tmp_directory=", arr_base), "container_tmp_mount=/ctmp"),
    stdout = TRUE, stderr = TRUE
  ))
  expect_true(!is.null(attr(res_col, "status")) && attr(res_col, "status") != 0L)
  expect_true(any(grepl("collides with required bind path", res_col)))

  # 5. Failure exit and signalled job retain directory & record disposition in receipt
  rec_fail_dir <- file.path(root, "receipts_fail")
  dir.create(rec_fail_dir, recursive = TRUE)

  fail_payload_script <- file.path(root, "fail_payload.sh")
  writeLines(c(
    "#!/usr/bin/env bash",
    "set -euo pipefail",
    sprintf("source %s", shQuote(shell_fn)),
    "bg_container_tmp_prepare /data/bids",
    "echo 'keep-me' > \"$bg_ctmp_host_dir/debug.log\"",
    "printf 'HOST_DIR=%s\\nRECEIPT=%s\\n' \"$bg_ctmp_host_dir\" \"$bg_ctmp_receipt_path\"",
    "bg_container_tmp_finish 7",
    "exit 7"
  ), fail_payload_script)
  Sys.chmod(fail_payload_script, mode = "0755")

  res_fail <- suppressWarnings(system2(
    "bash", fail_payload_script, stdout = TRUE, stderr = TRUE,
    env = c(
      paste0("container_tmp_directory=", arr_base),
      paste0("BG_CONTAINER_TMP_RECEIPT_DIR=", rec_fail_dir),
      "BG_EXECUTION=exec-fail"
    )
  ))
  expect_identical(attr(res_fail, "status"), 7L)
  fail_host <- kv(res_fail, "HOST_DIR")
  expect_true(dir.exists(fail_host))
  expect_true(file.exists(file.path(fail_host, "debug.log")))
  rec_f <- jsonlite::read_json(kv(res_fail, "RECEIPT"), simplifyVector = TRUE)
  expect_identical(rec_f$cleanup_action, "retained")
  expect_identical(as.integer(rec_f$payload_exit_code), 7L)

  # Signalled job via trap_job_failure retains directory & records signal
  sig_script <- file.path(root, "sig_job.sh")
  writeLines(c(
    "#!/usr/bin/env bash",
    "set -euo pipefail",
    sprintf("source %s", shQuote(shell_fn)),
    "complete_file=\"$TEST_COMPLETE\"",
    "trap 'trap_job_failure fmriprep SIGTERM' TERM",
    "bg_container_tmp_prepare /data/bids",
    "echo 'sig-data' > \"$bg_ctmp_host_dir/sig.txt\"",
    "printf 'HOST_DIR=%s\\nRECEIPT=%s\\n' \"$bg_ctmp_host_dir\" \"$bg_ctmp_receipt_path\"",
    "kill -TERM $$"
  ), sig_script)
  Sys.chmod(sig_script, mode = "0755")

  res_sig <- suppressWarnings(system2(
    "bash", sig_script, stdout = TRUE, stderr = TRUE,
    env = c(
      paste0("container_tmp_directory=", arr_base),
      paste0("BG_CONTAINER_TMP_RECEIPT_DIR=", rec_fail_dir),
      paste0("TEST_COMPLETE=", file.path(root, ".sig_complete")),
      "BG_EXECUTION=exec-sig"
    )
  ))
  expect_identical(attr(res_sig, "status"), 1L)
  sig_host <- kv(res_sig, "HOST_DIR")
  expect_true(dir.exists(sig_host))
  expect_true(file.exists(file.path(sig_host, "sig.txt")))
  rec_s <- jsonlite::read_json(kv(res_sig, "RECEIPT"), simplifyVector = TRUE)
  expect_identical(rec_s$cleanup_action, "retained")
  expect_identical(rec_s$signal, "SIGTERM")

  # 6. Cleanup error on payload success reports error separately without changing exit 0
  lock_base <- file.path(root, "cleanup_err_base")
  dir.create(lock_base, recursive = TRUE)
  rec_err_dir <- file.path(root, "receipts_cleanup_err")
  dir.create(rec_err_dir, recursive = TRUE)

  cleanup_err_script <- file.path(root, "cleanup_err.sh")
  writeLines(c(
    "#!/usr/bin/env bash",
    "set -euo pipefail",
    sprintf("source %s", shQuote(shell_fn)),
    "bg_container_tmp_prepare /data/bids",
    "printf 'HOST_DIR=%s\\nRECEIPT=%s\\n' \"$bg_ctmp_host_dir\" \"$bg_ctmp_receipt_path\"",
    "chmod 500 \"$bg_ctmp_resolved_base\"",
    "bg_container_tmp_finish 0",
    "exit 0"
  ), cleanup_err_script)
  Sys.chmod(cleanup_err_script, mode = "0755")

  res_cerr <- system2(
    "bash", cleanup_err_script, stdout = TRUE, stderr = TRUE,
    env = c(
      paste0("container_tmp_directory=", lock_base),
      paste0("BG_CONTAINER_TMP_RECEIPT_DIR=", rec_err_dir),
      "BG_EXECUTION=exec-cerr"
    )
  )
  Sys.chmod(lock_base, mode = "0755")
  expect_null(attr(res_cerr, "status"))
  expect_true(any(grepl("cleanup failed \\(payload status 0 preserved\\)", res_cerr)))
  rec_ce <- jsonlite::read_json(kv(res_cerr, "RECEIPT"), simplifyVector = TRUE)
  expect_identical(rec_ce$cleanup_action, "cleanup_failed")
  expect_identical(as.integer(rec_ce$payload_exit_code), 0L)
  expect_true(nzchar(rec_ce$cleanup_error))
})

test_that("all HPC container scripts (Slurm and PBS) bind /ctmp, pass both TMPDIR prefixes, avoid host /tmp growth, and clean up", {
  skip_on_os("windows")

  pkg_dir <- normalizePath(
    system.file(package = "BrainGnomes"),
    winslash = "/",
    mustWork = TRUE
  )
  if (!file.exists(file.path(pkg_dir, "shell_functions"))) {
    pkg_dir <- normalizePath(testthat::test_path("..", "..", "inst"), mustWork = TRUE)
  }

  root <- tempfile("ctmp_scripts_")
  dir.create(root, recursive = TRUE)
  on.exit(unlink(root, recursive = TRUE, force = TRUE), add = TRUE)
  root <- normalizePath(root, winslash = "/", mustWork = TRUE)

  # Build a fake singularity binary that records argv + env, writes through host_dir bound to /ctmp,
  # and honors MOCK_SINGULARITY_EXIT
  bin_dir <- file.path(root, "bin")
  dir.create(bin_dir, recursive = TRUE)
  fake_sing <- file.path(bin_dir, "singularity")
  writeLines(c(
    "#!/usr/bin/env bash",
    "set -euo pipefail",
    "cap=\"${MOCK_CAPTURE_FILE}\"",
    "{",
    "  printf 'ARGS=%s\\n' \"$*\"",
    "  printf 'TMPDIR=%s\\n' \"${TMPDIR:-}\"",
    "  printf 'APPTAINER_TMPDIR=%s\\n' \"${APPTAINER_TMPDIR:-}\"",
    "  printf 'SINGULARITY_TMPDIR=%s\\n' \"${SINGULARITY_TMPDIR:-}\"",
    "  printf 'APPTAINERENV_TMPDIR=%s\\n' \"${APPTAINERENV_TMPDIR:-}\"",
    "  printf 'SINGULARITYENV_TMPDIR=%s\\n' \"${SINGULARITYENV_TMPDIR:-}\"",
    "  printf 'APPTAINERENV_TEMPLATEFLOW_HOME=%s\\n' \"${APPTAINERENV_TEMPLATEFLOW_HOME:-}\"",
    "  printf 'SINGULARITYENV_TEMPLATEFLOW_HOME=%s\\n' \"${SINGULARITYENV_TEMPLATEFLOW_HOME:-}\"",
    "  printf 'APPTAINERENV_FS_LICENSE=%s\\n' \"${APPTAINERENV_FS_LICENSE:-}\"",
    "  printf 'SINGULARITYENV_FS_LICENSE=%s\\n' \"${SINGULARITYENV_FS_LICENSE:-}\"",
    "} > \"$cap\"",
    "# Simulate writing inside container TMPDIR through the host bind directory",
    "if [[ -n \"${TMPDIR:-}\" && -d \"${TMPDIR}\" ]]; then",
    "  echo 'container-scratch' > \"${TMPDIR}/sim_write.tmp\"",
    "fi",
    'if [[ -n "${heudiconv_container:-}" && -z "${MOCK_EMPTY_CONVERSION:-}" ]]; then',
    '  echo image > "sub-${sub_id}_T1w.nii.gz"',
    "fi",
    "# For fsaverage_setup, create the expected destination dir when cp is invoked",
    "if [[ -n \"${MOCK_FSAVG_DEST:-}\" ]]; then",
    "  mkdir -p \"${MOCK_FSAVG_DEST}\"",
    "fi",
    'if [[ -n "${MOCK_SUCCESS_TOKEN:-}" ]]; then echo "$MOCK_SUCCESS_TOKEN"; fi',
    "exit \"${MOCK_SINGULARITY_EXIT:-0}\""
  ), fake_sing)
  Sys.chmod(fake_sing, mode = "0755")

  # Shared fixture dirs/files
  ctmp_base <- file.path(root, "very_long_scratch_directory_name_for_bind_test", "container_tmp")
  dir.create(ctmp_base, recursive = TRUE)
  scratch <- file.path(root, "scratch")
  bids_dir <- file.path(root, "bids")
  dicom_dir <- file.path(root, "dicoms", "sub-01")
  mrproc_dir <- file.path(root, "fmriprep")
  mriqc_dir <- file.path(root, "mriqc")
  tf_dir <- file.path(root, "templateflow")
  dir.create(scratch, recursive = TRUE)
  dir.create(file.path(bids_dir, "sub-01"), recursive = TRUE)
  dir.create(dicom_dir, recursive = TRUE)
  dir.create(file.path(mrproc_dir, "sub-01", "func"), recursive = TRUE)
  writeLines("bold", file.path(mrproc_dir, "sub-01", "func", "sub-01_task-rest_space-MNI152NLin6Asym_res-2_desc-preproc_bold.nii.gz"))
  dir.create(mriqc_dir, recursive = TRUE)
  dir.create(tf_dir, recursive = TRUE)

  fake_img <- file.path(root, "img.sif")
  writeLines("sif", fake_img)
  fake_heur <- file.path(root, "heuristic.py")
  writeLines("# heuristic", fake_heur)
  fake_lic <- file.path(root, "license.txt")
  writeLines("lic", fake_lic)
  noop_upd <- file.path(root, "noop_upd.R")
  writeLines("# no-op status helper for container script harness", noop_upd)

  read_kv <- function(path) {
    lines <- readLines(path, warn = FALSE)
    out <- list()
    for (ln in lines) {
      idx <- regexpr("=", ln, fixed = TRUE)[[1L]]
      if (idx > 0L) out[[substr(ln, 1L, idx - 1L)]] <- substring(ln, idx + 1L)
    }
    out
  }

  run_case <- function(script_name, extra_env = character(), check_tf = FALSE, check_fslic = FALSE) {
    cap <- tempfile("cap_", tmpdir = root, fileext = ".txt")
    rec_dir <- tempfile("rec_", tmpdir = root)
    dir.create(rec_dir, recursive = TRUE)
    node_tmp <- tempfile("nodetmp_", tmpdir = root)
    dir.create(node_tmp, recursive = TRUE)
    before_tmp <- list.files(node_tmp, all.files = TRUE, no.. = TRUE)

    env <- c(
      paste0("PATH=", bin_dir, ":", Sys.getenv("PATH")),
      paste0("TMPDIR=", node_tmp),
      paste0("pkg_dir=", pkg_dir),
      paste0("container_tmp_directory=", ctmp_base),
      "container_tmp_mount=/ctmp",
      paste0("BG_CONTAINER_TMP_RECEIPT_DIR=", rec_dir),
      paste0("MOCK_CAPTURE_FILE=", cap),
      "MOCK_SINGULARITY_EXIT=0",
      "SLURM_JOB_ID=501",
      "SLURM_MEM_PER_NODE=8192",
      "SLURM_JOB_CPUS_PER_NODE=2",
      "PBS_JOBID=501.pbs",
      paste0("PBS_O_WORKDIR=", root),
      paste0("stdout_log=", file.path(root, paste0(script_name, ".out"))),
      paste0("stderr_log=", file.path(root, paste0(script_name, ".err"))),
      paste0("complete_file=", file.path(root, paste0(".", script_name, "_complete"))),
      paste0("upd_job_status_path=", noop_upd),
      "sqlite_db=",
      extra_env
    )

    script_path <- file.path(pkg_dir, "hpc_scripts", script_name)
    out <- system2("bash", shQuote(script_path), env = env, stdout = TRUE, stderr = TRUE)
    expect_null(attr(out, "status"), info = paste(script_name, paste(out, collapse = "\n")))
    expect_true(file.exists(cap), info = script_name)

    kv <- read_kv(cap)
    expect_true(grepl("--cleanenv", kv$ARGS, fixed = TRUE), info = script_name)
    expect_true(grepl("--containall", kv$ARGS, fixed = TRUE), info = script_name)
    expect_true(grepl(paste0(kv$TMPDIR, ":/ctmp"), kv$ARGS, fixed = TRUE), info = script_name)
    expect_true(startsWith(kv$TMPDIR, paste0(ctmp_base, "/bg-")), info = script_name)
    expect_identical(kv$APPTAINER_TMPDIR, kv$TMPDIR, info = script_name)
    expect_identical(kv$SINGULARITY_TMPDIR, kv$TMPDIR, info = script_name)
    expect_identical(kv$APPTAINERENV_TMPDIR, "/ctmp", info = script_name)
    expect_identical(kv$SINGULARITYENV_TMPDIR, "/ctmp", info = script_name)
    if (check_tf) {
      expect_true(nzchar(kv$APPTAINERENV_TEMPLATEFLOW_HOME), info = script_name)
      expect_identical(kv$SINGULARITYENV_TEMPLATEFLOW_HOME, kv$APPTAINERENV_TEMPLATEFLOW_HOME, info = script_name)
    }
    if (check_fslic) {
      expect_true(nzchar(kv$APPTAINERENV_FS_LICENSE), info = script_name)
      expect_identical(kv$SINGULARITYENV_FS_LICENSE, kv$APPTAINERENV_FS_LICENSE, info = script_name)
    }

    # Node /tmp did not absorb container scratch growth
    after_tmp <- list.files(node_tmp, all.files = TRUE, no.. = TRUE)
    expect_identical(after_tmp, before_tmp, info = script_name)

    # Owned container temp directory was cleaned on success and receipt recorded both paths
    expect_false(dir.exists(kv$TMPDIR), info = script_name)
    receipts <- list.files(rec_dir, pattern = "^container-tmp-.*\\.json$", full.names = TRUE)
    expect_gte(length(receipts), 1L)
    rec <- jsonlite::read_json(receipts[[1L]], simplifyVector = TRUE)
    expect_identical(rec$host_directory, kv$TMPDIR)
    expect_identical(rec$container_mount, "/ctmp")
    expect_identical(rec$cleanup_action, "removed")

    if (startsWith(script_name, "bids_conversion_subject")) {
      # A successful exit with no image must not release dependent jobs.
      marker <- file.path(root, paste0(".", script_name, "_complete"))
      expect_true(file.exists(marker))
      unlink(c(marker, receipts))
      empty <- suppressWarnings(system2("bash", shQuote(script_path), stdout = TRUE, stderr = TRUE,
        env = c(env, "MOCK_EMPTY_CONVERSION=1", "ses_id=empty")))
      expect_identical(attr(empty, "status"), 1L, info = paste(empty, collapse = "\n"))
      expect_false(file.exists(marker))
      retained <- jsonlite::read_json(list.files(rec_dir, pattern = "[.]json$", full.names = TRUE)[1L])
      expect_equal(retained$payload_exit_code, 0)
      expect_equal(retained$application_status, 1)
      expect_identical(retained$cleanup_action, "retained")
    }

    if (startsWith(script_name, "prefetch_templates")) {
      unlink(cap)
      before <- list.files(ctmp_base)
      preview <- system2("bash", shQuote(script_path), env = c(env, "debug_pipeline=1"),
                         stdout = TRUE, stderr = TRUE)
      expect_null(attr(preview, "status"), info = paste(preview, collapse = "\n"))
      expect_false(file.exists(cap))
      expect_identical(list.files(ctmp_base), before)
    }

    if (grepl("^(fmriprep|aroma)_subject", script_name)) {
      for (exit_code in c(7L, 0L)) {
        unlink(receipts)
        # Simulate a requeue with a previous success still in the scheduler log.
        stale <- if (startsWith(script_name, "aroma")) "fMRIPost-AROMA" else "fMRIPrep"
        writeLines(paste(stale, "finished successfully!"), file.path(root, paste0(script_name, ".out")))
        # Only one of the log token and the process status indicates success.
        retry_env <- sub("^MOCK_SINGULARITY_EXIT=0$", paste0("MOCK_SINGULARITY_EXIT=", exit_code), env)
        if (exit_code == 0L) retry_env <- retry_env[!startsWith(retry_env, "MOCK_SUCCESS_TOKEN=")]
        retry <- suppressWarnings(system2("bash", shQuote(script_path), env = retry_env,
                                          stdout = TRUE, stderr = TRUE))
        verdict <- as.integer(exit_code == 0L)
        expect_identical(value_or_default(attr(retry, "status"), 0L), verdict, info = script_name)
        receipts <- list.files(rec_dir, pattern = "^container-tmp-.*\\.json$", full.names = TRUE)
        expect_length(receipts, 1L)
        retained <- jsonlite::read_json(receipts[[1L]], simplifyVector = TRUE)
        expect_identical(retained$payload_exit_code, exit_code)
        expect_identical(retained$application_status, verdict)
        expect_identical(retained$cleanup_action, "retained")
        expect_true(dir.exists(retained$host_directory))
      }
    }
  }

  for (suffix in c("sbatch", "pbs")) {
    run_case(
      paste0("bids_conversion_subject.", suffix),
      extra_env = c(
        paste0("heudiconv_container=", fake_img),
        paste0("loc_sub_dicoms=", dicom_dir),
        paste0("loc_bids_root=", bids_dir),
        paste0("heudiconv_heuristic=", fake_heur),
        "sub_id=01",
        "cli_options=--bids"
      )
    )

    run_case(
      paste0("fmriprep_subject.", suffix),
      extra_env = c(
        paste0("fmriprep_container=", fake_img),
        paste0("loc_bids_root=", bids_dir),
        paste0("loc_mrproc_root=", mrproc_dir),
        paste0("loc_scratch=", scratch),
        paste0("templateflow_home=", tf_dir),
        paste0("fs_license_file=", fake_lic),
        "sub_id=01",
        paste0("cli_options=", shQuote("--participant_label 01")),
        paste0("MOCK_SUCCESS_TOKEN=", shQuote("fMRIPrep finished successfully!"))
      ),
      check_tf = TRUE,
      check_fslic = TRUE
    )

    run_case(
      paste0("mriqc_subject.", suffix),
      extra_env = c(
        paste0("mriqc_container=", fake_img),
        paste0("loc_bids_root=", bids_dir),
        paste0("loc_mriqc_root=", mriqc_dir),
        paste0("loc_scratch=", scratch),
        paste0("templateflow_home=", tf_dir),
        "sub_id=01",
        paste0("cli_options=", shQuote("--participant_label 01"))
      ),
      check_tf = TRUE
    )

    run_case(
      paste0("aroma_subject.", suffix),
      extra_env = c(
        paste0("aroma_container=", fake_img),
        paste0("loc_bids_root=", bids_dir),
        paste0("loc_mrproc_root=", mrproc_dir),
        paste0("loc_scratch=", scratch),
        "sub_id=01",
        paste0("cli_options=", shQuote("--participant_label 01")),
        "aroma_cleanup=0",
        paste0("MOCK_SUCCESS_TOKEN=", shQuote("fMRIPost-AROMA finished successfully!"))
      )
    )

    fsavg_root <- tempfile(paste0("fsavg_", suffix, "_"), tmpdir = root)
    dir.create(fsavg_root, recursive = TRUE)
    run_case(
      paste0("fsaverage_setup.", suffix),
      extra_env = c(
        paste0("fmriprep_container=", fake_img),
        paste0("loc_mrproc_root=", fsavg_root),
        paste0("MOCK_FSAVG_DEST=", file.path(fsavg_root, "sourcedata", "freesurfer", "fsaverage"))
      )
    )

    run_case(
      paste0("prefetch_templates.", suffix),
      extra_env = c(
        paste0("prefetch_container=", fake_img),
        paste0("prefetch_script=", file.path(pkg_dir, "prefetch_templateflow.py")),
        paste0("templateflow_home=", tf_dir),
        "prefetch_spaces=MNI152NLin2009cAsym",
        paste0("prefetch_summary_file=", file.path(root, paste0("summary_", suffix, ".json"))),
        paste0("prefetch_manifest_file=", file.path(root, paste0("manifest_", suffix, ".json"))),
        paste0("prefetch_state_file=", file.path(root, paste0("state_", suffix, ".dcf")))
      ),
      check_tf = TRUE
    )
  }
})

test_that("prefetch preserves literal arguments and environment values through the shell", {
  skip_on_os("windows")
  runtime <- file.path(withr::local_tempdir(), "test runtime")
  writeLines(c("#!/bin/sh", 'printf "%s\\n" "$TMPDIR" "$@"'), runtime)
  Sys.chmod(runtime, "0755")
  path <- "/project/worker's scratch $USER"
  args <- c("--output-spaces", "T1w MNI152NLin6Asym", "-B", paste0(path, ":/ctmp"), "", "*")
  observed <- run_prefetch_query_plan_command(runtime, args, c(TMPDIR = path))
  expect_identical(observed, c(path, args))
})

test_that("R container callers (resolve_prefetch_query_plan and run_fsl_command) use private /ctmp binds and cleanup/retention policy", {
  skip_on_os("windows")

  root <- tempfile("ctmp_r_callers_")
  dir.create(root, recursive = TRUE)
  on.exit(unlink(root, recursive = TRUE, force = TRUE), add = TRUE)
  root <- normalizePath(root, winslash = "/", mustWork = TRUE)

  ctmp_base <- file.path(root, "r_ctmp_base")
  rec_dir <- file.path(root, "r_receipts")
  dir.create(ctmp_base, recursive = TRUE)
  dir.create(rec_dir, recursive = TRUE)

  # 1. prepare_r_container_tmp + finish_r_container_tmp lifecycle
  old_env <- Sys.getenv(c("BG_CONTAINER_TMP_RECEIPT_DIR", "BG_EXECUTION"), unset = NA_character_)
  on.exit({
    for (nm in names(old_env)) {
      if (is.na(old_env[[nm]])) Sys.unsetenv(nm) else do.call(Sys.setenv, stats::setNames(list(old_env[[nm]]), nm))
    }
  }, add = TRUE)
  Sys.setenv(BG_CONTAINER_TMP_RECEIPT_DIR = rec_dir, BG_EXECUTION = "r-unit-1")

  st_ok <- prepare_r_container_tmp(base_dir = ctmp_base, mount_target = "/ctmp", invocation_label = "unitok")
  expect_true(dir.exists(st_ok$host_dir))
  expect_identical(st_ok$bind_spec, paste0(st_ok$host_dir, ":/ctmp"))
  expect_identical(unname(st_ok$env[["APPTAINERENV_TMPDIR"]]), "/ctmp")
  expect_identical(unname(st_ok$env[["SINGULARITYENV_TMPDIR"]]), "/ctmp")
  finish_r_container_tmp(st_ok, exit_code = 0L)
  expect_false(dir.exists(st_ok$host_dir))
  rec_ok <- jsonlite::read_json(st_ok$receipt_path, simplifyVector = TRUE)
  expect_identical(rec_ok$cleanup_action, "removed")

  st_fail <- prepare_r_container_tmp(base_dir = ctmp_base, mount_target = "/ctmp", invocation_label = "unitfail")
  finish_r_container_tmp(st_fail, exit_code = 2L)
  expect_true(dir.exists(st_fail$host_dir))
  rec_fail <- jsonlite::read_json(st_fail$receipt_path, simplifyVector = TRUE)
  expect_identical(rec_fail$cleanup_action, "retained")
  expect_identical(as.integer(rec_fail$payload_exit_code), 2L)

  # Cleanup refusal on unowned path warns and records cleanup_failed without throwing
  st_unowned <- st_ok
  st_unowned$host_dir <- file.path(root, "not_owned")
  dir.create(st_unowned$host_dir, recursive = TRUE)
  expect_warning(
    rec_unowned <- finish_r_container_tmp(st_unowned, exit_code = 0L),
    "cleanup error"
  )
  expect_identical(rec_unowned$cleanup_action, "cleanup_failed")
  expect_true(dir.exists(st_unowned$host_dir))

  # 2. resolve_prefetch_query_plan passes -B <host>:/ctmp and both TMPDIR & TEMPLATEFLOW prefixes
  fake_img <- file.path(root, "fmriprep.sif")
  fake_script <- file.path(root, "prefetch_templateflow.py")
  tf_home <- file.path(root, "templateflow")
  writeLines("sif", fake_img)
  writeLines("# py", fake_script)
  dir.create(tf_home, recursive = TRUE)

  captured_plan <- list()
  plan_res <- testthat::with_mocked_bindings(
    find_container_runtime = function() "/usr/bin/singularity",
    run_prefetch_query_plan_command = function(runtime, cmd_args, env) {
      captured_plan$cmd_args <<- cmd_args
      captured_plan$env <<- env
      sum_idx <- match("--summary-json", cmd_args)
      if (!is.na(sum_idx) && sum_idx < length(cmd_args)) {
        jsonlite::write_json(
          list(query_signature = "sig123", query_count = 1L, queries = list(list(template = "MNI152NLin2009cAsym"))),
          cmd_args[[sum_idx + 1L]],
          auto_unbox = TRUE
        )
      }
      character(0)
    },
    resolve_prefetch_query_plan(
      container_path = fake_img,
      script_path = fake_script,
      requested_spaces = c("MNI152NLin2009cAsym"),
      templateflow_home = tf_home,
      container_tmp_directory = ctmp_base,
      container_tmp_mount = "/ctmp"
    )
  )
  expect_true(is.list(plan_res))
  expect_identical(plan_res$query_signature, "sig123")
  expect_true("--cleanenv" %in% captured_plan$cmd_args)
  expect_true("--containall" %in% captured_plan$cmd_args)
  expect_true(any(grepl(paste0("^", ctmp_base, "/bg-.*:/ctmp$"), captured_plan$cmd_args)))
  expect_identical(unname(captured_plan$env[["APPTAINERENV_TMPDIR"]]), "/ctmp")
  expect_identical(unname(captured_plan$env[["SINGULARITYENV_TMPDIR"]]), "/ctmp")
  expect_identical(unname(captured_plan$env[["SINGULARITYENV_TEMPLATEFLOW_HOME"]]), tf_home)
  # Verify run_prefetch_query_plan_command formats named env into KEY=VALUE for system2
  fmt_env <- NULL
  testthat::with_mocked_bindings(
    system2 = function(command, args = character(), stdout = TRUE, stderr = TRUE, env = character(), ...) {
      fmt_env <<- env
      character(0)
    },
    .package = "base",
    run_prefetch_query_plan_command("/usr/bin/singularity", c("exec"), captured_plan$env)
  )
  expect_true("APPTAINERENV_TMPDIR=/ctmp" %in% fmt_env)
  expect_true("SINGULARITYENV_TMPDIR=/ctmp" %in% fmt_env)
  # Host dir cleaned after successful plan resolution
  host_bound <- sub(":/ctmp$", "", captured_plan$cmd_args[grepl(":/ctmp$", captured_plan$cmd_args)][[1L]])
  expect_false(dir.exists(host_bound))

  # 3. run_fsl_command binds /ctmp and sets --cleanenv --containall + all 5 TMPDIR vars across all 3 invocations
  ctmp_base <- file.path(ctmp_base, "worker's scratch")
  fsl_bin <- file.path(root, "fsl_mock_bin")
  dir.create(fsl_bin, recursive = TRUE)
  fsl_cap <- file.path(root, "fsl_singularity_calls.log")
  fake_fsl_sing <- file.path(fsl_bin, "singularity")
  writeLines(c(
    "#!/usr/bin/env bash",
    "set -euo pipefail",
    sprintf(
      "printf 'ARGS=%%s|TMPDIR=%%s|ATMP=%%s|STMP=%%s|AETMP=%%s|SETMP=%%s\\n' \"$*\" \"${TMPDIR:-}\" \"${APPTAINER_TMPDIR:-}\" \"${SINGULARITY_TMPDIR:-}\" \"${APPTAINERENV_TMPDIR:-}\" \"${SINGULARITYENV_TMPDIR:-}\" >> %s",
      shQuote(fsl_cap)
    ),
    "if [[ \"$*\" == *\"printenv FSLDIR\"* ]]; then echo '/opt/fsl'; exit \"${MOCK_DIR_EXIT:-0}\"; fi",
    "if [[ \"$*\" == *\"test -f \"* ]]; then exit \"${MOCK_CONF_EXIT:-0}\"; fi",
    "exit \"${MOCK_FSL_EXIT:-0}\""
  ), fake_fsl_sing)
  Sys.chmod(fake_fsl_sing, mode = "0755")

  old_ctmp_env <- Sys.getenv(c("container_tmp_directory", "container_tmp_mount", "PATH", "MOCK_FSL_EXIT"), unset = NA_character_)
  on.exit({
    for (nm in names(old_ctmp_env)) {
      if (is.na(old_ctmp_env[[nm]])) Sys.unsetenv(nm) else do.call(Sys.setenv, stats::setNames(list(old_ctmp_env[[nm]]), nm))
    }
  }, add = TRUE)
  Sys.setenv(
    container_tmp_directory = ctmp_base,
    container_tmp_mount = "/ctmp",
    PATH = paste0(fsl_bin, ":", Sys.getenv("PATH")),
    MOCK_FSL_EXIT = "0"
  )

  rc_fsl <- run_fsl_command("fslmaths in.nii out.nii", fsldir = "/opt/fsl", fsl_img = fake_img, bind_paths = root)
  expect_identical(as.integer(rc_fsl), 0L)
  call_lines <- readLines(fsl_cap, warn = FALSE)
  expect_identical(length(call_lines), 3L)
  expect_length(unique(sub("^.*TMPDIR=([^|]+)\\|.*$", "\\1", call_lines)), 3L)
  for (ln in call_lines) {
    expect_true(grepl("--cleanenv", ln, fixed = TRUE))
    expect_true(grepl("--containall", ln, fixed = TRUE))
    expect_true(grepl(":/ctmp", ln, fixed = TRUE))
    expect_true(grepl("|AETMP=/ctmp|SETMP=/ctmp", ln, fixed = TRUE))
    host_m <- sub("^.*TMPDIR=([^|]+)\\|.*$", "\\1", ln)
    expect_true(startsWith(host_m, paste0(ctmp_base, "/bg-")))
    expect_false(dir.exists(host_m))
  }

  # Failed run_fsl_command retains private temp directory
  unlink(fsl_cap)
  Sys.setenv(MOCK_FSL_EXIT = "5")
  rc_fsl_fail <- suppressWarnings(run_fsl_command(
    "fslmaths in.nii out.nii", fsldir = "/opt/fsl", fsl_img = fake_img,
    bind_paths = root, stop_on_fail = FALSE
  ))
  expect_identical(as.integer(rc_fsl_fail), 5L)
  fail_lines <- readLines(fsl_cap, warn = FALSE)
  fail_host_dir <- sub("^.*TMPDIR=([^|]+)\\|.*$", "\\1", fail_lines[[length(fail_lines)]])
  expect_true(dir.exists(fail_host_dir))

  withr::local_envvar(c(MOCK_DIR_EXIT = "9", MOCK_CONF_EXIT = "8"))
  expect_error(run_fsl_command("fslmaths", fsl_img = fake_img), "Cannot find FSLDIR")
  Sys.setenv(MOCK_DIR_EXIT = "0")
  expect_error(run_fsl_command("fslmaths", fsl_img = fake_img), "invalid")
  records <- lapply(list.files(rec_dir, pattern = "^container-tmp-.*\\.json$", full.names = TRUE),
                    jsonlite::read_json, simplifyVector = TRUE)
  for (code in c(5L, 8L, 9L)) {
    matching <- Filter(function(rec) identical(rec$payload_exit_code, code), records)
    expect_length(matching, 1L)
    expect_identical(matching[[1L]]$cleanup_action, "retained")
    expect_true(dir.exists(matching[[1L]]$host_directory))
  }
})

test_that("worker bundles, job manifests, runtime receipts, provenance, and submit_job.R propagate container_tmp", {
  skip_on_os("windows")

  root <- tempfile("ctmp_bundle_")
  dir.create(root, recursive = TRUE)
  on.exit(unlink(root, recursive = TRUE, force = TRUE), add = TRUE)
  root <- normalizePath(root, winslash = "/", mustWork = TRUE)

  phys_ctmp <- file.path(root, "phys_ctmp")
  dir.create(phys_ctmp, recursive = TRUE)
  alias_ctmp <- file.path(root, "alias_ctmp")
  file.symlink(phys_ctmp, alias_ctmp)

  # 1. Worker bundle exports BG_CONTAINER_TMP_ROOT and BG_CONTAINER_TMP_MOUNT
  bundle_dir <- file.path(root, "runs", "run-ctmp", "c-ctmp-1")
  dir.create(bundle_dir, recursive = TRUE)
  dummy_script <- file.path(root, "payload.sh")
  writeLines(c("#!/usr/bin/env bash", "exit 0"), dummy_script)
  Sys.chmod(dummy_script, mode = "0755")

  contract <- list(
    contract_id = "c-ctmp-1",
    directory = bundle_dir,
    manifest_path = file.path(bundle_dir, "job-manifest.json"),
    stage = "fmriprep",
    unit_key = "fmriprep:01"
  )
  exec_bundle <- prepare_job_execution(
    contract = contract,
    script = dummy_script,
    scheduler = "sbatch",
    env_variables = c(
      container_tmp_directory = alias_ctmp,
      container_tmp_mount = "/ctmp",
      sqlite_db = file.path(root, "jobs.sqlite")
    )
  )
  worker_txt <- paste(readLines(exec_bundle$script, warn = FALSE), collapse = "\n")
  expect_true(grepl("BG_CONTAINER_TMP_ROOT=", worker_txt, fixed = TRUE))
  expect_true(grepl("BG_CONTAINER_TMP_MOUNT=", worker_txt, fixed = TRUE))

  # 2. Job manifest and runtime receipt record configured + compute-node resolved paths
  write_job_manifest(
    contract = contract,
    script = dummy_script,
    scheduler = "slurm",
    scheduler_executable = "sbatch",
    scheduler_args = character(),
    rendered_command = "sbatch worker.sh",
    env_variables = c(
      container_tmp_directory = alias_ctmp,
      container_tmp_mount = "/ctmp"
    ),
    wait_jobs = character(),
    wait_signal = "afterok",
    export_all = FALSE,
    tracking_args = list(
      sequence_id = "run-ctmp",
      unit_key = "fmriprep:01",
      stage = "fmriprep",
      sub_id = "01",
      job_role = "subject",
      attempt = 1L
    )
  )
  manifest <- jsonlite::read_json(contract$manifest_path, simplifyVector = TRUE)
  expect_identical(manifest$execution$container_tmp$host_directory, alias_ctmp)
  expect_identical(manifest$execution$container_tmp$mount_target, "/ctmp")

  old_rt <- Sys.getenv(c("BG_CONTAINER_TMP_ROOT", "BG_CONTAINER_TMP_MOUNT"), unset = NA_character_)
  on.exit({
    for (nm in names(old_rt)) {
      if (is.na(old_rt[[nm]])) Sys.unsetenv(nm) else do.call(Sys.setenv, stats::setNames(list(old_rt[[nm]]), nm))
    }
  }, add = TRUE)
  Sys.setenv(BG_CONTAINER_TMP_ROOT = alias_ctmp, BG_CONTAINER_TMP_MOUNT = "/ctmp")
  rt <- job_runtime_details()
  expect_identical(rt$container_tmp$configured_directory, alias_ctmp)
  expect_identical(rt$container_tmp$resolved_directory, phys_ctmp)
  expect_identical(rt$container_tmp$mount_target, "/ctmp")

  # 3. Provenance records resolved container_tmp settings
  scfg <- structure(list(
    metadata = list(
      project_name = "prov_proj",
      project_directory = root,
      log_directory = file.path(root, "logs"),
      scratch_directory = file.path(root, "scratch"),
      bids_directory = file.path(root, "bids"),
      fmriprep_directory = file.path(root, "fmriprep")
    ),
    compute_environment = list(
      scheduler = "slurm",
      container_tmp_directory = phys_ctmp,
      container_tmp_mount = "/ctmp"
    )
  ), class = c("bg_project_cfg", "list"))
  dir.create(scfg$metadata$log_directory, recursive = TRUE)
  exec_plan <- structure(list(
    steps = c("fmriprep"),
    step_flags = c(fmriprep = TRUE),
    subjects = data.frame(sub_id = "01", ses_id = NA_character_, stringsAsFactors = FALSE),
    subject_filter = NULL,
    postprocess_streams = character(),
    extract_streams = character(),
    work_units = NULL,
    force = FALSE,
    scope_deferred = FALSE,
    scope_status = "resolved",
    deferred_reasons = character(),
    submission_preflight = list(ok = TRUE)
  ), class = c("bg_project_execution", "list"))
  prov <- record_run_provenance(
    scfg = scfg,
    run_id = "run-prov-ctmp",
    execution = exec_plan
  )
  prov_json <- jsonlite::read_json(prov, simplifyVector = TRUE)
  expect_identical(prov_json$container_tmp$host_directory, phys_ctmp)
  expect_identical(prov_json$container_tmp$mount_target, "/ctmp")

  # 4. inst/submit_job.R forwards container_tmp env variables to child jobs
  submit_job_script <- system.file("submit_job.R", package = "BrainGnomes")
  if (!nzchar(submit_job_script) || !file.exists(submit_job_script)) {
    submit_job_script <- normalizePath(testthat::test_path("..", "..", "inst", "submit_job.R"), mustWork = TRUE)
  }
  submit_job_txt <- paste(readLines(submit_job_script, warn = FALSE), collapse = "\n")
  expect_true(grepl("BG_CONTAINER_TMP_ROOT", submit_job_txt, fixed = TRUE))
  expect_true(grepl("BG_CONTAINER_TMP_MOUNT", submit_job_txt, fixed = TRUE))
  expect_true(grepl("container_tmp_directory", submit_job_txt, fixed = TRUE))
  expect_true(grepl("container_tmp_mount", submit_job_txt, fixed = TRUE))
})
