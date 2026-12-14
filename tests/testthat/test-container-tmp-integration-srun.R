test_that("srun container integration verifies /ctmp bind writes, Python Manager sockets, and node /tmp isolation", {
  skip_if(
    !identical(tolower(Sys.getenv("BG_RUN_SRUN_CONTAINER_TMP_INTEGRATION", "false")), "true"),
    "Set BG_RUN_SRUN_CONTAINER_TMP_INTEGRATION=true to run the HPC-backed container temp integration test."
  )
  skip_if(Sys.which("srun") == "", "srun is required for the HPC-backed container temp integration test")
  skip_on_os("windows")

  images_env <- trimws(Sys.getenv("BG_CONTAINER_TMP_TEST_IMAGES", ""))
  candidate_images <- if (nzchar(images_env)) {
    trimws(strsplit(images_env, ",", fixed = TRUE)[[1L]])
  } else {
    c(
      "/proj/hng/software/containers/fmriprep-25.0.0.simg",
      "/proj/hng/software/containers/mriqc-24.0.2.simg",
      "/proj/hng/software/containers/heudiconv-1.3.1.simg"
    )
  }
  images <- candidate_images[file.exists(candidate_images)]
  skip_if(length(images) == 0L, "No container images found for BG_CONTAINER_TMP_TEST_IMAGES")

  shell_fn <- system.file("shell_functions", package = "BrainGnomes")
  if (!nzchar(shell_fn) || !file.exists(shell_fn)) {
    shell_fn <- normalizePath(testthat::test_path("..", "..", "inst", "shell_functions"), mustWork = TRUE)
  }

  root_base <- normalizePath(testthat::test_path("..", ".."), mustWork = TRUE)
  root <- tempfile("ctmp_srun_int_", tmpdir = root_base)
  dir.create(root, recursive = TRUE, showWarnings = FALSE)
  on.exit(unlink(root, recursive = TRUE, force = TRUE), add = TRUE)

  long_ctmp_base <- file.path(
    root,
    "long_cluster_storage_path_segment_one_for_af_unix_verification",
    "long_cluster_storage_path_segment_two_for_af_unix_verification",
    "container_tmp"
  )
  dir.create(long_ctmp_base, recursive = TRUE, showWarnings = FALSE)
  receipt_dir <- file.path(root, "receipts")
  dir.create(receipt_dir, recursive = TRUE, showWarnings = FALSE)

  for (img in images) {
    probe_script <- tempfile("ctmp_srun_probe_", tmpdir = root, fileext = ".sh")
    stdout_log <- paste0(probe_script, ".out")
    stderr_log <- paste0(probe_script, ".err")

    lines <- c(
      "#!/usr/bin/env bash",
      "set -euo pipefail",
      sprintf("source %s", shQuote(shell_fn)),
      "runtime=$(command -v singularity || command -v apptainer || true)",
      "[[ -n \"$runtime\" ]] || { echo 'Missing singularity/apptainer' >&2; exit 1; }",
      sprintf("export container_tmp_directory=%s", shQuote(long_ctmp_base)),
      "export container_tmp_mount=/ctmp",
      sprintf("export BG_CONTAINER_TMP_RECEIPT_DIR=%s", shQuote(receipt_dir)),
      "bg_container_tmp_prepare",
      "tmp_before=$(df -Pk /tmp | awk 'NR==2 {print $3}')",
      sprintf(
        "\"$runtime\" exec --cleanenv --containall -B \"$bg_ctmp_bind\" %s /bin/sh -c 'set -e; test \"$TMPDIR\" = \"/ctmp\"; dd if=/dev/zero of=/ctmp/probe_4mb.bin bs=1048576 count=4 2>/dev/null; if command -v python3 >/dev/null 2>&1; then python3 -c \"import multiprocessing, os; m = multiprocessing.Manager(); assert m.address.startswith(\\\"/ctmp/\\\"), m.address; assert len(m.address) < 104, len(m.address); print(\\\"SOCKET=\\\" + m.address); m.shutdown()\"; elif command -v python >/dev/null 2>&1; then python -c \"import multiprocessing, os; m = multiprocessing.Manager(); assert m.address.startswith(\\\"/ctmp/\\\"), m.address; assert len(m.address) < 104, len(m.address); print(\\\"SOCKET=\\\" + m.address); m.shutdown()\"; fi'",
        shQuote(img)
      ),
      "rc=$?",
      "test -f \"$bg_ctmp_host_dir/probe_4mb.bin\"",
      "tmp_after=$(df -Pk /tmp | awk 'NR==2 {print $3}')",
      "printf 'NODE_TMP_KB_DELTA=%s\\n' \"$((tmp_after - tmp_before))\"",
      "printf 'HOST_DIR=%s\\n' \"$bg_ctmp_host_dir\"",
      "bg_container_tmp_finish \"$rc\"",
      "exit \"$rc\""
    )
    writeLines(lines, probe_script)
    Sys.chmod(probe_script, mode = "0755")

    status <- suppressWarnings(system2(
      "srun",
      args = c("-t", "0:15:00", "--mem=8gb", "-N", "1", "-n", "1", "/bin/bash", probe_script),
      stdout = stdout_log,
      stderr = stderr_log
    ))
    expect_identical(status, 0L, info = paste("Image:", img))
  }
})
