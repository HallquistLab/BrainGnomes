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
  # Explicit images can be visible only on the compute node.
  images <- if (nzchar(images_env)) candidate_images else candidate_images[file.exists(candidate_images)]
  skip_if(length(images) == 0L, "No container images found for BG_CONTAINER_TMP_TEST_IMAGES")

  shell_fn <- system.file("shell_functions", package = "BrainGnomes")
  if (!nzchar(shell_fn) || !file.exists(shell_fn)) {
    shell_fn <- normalizePath(testthat::test_path("..", "..", "inst", "shell_functions"), mustWork = TRUE)
  }

  # Login-node checkouts and /tmp are often invisible to compute nodes.
  shared <- Sys.getenv("BG_CONTAINER_TMP_TEST_SHARED_DIR", unset = testthat::test_path("..", ".."))
  shared <- normalizePath(shared, mustWork = TRUE)
  root <- tempfile("ctmp_srun_int_", tmpdir = shared)
  stopifnot(dir.create(root, mode = "0700"))
  on.exit(unlink(root, recursive = TRUE, force = TRUE, expand = FALSE), add = TRUE)
  stopifnot(file.copy(shell_fn, file.path(root, "shell_functions")),
            file.copy(test_path("fixtures", "container-tmp-probe.sh"), root))
  scratch <- Sys.getenv("BG_CONTAINER_TMP_TEST_ROOT", unset = root)
  stopifnot(startsWith(scratch, "/"))

  for (img in images) {
    stdout_log <- tempfile(tmpdir = root)
    stderr_log <- tempfile(tmpdir = root)
    status <- suppressWarnings(system2(
      "srun",
      args = c("-t", "0:05:00", "--mem=4G", "-N", "1", "-n", "1",
               "--chdir", shQuote(root), "/bin/bash", "./container-tmp-probe.sh",
               shQuote(img), shQuote(scratch)),
      stdout = stdout_log, stderr = stderr_log
    ))
    errors <- readLines(stderr_log, warn = FALSE)
    output <- readLines(stdout_log, warn = FALSE)
    info <- paste(c(img, output, errors), collapse = "\n")
    expect_identical(status, 0L, info = info)
    # Python finalizer exceptions can leave a successful process status.
    expect_false(any(grepl("Traceback|OSError:|_run_finalizers", errors)), info = info)
    delta <- as.numeric(sub("^NODE_TMP_KB_DELTA=", "", grep("^NODE_TMP_KB_DELTA=", output, value = TRUE)))
    expect_true(length(delta) == 1L && is.finite(delta) && delta < 4096, info = info)
  }
})
