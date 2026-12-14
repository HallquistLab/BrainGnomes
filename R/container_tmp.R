# Short private container temporary directory configuration, validation,
# mount-collision checks, R-side lifecycle helpers, and invocation receipts.

#' Default short in-container temporary mount path
#'
#' @return Character scalar `"/ctmp"`.
#' @noRd
default_container_tmp_mount <- function() {
  "/ctmp"
}

#' Default host container temporary base directory under configured scratch
#'
#' @param scfg Project configuration list.
#' @return Character path `<scratch_directory>/container_tmp`, or `NULL` when
#'   `metadata$scratch_directory` is unset.
#' @noRd
default_container_tmp_directory <- function(scfg) {
  scratch <- if (is.list(scfg) && is.list(scfg$metadata)) scfg$metadata$scratch_directory else NULL
  if (!checkmate::test_string(scratch, min.chars = 1L) || is.na(scratch)) return(NULL)
  file.path(scratch, "container_tmp")
}

#' Extract the container-side destination path from a Singularity/Apptainer bind spec
#'
#' @param spec Bind specification string (`"/host"`, `"/host:/container"`, or
#'   `"/host:/container:ro"`).
#' @return Normalized container destination path, or `NA_character_` if empty.
#' @noRd
extract_bind_destination <- function(spec) {
  if (!checkmate::test_string(spec, min.chars = 1L) || is.na(spec)) return(NA_character_)
  s <- trimws(spec)
  if (!nzchar(s)) return(NA_character_)
  # Handle Windows drive-letter prefix (e.g. C:/...) safely while splitting Unix bind colons
  if (grepl("^[A-Za-z]:[/\\\\]", s)) {
    rest <- substring(s, 3L)
    parts <- strsplit(rest, ":", fixed = TRUE)[[1L]]
    dst <- if (length(parts) >= 2L && nzchar(parts[[2L]])) parts[[2L]] else paste0(substr(s, 1L, 2L), parts[[1L]])
  } else {
    parts <- strsplit(s, ":", fixed = TRUE)[[1L]]
    dst <- if (length(parts) >= 2L && nzchar(parts[[2L]])) parts[[2L]] else parts[[1L]]
  }
  dst <- gsub("/+", "/", dst)
  if (nchar(dst) > 1L) dst <- sub("/+$", "", dst)
  dst
}

#' Validate and normalize a container temporary mount target
#'
#' Rejects relative paths, whitespace/metacharacters, traversal segments,
#' excessive lengths that jeopardize AF_UNIX socket paths, unsafe container
#' system roots (including `/tmp` and `/var/tmp`), and collisions with required
#' bind mount destinations.
#'
#' @param mount Configured mount target string, or `NULL`/`NA`/`""` for default `"/ctmp"`.
#' @param bind_paths Optional character vector of required bind specifications
#'   or container destination paths to check for collisions.
#' @param max_length Maximum permitted mount path length (default 32 characters
#'   to leave ample headroom below the 104/108-byte AF_UNIX `sun_path` limit).
#' @return Normalized short mount path string (e.g. `"/ctmp"`).
#' @noRd
validate_container_tmp_mount <- function(mount = NULL, bind_paths = NULL, max_length = 32L) {
  norm <- validate_char(mount, empty_value = NULL)
  if (is.null(norm)) {
    norm <- default_container_tmp_mount()
  }
  if (!checkmate::test_string(norm, min.chars = 1L)) {
    stop("compute_environment/container_tmp_mount must be a single non-empty path string.", call. = FALSE)
  }
  if (!startsWith(norm, "/")) {
    stop("compute_environment/container_tmp_mount must be an absolute POSIX path starting with '/': ", norm, call. = FALSE)
  }
  # Use the same ASCII subset in Bash and R. This also makes the socket
  # length bound independent of locale and excludes bind/export separators.
  if (grepl("[^/A-Za-z0-9_.-]", norm, perl = TRUE)) {
    stop("compute_environment/container_tmp_mount contains unsafe characters: ", norm, call. = FALSE)
  }
  norm <- gsub("/+", "/", norm)
  if (nchar(norm) > 1L) norm <- sub("/+$", "", norm)
  if (identical(norm, "/")) {
    stop("compute_environment/container_tmp_mount cannot be the filesystem root '/'.", call. = FALSE)
  }
  segments <- strsplit(substring(norm, 2L), "/", fixed = TRUE)[[1L]]
  if (any(segments %in% c("", ".", ".."))) {
    stop("compute_environment/container_tmp_mount cannot contain '.' or '..' traversal segments: ", norm, call. = FALSE)
  }
  if (nchar(norm) > max_length) {
    stop(
      "compute_environment/container_tmp_mount is too long (", nchar(norm),
      " chars; max ", max_length, ") for short AF_UNIX sockets: ", norm,
      call. = FALSE
    )
  }

  unsafe_roots <- c(
    "/bin", "/sbin", "/lib", "/lib64", "/usr", "/etc", "/dev", "/proc", "/sys",
    "/run", "/boot", "/root", "/home", "/opt", "/var", "/tmp", "/srv", "/media", "/mnt"
  )
  for (u in unsafe_roots) {
    if (identical(norm, u) || startsWith(norm, paste0(u, "/"))) {
      stop(
        "compute_environment/container_tmp_mount targets an unsafe system path ('", norm,
        "' overlaps '", u, "'). Use a short dedicated mount such as '/ctmp'.",
        call. = FALSE
      )
    }
  }

  if (length(bind_paths) > 0L) {
    dests <- unique(stats::na.omit(vapply(as.character(bind_paths), extract_bind_destination, character(1))))
    for (dst in dests) {
      if (!startsWith(dst, "/")) next
      overlaps <- identical(norm, dst) ||
        startsWith(norm, paste0(dst, "/")) ||
        startsWith(dst, paste0(norm, "/"))
      if (overlaps) {
        stop(
          "compute_environment/container_tmp_mount ('", norm,
          "') collides with required container bind path '", dst, "'.",
          call. = FALSE
        )
      }
    }
  }

  norm
}

#' Collect project bind paths used for container mount-collision validation
#'
#' @param scfg Project configuration list.
#' @return Character vector of configured host directories that may be bound
#'   into containers.
#' @noRd
project_container_bind_paths <- function(scfg) {
  if (!is.list(scfg)) return(character())
  md <- if (is.list(scfg$metadata)) scfg$metadata else list()
  candidates <- c(
    md$dicom_directory, md$bids_directory, md$fmriprep_directory,
    md$mriqc_directory, md$postproc_directory, md$scratch_directory,
    md$templateflow_home, md$log_directory,
    if (is.list(scfg$fmriprep) && checkmate::test_string(scfg$fmriprep$fs_license_file)) {
      dirname(scfg$fmriprep$fs_license_file)
    },
    if (is.list(scfg$bids_conversion) && checkmate::test_string(scfg$bids_conversion$heuristic_file)) {
      dirname(scfg$bids_conversion$heuristic_file)
    }
  )
  candidates <- as.character(candidates)
  candidates <- candidates[!is.na(candidates) & nzchar(trimws(candidates))]
  unique(candidates)
}

#' Check the host side of a container bind before constructing a command
#' @param path Host directory, possibly with a Windows drive prefix.
#' @return The input path, invisibly.
#' @noRd
check_container_host_path <- function(path) {
  if (any(grepl("[,:[:cntrl:]]", sub("^[A-Za-z]:[/\\\\]", "/", path)))) {
    stop("Container host paths cannot contain bind or export separators or control characters: ",
         paste(path, collapse = ", "), call. = FALSE)
  }
  invisible(path)
}

#' Quote literal arguments at the system2 shell boundary
#' @param values Raw arguments or environment values.
#' @return Character vector of shell-safe words.
#' @noRd
container_shell_words <- function(values) {
  safe <- grepl("^[A-Za-z0-9_./:@%+=,-]+$", values, perl = TRUE)
  values[!safe] <- shQuote(values[!safe], type = "sh")
  unname(values)
}

#' Render named runtime environment values as shell assignments
#' @param env Named character vector of runtime variables.
#' @return Character vector for the env argument of system2.
#' @noRd
container_command_env <- function(env) {
  stopifnot(!is.null(names(env)), all(grepl("^[A-Za-z_][A-Za-z0-9_]*$", names(env))))
  paste0(names(env), "=", container_shell_words(env))
}

#' Resolve and optionally verify host and mount container temporary settings
#'
#' @param scfg Project configuration list.
#' @param bind_paths Optional character vector of stage-specific bind paths to
#'   check for mount collisions in addition to project paths.
#' @param require_writable Logical; when `TRUE`, verify that the resolved host
#'   directory (or its nearest existing ancestor) is writable on the submission
#'   host via `check_write_target()`.
#' @param check_cache Optional permission-check memoization environment.
#' @return List with `configured_directory`, `host_directory`, and `mount_target`.
#' @noRd
resolve_container_tmp_config <- function(scfg, bind_paths = NULL,
                                         require_writable = FALSE,
                                         check_cache = NULL) {
  ce <- if (is.list(scfg) && is.list(scfg$compute_environment)) scfg$compute_environment else list()
  configured_raw <- validate_char(ce$container_tmp_directory, empty_value = NULL)
  if (is.null(configured_raw)) {
    configured_raw <- default_container_tmp_directory(scfg)
  }
  if (!checkmate::test_string(configured_raw, min.chars = 1L)) {
    stop(
      "Cannot determine container temporary directory: set ",
      "compute_environment/container_tmp_directory or metadata/scratch_directory.",
      call. = FALSE
    )
  }

  check_container_host_path(configured_raw)
  host_dir <- normalize_project_path(configured_raw)
  check_container_host_path(host_dir)
  if (!is_absolute_project_path(host_dir)) {
    stop("compute_environment/container_tmp_directory must resolve to an absolute path: ", host_dir, call. = FALSE)
  }

  all_binds <- unique(c(project_container_bind_paths(scfg), as.character(bind_paths)))
  mount_target <- validate_container_tmp_mount(ce$container_tmp_mount, bind_paths = all_binds)

  if (isTRUE(require_writable)) {
    issue <- check_write_target_cached(host_dir, "container temporary directory", check_cache = check_cache)
    if (!is.null(issue)) {
      stop("Container temporary directory preflight failed: ", issue, call. = FALSE)
    }
  }

  list(
    configured_directory = configured_raw,
    host_directory = host_dir,
    mount_target = mount_target
  )
}

#' Populate container temporary directory environment variables when missing
#'
#' Ensures direct callers to stage submission helpers receive resolved
#' `container_tmp_directory` and `container_tmp_mount` values when `scfg`
#' provides a scratch or explicit container temporary base directory.
#'
#' @param scfg Project configuration list.
#' @param env_variables Named character vector of submission environment variables.
#' @return Updated named character vector.
#' @noRd
ensure_container_tmp_env <- function(scfg, env_variables = NULL) {
  if (is.null(env_variables)) env_variables <- character(0)
  nms <- names(env_variables)
  has_dir <- !is.null(nms) && "container_tmp_directory" %in% nms &&
    checkmate::test_string(unname(env_variables[["container_tmp_directory"]]), min.chars = 1L)
  has_mount <- !is.null(nms) && "container_tmp_mount" %in% nms &&
    checkmate::test_string(unname(env_variables[["container_tmp_mount"]]), min.chars = 1L)
  # Direct stage callers may supply overrides. Validate the effective values
  # before the scheduler splits its comma-delimited environment list.
  if (has_dir) scfg$compute_environment$container_tmp_directory <- env_variables[["container_tmp_directory"]]
  if (has_mount) scfg$compute_environment$container_tmp_mount <- env_variables[["container_tmp_mount"]]
  if (is.null(default_container_tmp_directory(scfg)) &&
      is.null(validate_char(scfg$compute_environment$container_tmp_directory, empty_value = NULL))) {
    validate_container_tmp_mount(scfg$compute_environment$container_tmp_mount)
    return(env_variables)
  }
  ctmp <- resolve_container_tmp_config(scfg, require_writable = FALSE)
  env_variables["container_tmp_directory"] <- ctmp$host_directory
  env_variables["container_tmp_mount"] <- ctmp$mount_target
  env_variables
}

#' Sanitize an identifier token for private container temp directory naming
#'
#' @param x Input value.
#' @param default Fallback token when empty.
#' @param max_len Maximum character length of token.
#' @return Short filesystem-safe token.
#' @noRd
sanitize_ctmp_token <- function(x, default = "none", max_len = 16L) {
  if (is.null(x) || length(x) == 0L || is.na(x[[1L]])) return(default)
  s <- gsub("[^A-Za-z0-9_-]", "", as.character(x[[1L]]))
  if (!nzchar(s)) return(default)
  if (nchar(s) > max_len) substr(s, 1L, max_len) else s
}

#' Locate the directory where per-invocation container temp receipts are written
#'
#' @return Directory path string, or `NULL` if no receipt directory is active.
#' @noRd
container_tmp_receipt_directory <- function() {
  explicit <- Sys.getenv("BG_CONTAINER_TMP_RECEIPT_DIR", unset = "")
  if (nzchar(explicit)) return(explicit)
  manifest <- Sys.getenv("BG_JOB_MANIFEST", unset = "")
  if (nzchar(manifest)) return(dirname(manifest))
  NULL
}

#' Write or atomically update a per-invocation container temp receipt JSON
#'
#' @param receipt Named list describing the invocation's resolved paths and
#'   cleanup disposition.
#' @param receipt_path Destination JSON path, or `NULL` (no-op).
#' @return Receipt path invisibly, or `NULL`.
#' @noRd
write_container_tmp_receipt <- function(receipt, receipt_path) {
  if (!checkmate::test_string(receipt_path, min.chars = 1L)) return(invisible(NULL))
  tryCatch({
    write_json_atomic(receipt, receipt_path)
  }, error = function(e) {
    warning("Unable to write container temporary directory receipt (", receipt_path, "): ",
            conditionMessage(e), call. = FALSE)
    NULL
  })
}

# Package-local monotonic invocation counter for R-launched container calls
bg_r_ctmp_counter <- new.env(parent = emptyenv())
bg_r_ctmp_counter$seq <- 0L

#' Prepare a short private container temporary directory for an R-launched container command
#'
#' Creates a private per-invocation directory under the resolved host base,
#' verifies writability, validates mount-target collisions, builds the required
#' bind specification and runtime environment variables (`TMPDIR`,
#' `APPTAINER_TMPDIR`, `SINGULARITY_TMPDIR`, `APPTAINERENV_TMPDIR`,
#' `SINGULARITYENV_TMPDIR`), and writes an initial invocation receipt when a
#' contract or receipt directory is active.
#'
#' @param base_dir Optional host base directory. Defaults to
#'   `container_tmp_directory` / `BG_CONTAINER_TMP_ROOT` env vars or `tempdir()`.
#' @param mount_target Optional container mount path. Defaults to
#'   `container_tmp_mount` / `BG_CONTAINER_TMP_MOUNT` env vars or `"/ctmp"`.
#' @param bind_paths Character vector of container bind paths to check for collisions.
#' @param invocation_label Short label identifying the caller (e.g. `"fsl"`, `"prefetch_plan"`).
#' @return State list to pass to `finish_r_container_tmp()`.
#' @noRd
prepare_r_container_tmp <- function(base_dir = NULL, mount_target = NULL,
                                    bind_paths = NULL, invocation_label = "r") {
  configured_base <- validate_char(base_dir, empty_value = NULL)
  if (is.null(configured_base)) {
    env_base <- Sys.getenv("container_tmp_directory", unset = "")
    if (!nzchar(env_base)) env_base <- Sys.getenv("BG_CONTAINER_TMP_ROOT", unset = "")
    if (!nzchar(env_base)) {
      loc_scratch <- Sys.getenv("loc_scratch", unset = "")
      if (nzchar(loc_scratch)) env_base <- file.path(loc_scratch, "container_tmp")
    }
    configured_base <- if (nzchar(env_base)) env_base else tempdir()
  }
  if (!is_absolute_project_path(path.expand(configured_base))) {
    stop("Container temporary base directory must be an absolute path: ", configured_base, call. = FALSE)
  }

  raw_mount <- validate_char(mount_target, empty_value = NULL)
  if (is.null(raw_mount)) {
    env_mount <- Sys.getenv("container_tmp_mount", unset = "")
    if (!nzchar(env_mount)) env_mount <- Sys.getenv("BG_CONTAINER_TMP_MOUNT", unset = "")
    raw_mount <- if (nzchar(env_mount)) env_mount else default_container_tmp_mount()
  }
  resolved_mount <- validate_container_tmp_mount(raw_mount, bind_paths = bind_paths)

  check_container_host_path(configured_base)
  # Ensure base directory exists and is writable on this node, then resolve physical alias
  if (!dir.exists(configured_base)) {
    ok_mkdir <- dir.create(configured_base, recursive = TRUE, showWarnings = FALSE)
    if (!ok_mkdir && !dir.exists(configured_base)) {
      stop("Cannot create container temporary base directory: ", configured_base, call. = FALSE)
    }
  }
  if (!dir.exists(configured_base) || file.access(configured_base, 2) != 0) {
    stop("Container temporary base directory is not writable: ", configured_base, call. = FALSE)
  }
  resolved_base <- normalizePath(configured_base, winslash = "/", mustWork = TRUE)

  check_container_host_path(resolved_base)
  bg_r_ctmp_counter$seq <- bg_r_ctmp_counter$seq + 1L
  run_id <- Sys.getenv("BG_RUN_ID", unset = "")
  attempt_id <- Sys.getenv("BG_ATTEMPT_ID", unset = "")
  job_id <- Sys.getenv("BG_WORKER_JOB_ID", unset = "")
  if (!nzchar(job_id)) job_id <- Sys.getenv("SLURM_ARRAY_JOB_ID", unset = "")
  if (!nzchar(job_id)) job_id <- Sys.getenv("SLURM_JOB_ID", unset = "")
  if (!nzchar(job_id)) job_id <- Sys.getenv("PBS_JOBID", unset = "")
  if (!nzchar(job_id)) job_id <- as.character(Sys.getpid())
  task_id <- Sys.getenv("BG_TASK_ID", unset = "")
  if (!nzchar(task_id)) task_id <- Sys.getenv("SLURM_ARRAY_TASK_ID", unset = "")
  if (!nzchar(task_id)) task_id <- Sys.getenv("PBS_ARRAYID", unset = "")
  if (!nzchar(task_id)) task_id <- "allocation"
  execution <- Sys.getenv("BG_EXECUTION", unset = paste0("r-", Sys.getpid()))
  inv_id <- paste0(sanitize_ctmp_token(invocation_label, "r", 12L), "-", bg_r_ctmp_counter$seq, "-", Sys.getpid())

  prefix <- paste(
    "bg",
    sanitize_ctmp_token(run_id, "norun", 8L),
    sanitize_ctmp_token(attempt_id, "noatt", 8L),
    sanitize_ctmp_token(job_id, "nojob", 12L),
    sanitize_ctmp_token(task_id, "alloc", 12L),
    inv_id,
    sep = "-"
  )
  host_dir <- tempfile(pattern = paste0(prefix, "-"), tmpdir = resolved_base)
  if (!dir.create(host_dir, recursive = FALSE, showWarnings = FALSE, mode = "0700")) {
    stop("Cannot create private container temporary directory under: ", resolved_base, call. = FALSE)
  }
  host_dir <- normalizePath(host_dir, winslash = "/", mustWork = TRUE)

  # Verify actual write capability inside the newly created directory
  probe <- tempfile(pattern = ".probe-", tmpdir = host_dir)
  probe_ok <- tryCatch({
    writeLines("ok", probe)
    unlink(probe, expand = FALSE)
    TRUE
  }, error = function(e) FALSE)
  if (!isTRUE(probe_ok)) {
    stop("Private container temporary directory is not writable on this host: ", host_dir, call. = FALSE)
  }

  receipt_dir <- container_tmp_receipt_directory()
  receipt_path <- if (!is.null(receipt_dir)) {
    file.path(
      receipt_dir,
      paste0("container-tmp-", sanitize_ctmp_token(execution, "exec", 32L), "-", inv_id, ".json")
    )
  } else {
    NULL
  }

  receipt <- list(
    schema_version = "brain-gnomes-container-tmp-receipt-v1",
    recorded_at = job_contract_timestamp(),
    run_id = if (nzchar(run_id)) run_id else NA_character_,
    attempt_id = if (nzchar(attempt_id)) attempt_id else NA_character_,
    job_id = job_id,
    task_id = task_id,
    execution = execution,
    invocation_id = inv_id,
    configured_base_directory = configured_base,
    resolved_base_directory = resolved_base,
    host_directory = host_dir,
    container_mount = resolved_mount,
    container_tmpdir = resolved_mount,
    payload_exit_code = NA_integer_,
    cleanup_action = "active",
    cleanup_error = NA_character_
  )
  write_container_tmp_receipt(receipt, receipt_path)

  env_vec <- c(
    TMPDIR = host_dir,
    APPTAINER_TMPDIR = host_dir,
    SINGULARITY_TMPDIR = host_dir,
    APPTAINERENV_TMPDIR = resolved_mount,
    SINGULARITYENV_TMPDIR = resolved_mount
  )
  list(
    configured_base = configured_base,
    resolved_base = resolved_base,
    host_dir = host_dir,
    mount_target = resolved_mount,
    bind_spec = paste0(host_dir, ":", resolved_mount),
    env = env_vec,
    receipt_path = receipt_path,
    receipt = receipt
  )
}

#' Finalize a private container temporary directory after an R-launched container command
#'
#' Removes ONLY the owned private directory when `exit_code == 0` and no signal
#' interrupted execution; retains it on failure or interruption; reports cleanup
#' errors separately via a warning and receipt metadata without altering the
#' payload exit code.
#'
#' @param state State list returned by `prepare_r_container_tmp()`.
#' @param exit_code Integer exit status of the container payload.
#' @param signal Optional termination signal name if interrupted.
#' @return Updated receipt list, invisibly.
#' @noRd
finish_r_container_tmp <- function(state, exit_code = 0L, signal = NULL) {
  if (!is.list(state) || !checkmate::test_string(state$host_dir, min.chars = 1L)) {
    return(invisible(NULL))
  }
  code <- suppressWarnings(as.integer(exit_code[[1L]]))
  if (is.na(code)) code <- 1L
  succeeded <- identical(code, 0L) && (is.null(signal) || !nzchar(as.character(signal[[1L]])))

  cleanup_action <- "retained"
  cleanup_error <- NA_character_

  # Ownership safety check: only remove a directory directly inside resolved_base
  # whose basename starts with "bg-".
  owned <- dir.exists(state$host_dir) &&
    identical(
      normalizePath(dirname(state$host_dir), winslash = "/", mustWork = FALSE),
      normalizePath(state$resolved_base, winslash = "/", mustWork = FALSE)
    ) &&
    startsWith(basename(state$host_dir), "bg-")

  if (succeeded) {
    if (!dir.exists(state$host_dir)) {
      cleanup_action <- "removed"
    } else if (!owned) {
      cleanup_action <- "cleanup_failed"
      cleanup_error <- paste0("Refused to remove unowned directory: ", state$host_dir)
      warning("Container temporary directory cleanup error (payload succeeded): ", cleanup_error, call. = FALSE)
    } else {
      err_msg <- NULL
      rm_status <- tryCatch(
        unlink(state$host_dir, recursive = TRUE, force = TRUE, expand = FALSE),
        error = function(e) {
          err_msg <<- conditionMessage(e)
          1L
        }
      )
      if (!identical(as.integer(rm_status), 0L) || dir.exists(state$host_dir)) {
        cleanup_action <- "cleanup_failed"
        cleanup_error <- if (!is.null(err_msg)) err_msg else paste0("Directory remained after unlink: ", state$host_dir)
        warning("Container temporary directory cleanup failed (payload succeeded): ", cleanup_error, call. = FALSE)
      } else {
        cleanup_action <- "removed"
      }
    }
  }

  receipt <- state$receipt
  receipt$finished_at <- job_contract_timestamp()
  receipt$payload_exit_code <- code
  if (!is.null(signal) && nzchar(as.character(signal[[1L]]))) {
    receipt$signal <- as.character(signal[[1L]])
  }
  receipt$cleanup_action <- cleanup_action
  receipt$cleanup_error <- cleanup_error
  write_container_tmp_receipt(receipt, state$receipt_path)
  invisible(receipt)
}

#' Execute one FSL probe or command with private scratch
#' @param image FSL container path.
#' @param command Raw in-container argv.
#' @param label Invocation label used in diagnostics.
#' @param binds Additional normalized host directories for the payload.
#' @param stdout,stderr Output destinations for system2.
#' @return Output or status from system2, with the actual exit code recorded.
#' @noRd
run_fsl_container <- function(image, command, label, binds = character(), stdout, stderr) {
  state <- prepare_r_container_tmp(bind_paths = binds, invocation_label = label)
  status <- 1L
  on.exit(finish_r_container_tmp(state, status), add = TRUE)
  args <- c("exec", "--cleanenv", "--containall", "-B", state$bind_spec,
            if (length(binds)) as.vector(rbind("-B", binds)), image, command)
  result <- suppressWarnings(system2("singularity", container_shell_words(args),
                                     stdout = stdout, stderr = stderr,
                                     env = container_command_env(state$env)))
  status <- if (is.character(result)) {
    if (is.null(attr(result, "status"))) 0L else attr(result, "status")
  } else as.integer(result)
  result
}
