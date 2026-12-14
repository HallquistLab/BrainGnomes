# Normalize optional character config fields to a canonical empty value.
# Handles NULL, list(), character(0), NA (any type), "",
# and YAML sentinel strings ".na" / ".na.character".
# @param arg The value to normalise.
# @param empty_value What to return when the field is effectively empty.
#   Use \code{NA_character_} (default) for fields stored with that convention
#   (e.g. cli_options, sched_args) or \code{NULL} for fields where
#   NULL means "not set" (e.g. output_spaces, mask_file).
# @return A trimmed character scalar, vector, or \code{empty_value}.
validate_char <- function(arg, empty_value = NA_character_) {
  sentinels <- c(".na", ".na.character")

  if (is.null(arg) || identical(arg, list()) || length(arg) == 0L) {
    return(empty_value)
  }

  # Coerce to character, discard true NAs
  values <- trimws(as.character(arg))
  values <- values[!is.na(values)]

  # Drop empty strings and sentinel tokens
  keep <- nzchar(values) & !(tolower(values) %in% sentinels)
  values <- values[keep]

  if (length(values) == 0L) return(empty_value)
  if (length(values) == 1L) return(values)
  values
}

# Coerce common YAML-style boolean strings to logical scalars while leaving
# unrelated values untouched so validation can decide what to do next.
normalize_flag_value <- function(arg) {
  if (is.logical(arg) && length(arg) == 1L) return(arg)
  if (is.null(arg) || length(arg) != 1L) return(arg)

  if (is.factor(arg)) arg <- as.character(arg)
  if (!is.character(arg) || is.na(arg)) return(arg)

  key <- tolower(trimws(arg))
  if (key %in% c("true", "t", "yes", "y", "on")) return(TRUE)
  if (key %in% c("false", "f", "no", "n", "off")) return(FALSE)

  arg
}

normalize_project_flags <- function(scfg, paths) {
  assignments <- list()

  for (path in paths) {
    value <- get_nested_values(scfg, path, simplify = FALSE)[[1L]]
    if (is.null(value)) next

    normalized <- normalize_flag_value(value)
    if (!identical(normalized, value)) assignments[[path]] <- normalized
  }

  if (length(assignments) > 0L) {
    scfg <- set_nested_values(assignments, lst = scfg, type_values = FALSE)
  }

  scfg
}

# check memgb, nhours, ncores, cli_options, and sched_args for all jobs
validate_job_settings <- function(scfg, job_name = NULL) {
  gaps <- c()

  if (is.null(job_name)) stop("Invalid NULL job_name")
  if (!is.list(scfg[[job_name]])) stop("scfg[[job_name]] is not a list")

  if (!checkmate::test_number(scfg[[job_name]]$memgb, lower = 1, upper = 1000)) {
    message("Invalid memgb setting in ", job_name, ". We will ask you for a valid value")
    gaps <- c(gaps, paste(job_name, "memgb", sep = "/"))
    scfg[[job_name]]$memgb <- NULL
  }

  if (!checkmate::test_number(scfg[[job_name]]$nhours, lower = 0.1, upper = 1000)) {
    message("Invalid nhours setting in ", job_name, ". We will ask you for a valid value")
    gaps <- c(gaps, paste(job_name, "nhours", sep = "/"))
    scfg[[job_name]]$nhours <- NULL
  }

  if (!checkmate::test_number(scfg[[job_name]]$ncores, lower = 1, upper = 250)) {
    message("Invalid ncores setting in ", job_name, ". We will ask you for a valid value")
    gaps <- c(gaps, paste(job_name, "ncores", sep = "/"))
    scfg[[job_name]]$ncores <- NULL
  }

  # conform cli_options to NA_character_ on empty
  scfg[[job_name]]$cli_options <- validate_char(get_nested_values(scfg, job_name)$cli_options)
  scfg[[job_name]]$sched_args <- validate_char(get_nested_values(scfg, job_name)$sched_args)

  attr(scfg, "gaps") <- gaps # will set to NULL if none
  return(scfg)
}

#' Validate the structure of a project configuration object
#' @param scfg a project configuration object as produced by `load_project` or `setup_project`
#' @param quiet Suppress validation messages where supported.
#' @param selection Optional resolved work, allowing selected upstream outputs to be absent.
#' @importFrom checkmate assert_flag test_class test_directory_exists test_file_exists
#' @keywords internal
validate_bids_conversion <- function(scfg = list(), quiet = FALSE, selection = NULL) {
  scfg <- normalize_project_flags(scfg, c(
    "bids_conversion/enable",
    "bids_conversion/overwrite",
    "bids_conversion/clear_cache"
  ))

  # BIDS conversion validation -- only relevant if enabled
  if (!checkmate::test_flag(scfg$bids_conversion$enable)) {
    if (!quiet) message("Invalid bids_conversion/enable flag. You will be asked for this.")
    attr(scfg, "gaps") <- "bids_conversion/enable"
    scfg$bids_conversion$enable <- NULL
    return(scfg)
  }

  if (isFALSE(scfg$bids_conversion$enable)) return(scfg) # no validation

  gaps <- c()

  dicom_preflight_mode(scfg)
  checkmate::assert_character(scfg$bids_conversion$preflight_existing_bids,
    any.missing = FALSE, null.ok = TRUE)
  scfg <- validate_job_settings(scfg, "bids_conversion")
  gaps <- c(gaps, attr(scfg, "gaps"))

  for (rr in c("metadata/dicom_directory", "metadata/bids_directory")) {
    if (!project_validation_directory(scfg, rr, selection)) {
      message("Config file is missing valid directory for ", rr, ".")
      gaps <- c(gaps, rr)
    }
  }

  for (rr in c("compute_environment/heudiconv_container", "bids_conversion/heuristic_file")) {
    if (!checkmate::test_file_exists(get_nested_values(scfg, rr))) {
      message("Config file is missing valid ", rr, ". You will be asked for this.")
      gaps <- c(gaps, rr)
    }
  }

  # validate BIDS conversion sub_regex
  if (!checkmate::test_string(scfg$bids_conversion$sub_regex)) {
    message("Missing sub_regex in $bids_conversion You will be asked for this.")
    gaps <- c(gaps, "bids_conversion/sub_regex")
    scfg$bids_conversion$sub_regex <- NULL
  }

  # validate bids_conversion sub_id_match
  if (!checkmate::test_string(scfg$bids_conversion$sub_id_match)) {
    message("Missing sub_id_match in $bids_conversion You will be asked for this.")
    gaps <- c(gaps, "bids_conversion/sub_id_match")
    scfg$bids_conversion$sub_id_match <- NULL
  }

  if (!checkmate::test_string(scfg$bids_conversion$ses_regex, na.ok = TRUE)) {
    message("Invalid ses_regex in $bids_conversion. You will be asked for this.")
    gaps <- c(gaps, "bids_conversion/ses_regex")
    scfg$bids_conversion$ses_regex <- NULL
  }

  if (!checkmate::test_string(scfg$bids_conversion$ses_id_match, na.ok = TRUE)) {
    message("Invalid ses_id_match in $bids_conversion. You will be asked for this.")
    gaps <- c(gaps, "bids_conversion/ses_id_match")
    scfg$bids_conversion$ses_id_match <- NULL
  }

  if (!checkmate::test_flag(scfg$bids_conversion$overwrite)) {
    message("Invalid overwrite flag in $bids_conversion. You will be asked for this.")
    gaps <- c(gaps, "bids_conversion/overwrite")
    scfg$bids_conversion$overwrite <- NULL
  }

  if (!checkmate::test_flag(scfg$bids_conversion$clear_cache)) {
    message("Invalid clear_cache flag in $bids_conversion. You will be asked for this.")
    gaps <- c(gaps, "bids_conversion/clear_cache")
    scfg$bids_conversion$clear_cache <- NULL
  }

  attr(scfg, "gaps") <- gaps # will set to NULL if none
  return(scfg)
}

#' Validate the structure of a project configuration object
#' @param scfg a project configuration object as produced by `load_project` or `setup_project`
#' @param quiet if TRUE, suppress messages about validation failures
#' @param correct_problems if TRUE, prompt user to correct validation failures. In this case,
#'   an amended scfg object will be returned. If FALSE, `validate_project` will simply return
#'   `TRUE/FALSE` to indicate whether the project is valid.
#' @param selection Optional resolved stage/stream selection for execution checks.
#' @details
#'   If `correct_problems = FALSE`, the return will be TRUE/FALSE to indicate whether the project
#'   passed validation. If it did not, an attribute called `'gaps'` will be added to the return
#'   containing the failed fields in the nested list string syntax (e.g. `metadata/log_directory`).
#'  
#' @importFrom checkmate assert_flag test_class test_directory_exists test_file_exists
#' @keywords internal
validate_project <- function(scfg = list(), quiet = FALSE, correct_problems = FALSE, selection = NULL) {
  if (!checkmate::test_class(scfg, "bg_project_cfg")) {
    if (inherits(scfg, "list")) {
      class(scfg) <- c(class(scfg), "bg_project_cfg")
    } else {
      stop("scfg must be a list of bg_project_cfg object")
    }
  }

  checkmate::assert_flag(quiet)
  checkmate::assert_flag(correct_problems)
  if (!is.null(selection)) {
    if (correct_problems) stop("Selected-work validation cannot repair configuration.", call. = FALSE)
    scfg <- project_validation_scope(scfg, selection)
  }

  scfg <- normalize_project_scheduler_config(scfg)

  scfg <- normalize_project_flags(scfg, c(
    "flywheel_sync/enable",
    "flywheel_sync/save_audit_logs",
    "bids_conversion/enable",
    "bids_conversion/overwrite",
    "bids_conversion/clear_cache",
    "bids_validation/enable",
    "fmriprep/enable",
    "mriqc/enable",
    "aroma/enable",
    "aroma/cleanup",
    "postprocess/enable",
    "extract_rois/enable",
    "extract_rois/rtoz"
  ))

  gaps <- c()

  if (is.null(scfg$metadata$project_name)) {
    if (!quiet) message("Config file is missing project_name. You will be asked for this.")
    gaps <- c(gaps, "metadata/project_name")
  }

  # required directories not tied to a specific step
  core_dirs <- c(
    "metadata/project_directory", "metadata/log_directory",
    "metadata/scratch_directory", "metadata/templateflow_home"
  )
  if (!is.null(selection) && !any(selection$steps %in% c("mriqc", "fmriprep", "aroma"))) {
    core_dirs <- setdiff(core_dirs, "metadata/templateflow_home")
  }
  for (rr in core_dirs) {
    if (!project_validation_directory(scfg, rr, selection)) {
      message("Config file is missing valid directory for ", rr, ".")
      gaps <- c(gaps, rr)
    }
  }

  # make sure that scratch is writable
  if (test_directory_exists(scfg$metadata$scratch_directory) && !test_directory_exists(scfg$metadata$scratch_directory, access="rwx")) {
    message("Work/scratch directory lacks read/write access. You will be asked for a new scratch directory")
    gaps <- c(gaps, "metadata/scratch_directory")
  }

  # step-specific directories
  if (any(scfg$fmriprep$enable, scfg$aroma$enable, scfg$postprocess$enable, na.rm = TRUE)) {
    if (!project_validation_directory(scfg, "metadata/fmriprep_directory", selection)) {
      message("Config file is missing valid directory for metadata/fmriprep_directory.")
      gaps <- c(gaps, "metadata/fmriprep_directory")
    }
  }

  if (any(scfg$postprocess$enable, scfg$extract_rois$enable, na.rm = TRUE)) {
    if (!project_validation_directory(scfg, "metadata/postproc_directory", selection)) {
      message("Config file is missing valid directory for metadata/postproc_directory.")
      gaps <- c(gaps, "metadata/postproc_directory")
    }
  }

  if (isTRUE(scfg$extract_rois$enable)) {
    if (!project_validation_directory(scfg, "metadata/rois_directory", selection)) {
      message("Config file is missing valid directory for metadata/rois_directory.")
      gaps <- c(gaps, "metadata/rois_directory")
    }
  }

  if (isTRUE(scfg$mriqc$enable)) {
    if (!project_validation_directory(scfg, "metadata/mriqc_directory", selection)) {
      message("Config file is missing valid directory for metadata/mriqc_directory.")
      gaps <- c(gaps, "metadata/mriqc_directory")
    }

    if (!checkmate::test_file_exists(scfg$compute_environment$mriqc_container)) {
      message("MRIQC is enabled but mriqc_container is missing. You will be asked for this.")
      gaps <- c(gaps, "compute_environment/mriqc_container")
    }
  }

  if (isTRUE(scfg$flywheel_sync$enable)) {
    if (is.null(scfg$flywheel_sync$source_url)) {
      message("Config file is missing Flywheel source_url. You will be asked for this.")
      gaps <- c(gaps, "flywheel_sync/source_url")
    }

    if (!uses_flywheel_export(scfg) && is.null(scfg$flywheel_sync$save_audit_logs)) {
      message("Config file is missing valid setting for flywheel save_audit_logs.")
      gaps <- c(gaps, "flywheel_sync/save_audit_logs")
    }

    if (!project_validation_directory(scfg, "metadata/flywheel_sync_directory", selection)) {
      message("Config file is missing valid directory for metadata/flywheel_sync_directory.")
      gaps <- c(gaps, "metadata/flywheel_sync_directory")
    }

    if (!uses_flywheel_export(scfg) && !project_validation_directory(scfg, "metadata/flywheel_temp_directory", selection)) {
      message("Config file is missing valid directory for metadata/flywheel_temp_directory.")
      gaps <- c(gaps, "metadata/flywheel_temp_directory")
    }

    if (!checkmate::test_file_exists(scfg$compute_environment$flywheel)) {
      message("Flywheel sync is enabled but flywheel executable is missing. You will be asked for this.")
      gaps <- c(gaps, "compute_environment/flywheel")
    }
  }

  # step-specific required files
  if (isTRUE(scfg$fmriprep$enable)) {
    for (rr in c("compute_environment/fmriprep_container", "fmriprep/fs_license_file")) {
      if (!checkmate::test_file_exists(get_nested_values(scfg, rr))) {
        message("Config file is missing valid ", rr, ". You will be asked for this.")
        gaps <- c(gaps, rr)
      }
    }

    # BIDS directory required for fmriprep
    if (!project_validation_directory(scfg, "metadata/bids_directory", selection)) {
      message("Config file is missing valid directory for metadata/bids_directory.")
      gaps <- c(gaps, "metadata/bids_directory")
    }
  }

  if (!checkmate::test_subset(scfg$compute_environment$scheduler, c("slurm", "torque"), empty.ok = FALSE)) {
    message("Invalid scheduler setting. You will be asked for this.")
    gaps <- c(gaps, "compute_environment/scheduler")
    scfg$compute_environment$scheduler <- NULL
  }

  # Validate container temporary directory and short mount target
  ctmp_mount_err <- tryCatch({
    validate_container_tmp_mount(
      scfg$compute_environment$container_tmp_mount,
      bind_paths = project_container_bind_paths(scfg)
    )
    NULL
  }, error = function(e) conditionMessage(e))
  if (!is.null(ctmp_mount_err)) {
    message("Invalid container_tmp_mount setting: ", ctmp_mount_err)
    gaps <- c(gaps, "compute_environment/container_tmp_mount")
    scfg$compute_environment$container_tmp_mount <- NULL
  }

  ctmp_dir_raw <- validate_char(scfg$compute_environment$container_tmp_directory, empty_value = NULL)
  if (!is.null(ctmp_dir_raw)) {
    ctmp_dir_norm <- tryCatch({
      check_container_host_path(ctmp_dir_raw)
      normalized <- normalize_project_path(ctmp_dir_raw)
      check_container_host_path(normalized)
      normalized
    }, error = function(e) NULL)
    if (!checkmate::test_string(ctmp_dir_norm) || !is_absolute_project_path(ctmp_dir_norm)) {
      message("Invalid compute_environment/container_tmp_directory: must resolve to an absolute path.")
      gaps <- c(gaps, "compute_environment/container_tmp_directory")
      scfg$compute_environment$container_tmp_directory <- NULL
    } else if (file.exists(ctmp_dir_norm) && !dir.exists(ctmp_dir_norm)) {
      message("Invalid compute_environment/container_tmp_directory: path exists and is not a directory (", ctmp_dir_norm, ").")
      gaps <- c(gaps, "compute_environment/container_tmp_directory")
      scfg$compute_environment$container_tmp_directory <- NULL
    } else if (dir.exists(ctmp_dir_norm) && !checkmate::test_directory_exists(ctmp_dir_norm, access = "rwx")) {
      message("Container temporary directory lacks read/write/execute access: ", ctmp_dir_norm)
      gaps <- c(gaps, "compute_environment/container_tmp_directory")
      scfg$compute_environment$container_tmp_directory <- NULL
    } else if (!dir.exists(ctmp_dir_norm)) {
      # Walk to nearest existing ancestor and require it to be writable
      anc <- dirname(ctmp_dir_norm)
      while (!dir.exists(anc) && !identical(anc, dirname(anc))) anc <- dirname(anc)
      if (!dir.exists(anc) || !checkmate::test_directory_exists(anc, access = "rwx")) {
        message("Container temporary directory parent lacks write access: ", anc)
        gaps <- c(gaps, "compute_environment/container_tmp_directory")
        scfg$compute_environment$container_tmp_directory <- NULL
      }
    }
  }

  if (isTRUE(scfg$aroma$enable) && !checkmate::test_file_exists(scfg$compute_environment$aroma_container)) {
    message("AROMA is enabled but aroma_container is missing. You will be asked for this.")
    gaps <- c(gaps, "compute_environment/aroma_container")
  }

  # validate job settings only for enabled steps
  for (job in c("fmriprep", "mriqc", "aroma", "flywheel_sync")) {
    if (!checkmate::test_flag(scfg[[job]]$enable)) {
      message("Invalid enable flag in ", job, ". You will be asked for this.")
      gaps <- c(gaps, paste0(job, "/enable"))
      scfg[[job]]$enable <- NULL
      next
    }
    if (isTRUE(scfg[[job]]$enable)) {
      scfg <- validate_job_settings(scfg, job)
      gaps <- c(gaps, attr(scfg, "gaps"))
    }
  }

  # normalize fmriprep output_spaces (NULL = not set, real string = user value)
  scfg$fmriprep$output_spaces <- validate_char(scfg$fmriprep$output_spaces, empty_value = NULL)

  if (!checkmate::test_flag(scfg$bids_validation$enable)) {
    message("Invalid bids_validation/enable flag. You will be asked for this.")
    gaps <- c(gaps, "bids_validation/enable")
    scfg$bids_validation$enable <- NULL
  } else if (isTRUE(scfg$bids_validation$enable)) {
    if (!checkmate::test_file_exists(scfg$compute_environment$bids_validator)) {
      message("BIDS validation is enabled but bids_validator is missing. You will be asked for this.")
      gaps <- c(gaps, "compute_environment/bids_validator")
    }
    scfg <- validate_job_settings(scfg, "bids_validation")
    gaps <- c(gaps, attr(scfg, "gaps"))

    scfg$bids_validation$outfile <- validate_char(scfg$bids_validation$outfile)
    if (!checkmate::test_string(scfg$bids_validation$outfile)) {
      message("Missing outfile in $bids_validation. You will be asked for this.")
      gaps <- c(gaps, "bids_validation/outfile")
      scfg$bids_validation$outfile <- NULL
    }
  }

  if (isTRUE(scfg$aroma$enable) && !checkmate::test_flag(scfg$aroma$cleanup)) {
    message("Invalid cleanup flag in aroma. You will be asked for this.")
    gaps <- c(gaps, "aroma/cleanup")
    scfg$aroma$cleanup <- NULL
  }

  # validate bids conversion
  scfg <- validate_bids_conversion(scfg, quiet = quiet, selection = selection)
  gaps <- c(gaps, attr(scfg, "gaps"))

  # Postprocessing settings validation (function in setup_postproc.R)
  if (!checkmate::test_flag(scfg$postprocess$enable)) {
    message("Invalid postprocess/enable flag. You will be asked for this.")
    gaps <- c(gaps, "postprocess/enable")
    scfg$postprocess$enable <- NULL
  } else if (isTRUE(scfg$postprocess$enable)) {
    # enforce presence of fsl container
    if (!checkmate::test_file_exists(scfg$compute_environment$fsl_container)) {
      message("Postprocessing is enabled but fsl_container is missing. You will be asked for this.")
      gaps <- c(gaps, "compute_environment/fsl_container")
    }
    postprocess_result <- validate_postprocess_configs(scfg$postprocess, quiet)
    scfg$postprocess <- postprocess_result$postprocess
    gaps <- c(gaps, postprocess_result$gaps)
  }

  if (!checkmate::test_flag(scfg$extract_rois$enable)) {
    message("Invalid extract_rois/enable flag. You will be asked for this.")
    gaps <- c(gaps, "extract_rois/enable")
    scfg$extract_rois$enable <- NULL
  } else if (isTRUE(scfg$extract_rois$enable)) {
    extract_result <- validate_extract_configs(scfg$extract_rois, quiet)
    scfg$extract_rois <- extract_result$extract_rois
    gaps <- c(gaps, extract_result$gaps)
  }

  # Validate implicit stage records and centralized scheduler argument resolution
  sched_val <- scfg$compute_environment$scheduler
  valid_scheduler <- checkmate::test_subset(sched_val, c("slurm", "torque"), empty.ok = FALSE)

  enabled_steps <- c(
    if (isTRUE(scfg$flywheel_sync$enable)) "flywheel_sync",
    if (isTRUE(scfg$bids_conversion$enable)) "bids_conversion",
    if (isTRUE(scfg$bids_validation$enable)) "bids_validation",
    if (isTRUE(scfg$mriqc$enable)) "mriqc",
    if (isTRUE(scfg$fmriprep$enable)) "fmriprep",
    if (isTRUE(scfg$aroma$enable)) "aroma",
    if (isTRUE(scfg$postprocess$enable)) "postprocess",
    if (isTRUE(scfg$extract_rois$enable)) "extract_rois"
  )
  implicit_names <- names(implicit_stage_defaults())
  implicit_targets <- active_implicit_stages(scfg, if (is.null(selection)) enabled_steps else selection$steps)
  if (is.null(selection)) {
    implicit_targets <- union(implicit_targets, intersect(implicit_names, names(scfg)))
  }
  # Standalone validation already checked the explicitly enabled validator.
  implicit_targets <- setdiff(implicit_targets, enabled_steps)
  for (imp_stage in implicit_targets) {
    imp_cfg <- scfg[[imp_stage]]
    if (is.null(imp_cfg)) next
    if (!is.list(imp_cfg)) {
      if (!quiet) message("Invalid configuration block for implicit stage ", imp_stage, ".")
      gaps <- c(gaps, imp_stage)
      next
    }
    if (!is.null(imp_cfg$memgb) && !checkmate::test_number(imp_cfg$memgb, lower = 1, upper = 1000)) {
      if (!quiet) message("Invalid memgb setting in ", imp_stage, ".")
      gaps <- c(gaps, paste(imp_stage, "memgb", sep = "/"))
      scfg[[imp_stage]]$memgb <- NULL
    }
    if (!is.null(imp_cfg$nhours) && !checkmate::test_number(imp_cfg$nhours, lower = 0.1, upper = 1000)) {
      if (!quiet) message("Invalid nhours setting in ", imp_stage, ".")
      gaps <- c(gaps, paste(imp_stage, "nhours", sep = "/"))
      scfg[[imp_stage]]$nhours <- NULL
    }
    if (!is.null(imp_cfg$ncores) && !checkmate::test_number(imp_cfg$ncores, lower = 1, upper = 250)) {
      if (!quiet) message("Invalid ncores setting in ", imp_stage, ".")
      gaps <- c(gaps, paste(imp_stage, "ncores", sep = "/"))
      scfg[[imp_stage]]$ncores <- NULL
    }
    if ("sched_args" %in% names(imp_cfg)) {
      scfg[[imp_stage]]$sched_args <- validate_char(imp_cfg$sched_args)
    }
  }

  if (valid_scheduler) {
    # Validate project-wide compute_environment.scheduler_args first
    proj_sched_ok <- TRUE
    proj_sched_raw <- validate_char(scfg$compute_environment$scheduler_args)
    if (!all(is.na(proj_sched_raw))) {
      proj_err <- tryCatch({
        parse_scheduler_tokens(
          tokenize_scheduler_args(proj_sched_raw, scheduler = sched_val),
          scheduler = sched_val,
          source = "compute_environment.scheduler_args",
          allow_job_controls = FALSE
        )
        NULL
      }, error = function(e) conditionMessage(e))
      if (!is.null(proj_err)) {
        proj_sched_ok <- FALSE
        message("Invalid compute_environment/scheduler_args: ", proj_err)
        gaps <- c(gaps, "compute_environment/scheduler_args")
      }
    }

    if (proj_sched_ok) {
      check_stage_sched <- function(stage, stream = NULL, field = paste0(stage, "/sched_args")) {
        err <- tryCatch({
          resolve_job_sched_args(scfg, job_name = stage, stream = stream)
          NULL
        }, error = function(e) conditionMessage(e))
        if (!is.null(err)) {
          message("Invalid scheduler arguments for ", field, ": ", err)
          gaps <<- c(gaps, field)
        }
      }

      for (stage in intersect(enabled_steps, c("flywheel_sync", "bids_conversion", "bids_validation", "fmriprep", "mriqc", "aroma"))) {
        check_stage_sched(stage)
      }
      if ("postprocess" %in% enabled_steps) {
        pp_streams <- setdiff(names(scfg$postprocess), "enable")
        for (st in pp_streams) {
          check_stage_sched("postprocess", stream = st, field = paste0("postprocess/", st, "/sched_args"))
          check_stage_sched("postprocess_sentinel", stream = st, field = "postprocess_sentinel/sched_args")
        }
      }
      if ("extract_rois" %in% enabled_steps) {
        ex_streams <- setdiff(names(scfg$extract_rois), "enable")
        for (st in ex_streams) {
          check_stage_sched("extract_rois", stream = st, field = paste0("extract_rois/", st, "/sched_args"))
        }
      }
      for (imp_stage in setdiff(implicit_targets, "postprocess_sentinel")) {
        check_stage_sched(imp_stage)
      }
      if ("postprocess_sentinel" %in% implicit_targets && !("postprocess" %in% enabled_steps)) {
        check_stage_sched("postprocess_sentinel")
      }
    }
  }

  if (correct_problems) {
    if (length(gaps) > 0L) scfg <- setup_project(scfg, fields = gaps)
    attr(scfg, "gaps") <- NULL # remove gaps attr
    return(scfg)
  } else {
    success <- length(gaps) == 0L
    if (!success) attr(success, "gaps") <- gaps
    return(success)
  }

}


#' Validate postprocess configuration block
#' @param ppcfg a postprocess configuration block
#' @param quiet a flag indicating whether to suppress messages
#' @keywords internal
#' @noRd
validate_postprocess_config_single <- function(ppcfg, cfg_name = NULL, quiet = FALSE) {
  gaps <- c()

  # postprocess/input_regex
  if (!"input_regex" %in% names(ppcfg)) {
    gaps <- c(gaps, "postprocess/input_regex")
  } else if (!checkmate::test_string(ppcfg$input_regex)) {
    if (!quiet) message(glue("Invalid input_regex in $postprocess${cfg_name}. You will be asked for this."))
    gaps <- c(gaps, "postprocess/input_regex")
    ppcfg$input_regex <- NULL
  }

  # postprocess/bids_desc
  if (!"bids_desc" %in% names(ppcfg)) {
    gaps <- c(gaps, "postprocess/bids_desc")
  } else if (!checkmate::test_string(ppcfg$bids_desc)) {
    if (!quiet) message(glue("Invalid bids_desc in $postprocess${cfg_name}. You will be asked for this."))
    gaps <- c(gaps, "postprocess/bids_desc")
    ppcfg$bids_desc <- NULL
  }

  # postprocess/keep_intermediates
  if (!"keep_intermediates" %in% names(ppcfg)) {
    gaps <- c(gaps, "postprocess/keep_intermediates")
  } else if (!checkmate::test_flag(ppcfg$keep_intermediates)) {
    if (!quiet) message(glue("Invalid keep_intermediates in $postprocess${cfg_name}. You will be asked for this."))
    gaps <- c(gaps, "postprocess/keep_intermediates")
    ppcfg$keep_intermediates <- NULL
  }

  # postprocess/overwrite
  if (!"overwrite" %in% names(ppcfg)) {
    gaps <- c(gaps, "postprocess/overwrite")
  } else if (!checkmate::test_flag(ppcfg$overwrite)) {
    if (!quiet) message(glue("Invalid overwrite in $postprocess${cfg_name}. You will be asked for this."))
    gaps <- c(gaps, "postprocess/overwrite")
    ppcfg$overwrite <- NULL
  }

  # postprocess/tr
  if (!"tr" %in% names(ppcfg)) {
    gaps <- c(gaps, "postprocess/tr")
  } else if (!checkmate::test_number(ppcfg$tr, lower = 0.01, upper = 100)) {
    if (!quiet) message(glue("Invalid tr in $postprocess${cfg_name}. You will be asked for this."))
    gaps <- c(gaps, "postprocess/tr")
    ppcfg$tr <- NULL
  }

  # postprocess/validate_postproc_steps
  if (!"validate_postproc_steps" %in% names(ppcfg)) {
    gaps <- c(gaps, "postprocess/validate_postproc_steps")
  } else if (!checkmate::test_flag(ppcfg$validate_postproc_steps)) {
    if (!quiet) message(glue("Invalid validate_postproc_steps in $postprocess${cfg_name}. You will be asked for this."))
    gaps <- c(gaps, "postprocess/validate_postproc_steps")
    ppcfg$validate_postproc_steps <- NULL
  }

  # postprocess/stop_on_failed_validation
  if (!"stop_on_failed_validation" %in% names(ppcfg)) {
    gaps <- c(gaps, "postprocess/stop_on_failed_validation")
  } else if (!checkmate::test_flag(ppcfg$stop_on_failed_validation)) {
    if (!quiet) message(glue("Invalid stop_on_failed_validation in $postprocess${cfg_name}. You will be asked for this."))
    gaps <- c(gaps, "postprocess/stop_on_failed_validation")
    ppcfg$stop_on_failed_validation <- NULL
  }

  # validate temporal filtering
  if (is.null(ppcfg$temporal_filter$enable)) gaps <- c(gaps, "postprocess/temporal_filter/enable")
  if ("temporal_filter" %in% names(ppcfg) && isTRUE(ppcfg$temporal_filter$enable)) {
    lp <- ppcfg$temporal_filter$low_pass_hz
    hp <- ppcfg$temporal_filter$high_pass_hz

    # treat missing/blank entries as "disabled" (Inf/-Inf), matching setup_temporal_filter()
    if (is.null(lp) || (length(lp) == 1L && is.na(lp))) lp <- Inf
    if (is.null(hp) || (length(hp) == 1L && is.na(hp))) hp <- -Inf

    if (!checkmate::test_number(lp, finite = FALSE)) {
      if (!quiet) message(glue("Missing low_pass_hz in $postprocess${cfg_name}. You will be asked for this."))
      gaps <- c(gaps, "postprocess/temporal_filter/low_pass_hz")
      lp <- NULL
    } else if (is.finite(lp) && lp <= 0) {
      if (!quiet) message(glue("low_pass_hz <= 0 in $postprocess${cfg_name}; treating as disabled (no low-pass filter)."))
      lp <- Inf
    }

    if (!checkmate::test_number(hp, finite = FALSE)) {
      if (!quiet) message(glue("Missing high_pass_hz in $postprocess${cfg_name}. You will be asked for this."))
      gaps <- c(gaps, "postprocess/temporal_filter/high_pass_hz")
      hp <- NULL
    } else if (is.finite(hp) && hp <= 0) {
      if (!quiet) message(glue("high_pass_hz <= 0 in $postprocess${cfg_name}; treating as disabled (no high-pass filter)."))
      hp <- -Inf
    }

    ppcfg$temporal_filter$low_pass_hz <- lp
    ppcfg$temporal_filter$high_pass_hz <- hp

    if (is.null(lp) && is.null(hp)) {
      # both invalid values
      gaps <- unique(c(gaps, "postprocess/temporal_filter/low_pass_hz", "postprocess/temporal_filter/high_pass_hz"))
    } else if (is.infinite(lp) && is.infinite(hp)) {
      if (!quiet) message(glue("Both low_pass_hz and high_pass_hz are disabled in $postprocess${cfg_name}$temporal_filter. Provide at least one cutoff or disable the step."))
      gaps <- unique(c(gaps, "postprocess/temporal_filter/low_pass_hz", "postprocess/temporal_filter/high_pass_hz"))
    } else if (is.finite(lp) && is.finite(hp) && hp > lp) {
      if (!quiet) message(glue("high_pass_hz is greater than low_pass_hz $postprocess${cfg_name}$temporal_filter. You will be asked to respecify valid values."))
      gaps <- unique(c(gaps, "postprocess/temporal_filter/low_pass_hz", "postprocess/temporal_filter/high_pass_hz"))
      ppcfg$temporal_filter$low_pass_hz <- NULL
      ppcfg$temporal_filter$high_pass_hz <- NULL
    }
    if (!checkmate::test_string(ppcfg$temporal_filter$prefix)) {
      if (!quiet) message(glue("No valid prefix found for $postprocess${cfg_name}$temporal_filter. Defaulting to 'f'"))
      ppcfg$temporal_filter$prefix <- "f"
    }
    if (!checkmate::test_string(ppcfg$temporal_filter$method) || !(ppcfg$temporal_filter$method %in% c("fslmaths", "butterworth"))) {
      if (!quiet) message(glue("Invalid method in $postprocess${cfg_name}$temporal_filter. You will be asked for this."))
      gaps <- c(gaps, "postprocess/temporal_filter/method")
      ppcfg$temporal_filter$method <- NULL
    }
  }

  # validate motion parameter filtering
  motion_filter_cfg <- ppcfg$motion_filter
  if (!is.list(motion_filter_cfg)) motion_filter_cfg <- list()
  deprecated_present <- !is.null(motion_filter_cfg$band_stop_min) ||
    !is.null(motion_filter_cfg$band_stop_max)
  if (deprecated_present) {
    warned <- isTRUE(getOption("bg_warned_deprecated_motion_filter", FALSE))
    if (!quiet && !warned) {
      warning(
        "motion_filter$band_stop_min/band_stop_max are deprecated; use bandstop_min_bpm/bandstop_max_bpm instead.",
        call. = FALSE
      )
      options(bg_warned_deprecated_motion_filter = TRUE)
    }
    if (is.null(motion_filter_cfg$bandstop_min_bpm) && !is.null(motion_filter_cfg$band_stop_min)) {
      motion_filter_cfg$bandstop_min_bpm <- motion_filter_cfg$band_stop_min
    }
    if (is.null(motion_filter_cfg$bandstop_max_bpm) && !is.null(motion_filter_cfg$band_stop_max)) {
      motion_filter_cfg$bandstop_max_bpm <- motion_filter_cfg$band_stop_max
    }
  }

  confound_candidates <- unlist(list(
    ppcfg$confound_regression$columns,
    ppcfg$confound_regression$noproc_columns,
    ppcfg$confound_calculate$columns,
    ppcfg$confound_calculate$noproc_columns
  ), use.names = FALSE)

  if (length(confound_candidates) > 0L) {
    confound_candidates <- confound_candidates[!is.na(confound_candidates)]
    confound_candidates <- trimws(confound_candidates)
    confound_candidates <- confound_candidates[nzchar(confound_candidates)]
  }

  motion_shortcuts <- c("6p", "12p", "24p", "27p", "36p")
  motion_in_confounds <- length(confound_candidates) > 0L && any(
    grepl("^framewise_displacement", confound_candidates, ignore.case = TRUE) |
      grepl("^rot_", confound_candidates, ignore.case = TRUE) |
      grepl("^trans_", confound_candidates, ignore.case = TRUE) |
      tolower(confound_candidates) %in% motion_shortcuts
  )

  scrub_expr <- ppcfg$scrubbing$expression
  if (!is.null(scrub_expr)) scrub_expr <- scrub_expr[!is.na(scrub_expr)]
  motion_in_scrubbing <- length(scrub_expr) > 0L && any(
    grepl("framewise_displacement|rot_|trans_", scrub_expr, ignore.case = TRUE)
  )

  validate_motion_filter <- motion_in_confounds || motion_in_scrubbing || length(motion_filter_cfg) > 0L

  if (validate_motion_filter) {
    if (is.null(motion_filter_cfg$enable)) {
      gaps <- c(gaps, "postprocess/motion_filter/enable")
    } else if (!checkmate::test_flag(motion_filter_cfg$enable)) {
      if (!quiet) message(glue("Invalid enable flag in $postprocess${cfg_name}$motion_filter. You will be asked for this."))
      gaps <- c(gaps, "postprocess/motion_filter/enable")
      motion_filter_cfg$enable <- NULL
    }

    if (isTRUE(motion_filter_cfg$enable)) {
      filter_type <- motion_filter_cfg$filter_type
      if (is.null(filter_type)) {
        if (!is.null(motion_filter_cfg$lowpass_bpm)) {
          filter_type <- "lowpass"
        } else if (!is.null(motion_filter_cfg$bandstop_min_bpm) || !is.null(motion_filter_cfg$bandstop_max_bpm)) {
          filter_type <- "notch"
        }
      }
      if (!is.null(filter_type) && !filter_type %in% c("notch", "lowpass")) {
        if (!quiet) message(glue("Invalid filter_type in $postprocess${cfg_name}$motion_filter. You will be asked for this."))
        gaps <- c(gaps, "postprocess/motion_filter/filter_type")
        motion_filter_cfg$filter_type <- NULL
        filter_type <- NULL
      }
      if (is.null(filter_type)) {
        gaps <- c(gaps, "postprocess/motion_filter/filter_type")
      } else {
        motion_filter_cfg$filter_type <- filter_type
      }

      if (!is.null(filter_type) && filter_type == "notch") {
        if (checkmate::test_number(motion_filter_cfg$bandstop_min_bpm) &&
            checkmate::test_number(motion_filter_cfg$bandstop_max_bpm) &&
            motion_filter_cfg$bandstop_max_bpm < motion_filter_cfg$bandstop_min_bpm) {
          original_min <- motion_filter_cfg$bandstop_min_bpm
          motion_filter_cfg$bandstop_min_bpm <- motion_filter_cfg$bandstop_max_bpm
          motion_filter_cfg$bandstop_max_bpm <- original_min
          if (!quiet) message(glue("Reversed notch bounds for $postprocess${cfg_name}$motion_filter; using {motion_filter_cfg$bandstop_min_bpm}-{motion_filter_cfg$bandstop_max_bpm} BPM."))
        }
        if (!checkmate::test_number(motion_filter_cfg$bandstop_min_bpm, lower = 1, upper = 80)) {
          if (!quiet) message(glue("Invalid bandstop_min_bpm in $postprocess${cfg_name}$motion_filter. You will be asked for this."))
          gaps <- c(gaps, "postprocess/motion_filter/bandstop_min_bpm")
          motion_filter_cfg$bandstop_min_bpm <- NULL
        }
        if (!checkmate::test_number(motion_filter_cfg$bandstop_max_bpm, lower = 1, upper = 100)) {
          if (!quiet) message(glue("Invalid bandstop_max_bpm in $postprocess${cfg_name}$motion_filter. You will be asked for this."))
          gaps <- c(gaps, "postprocess/motion_filter/bandstop_max_bpm")
          motion_filter_cfg$bandstop_max_bpm <- NULL
        }
        if (!is.null(motion_filter_cfg$bandstop_min_bpm) && !is.null(motion_filter_cfg$bandstop_max_bpm) &&
            motion_filter_cfg$bandstop_max_bpm == motion_filter_cfg$bandstop_min_bpm) {
          if (!quiet) message(glue("Notch bounds must have nonzero bandwidth for $postprocess${cfg_name}$motion_filter. You will be asked for this."))
          gaps <- unique(c(gaps, "postprocess/motion_filter/bandstop_min_bpm", "postprocess/motion_filter/bandstop_max_bpm"))
          motion_filter_cfg$bandstop_min_bpm <- NULL
          motion_filter_cfg$bandstop_max_bpm <- NULL
        }
        if (is.null(motion_filter_cfg$filter_order)) {
          motion_filter_cfg$filter_order <- 4L
        } else if (!checkmate::test_integerish(motion_filter_cfg$filter_order, len = 1L, lower = 4L, upper = 10L) ||
                   motion_filter_cfg$filter_order %% 4L != 0L) {
          if (!quiet) message(glue("Invalid filter_order in $postprocess${cfg_name}$motion_filter. For notch filtering, it must be divisible by 4. You will be asked for this."))
          gaps <- c(gaps, "postprocess/motion_filter/filter_order")
          motion_filter_cfg$filter_order <- NULL
        }
      } else if (!is.null(filter_type) && filter_type == "lowpass") {
        if (!checkmate::test_number(motion_filter_cfg$lowpass_bpm, lower = 1, upper = 100)) {
          if (!quiet) message(glue("Invalid lowpass_bpm in $postprocess${cfg_name}$motion_filter. You will be asked for this."))
          gaps <- c(gaps, "postprocess/motion_filter/lowpass_bpm")
          motion_filter_cfg$lowpass_bpm <- NULL
        }
        if (is.null(motion_filter_cfg$filter_order)) {
          motion_filter_cfg$filter_order <- 2L
        } else if (!checkmate::test_integerish(motion_filter_cfg$filter_order, len = 1L, lower = 2L, upper = 10L) ||
                   motion_filter_cfg$filter_order %% 2L != 0L) {
          if (!quiet) message(glue("Invalid filter_order in $postprocess${cfg_name}$motion_filter. For low-pass filtering, it must be divisible by 2. You will be asked for this."))
          gaps <- c(gaps, "postprocess/motion_filter/filter_order")
          motion_filter_cfg$filter_order <- NULL
        }
      }
    }
  }

  if (length(motion_filter_cfg) == 0L) {
    if (validate_motion_filter) {
      ppcfg$motion_filter <- motion_filter_cfg
    } else {
      ppcfg$motion_filter <- NULL
    }
  } else {
    ppcfg$motion_filter <- motion_filter_cfg
  }

  # validate spatial smoothing
  if (is.null(ppcfg$spatial_smooth$enable)) gaps <- c(gaps, "postprocess/spatial_smooth/enable")
  if ("spatial_smooth" %in% names(ppcfg) && isTRUE(ppcfg$spatial_smooth$enable)) {
    if (!checkmate::test_number(ppcfg$spatial_smooth$fwhm_mm, lower = 0.1)) {
      if (!quiet) message(glue("Missing fwhm_mm in $postprocess${cfg_name}$spatial_smooth. You will be asked for this."))
      gaps <- c(gaps, "postprocess/spatial_smooth/fwhm_mm")
      ppcfg$spatial_smooth$fwhm_mm <- NULL
    }
    if (!checkmate::test_string(ppcfg$spatial_smooth$prefix)) {
      if (!quiet) message("No valid prefix found for $postprocess${cfg_name}$spatial_smooth. Defaulting to 's'")
      ppcfg$spatial_smooth$prefix <- "s"
    }
  }

  # validate intensity normalization
  if (is.null(ppcfg$intensity_normalize$enable)) gaps <- c(gaps, "postprocess/intensity_normalize/enable")
  if ("intensity_normalize" %in% names(ppcfg) && isTRUE(ppcfg$intensity_normalize$enable)) {
    mode <- ppcfg$intensity_normalize$mode
    if (is.null(mode)) mode <- "run_scalar"
    if (!checkmate::test_choice(mode, c("run_scalar", "voxel_psc"))) {
      if (!quiet) message(glue("Invalid mode in $postprocess${cfg_name}$intensity_normalize. You will be asked for this."))
      gaps <- c(gaps, "postprocess/intensity_normalize/mode")
      ppcfg$intensity_normalize$mode <- NULL
    } else {
      ppcfg$intensity_normalize$mode <- mode
    }

    if (identical(mode, "run_scalar")) {
      target <- ppcfg$intensity_normalize$target
      if (!checkmate::test_number(target, finite = TRUE, lower = 0.1)) {
        target <- ppcfg$intensity_normalize$global_median
      }
      if (!checkmate::test_number(target, finite = TRUE, lower = 0.1)) {
        if (!quiet) message(glue("Invalid target in $postprocess${cfg_name}$intensity_normalize. You will be asked for this."))
        gaps <- c(gaps, "postprocess/intensity_normalize/target")
        ppcfg$intensity_normalize$target <- NULL
      } else {
        ppcfg$intensity_normalize$target <- as.numeric(target)
      }
    }
    if (!checkmate::test_string(ppcfg$intensity_normalize$prefix)) {
      if (!quiet) message(glue("No valid prefix found for $postprocess${cfg_name}$intensity_normalize. Defaulting to 'n'"))
      ppcfg$intensity_normalize$prefix <- "n"
    }
  }

  # validate confound calculation
  if (is.null(ppcfg$confound_calculate$enable)) gaps <- c(gaps, "postprocess/confound_calculate/enable")
  if ("confound_calculate" %in% names(ppcfg) && isTRUE(ppcfg$confound_calculate$enable)) {
    if (!checkmate::test_flag(ppcfg$confound_calculate$include_header)) {
      if (!quiet) message(glue("Invalid include_header field in $postprocess${cfg_name}$confound_calculate. You will be asked for this."))
      gaps <- c(gaps, "postprocess/confound_calculate/include_header")
      ppcfg$confound_calculate$include_header <- NULL
    }
    if (!checkmate::test_flag(ppcfg$confound_calculate$demean)) {
      if (!quiet) message(glue("Invalid demean field in $postprocess${cfg_name}$confound_calculate. You will be asked for this."))
      gaps <- c(gaps, "postprocess/confound_calculate/demean")
      ppcfg$confound_calculate$demean <- NULL
    }
    if (!checkmate::test_character(ppcfg$confound_calculate$columns)) {
      if (!quiet) message(glue("Invalid columns field in $postprocess${cfg_name}$confound_calculate"))
      gaps <- c(gaps, "postprocess/confound_calculate/columns")
      ppcfg$confound_calculate$columns <- NULL
    }
    ppcfg$confound_calculate$noproc_columns <- validate_char(ppcfg$confound_calculate$noproc_columns, empty_value = NULL)
    if (!is.null(ppcfg$confound_calculate$noproc_columns) && !checkmate::test_character(ppcfg$confound_calculate$noproc_columns)) {
      if (!quiet) message(glue("Invalid noproc_columns field in $postprocess${cfg_name}$confound_calculate"))
      gaps <- c(gaps, "postprocess/confound_calculate/noproc_columns")
      ppcfg$confound_calculate$noproc_columns <- NULL
    }
  }

  # validate scrubbing
  if (is.null(ppcfg$scrubbing$enable)) gaps <- c(gaps, "postprocess/scrubbing/enable")
  if ("scrubbing" %in% names(ppcfg) && isTRUE(ppcfg$scrubbing$enable)) {
    if (!checkmate::test_string(ppcfg$scrubbing$expression)) {
      if (!quiet) message(glue("Invalid expression field in $postprocess${cfg_name}$scrubbing"))
      gaps <- c(gaps, "postprocess/scrubbing/expression")
      ppcfg$scrubbing$expression <- NULL
    }
    if (!checkmate::test_flag(ppcfg$scrubbing$add_to_confounds)) {
      if (!quiet) message(glue("Invalid add_to_confounds field in $postprocess${cfg_name}$scrubbing"))
      gaps <- c(gaps, "postprocess/scrubbing/add_to_confounds")
      ppcfg$scrubbing$add_to_confounds <- NULL
    }
    if (!checkmate::test_flag(ppcfg$scrubbing$interpolate)) {
      if (!quiet) message(glue("Invalid interpolate field in $postprocess${cfg_name}$scrubbing"))
      gaps <- c(gaps, "postprocess/scrubbing/interpolate")
      ppcfg$scrubbing$interpolate <- NULL
    }
    if (!checkmate::test_string(ppcfg$scrubbing$interpolate_prefix)) {
      if (!quiet) message(glue("No valid interpolate_prefix found for $postprocess${cfg_name}$scrubbing. Defaulting to 'i'"))
      ppcfg$scrubbing$interpolate_prefix <- "i"
    }
    if (!checkmate::test_flag(ppcfg$scrubbing$apply)) {
      if (!quiet) message(glue("Invalid apply field in $postprocess${cfg_name}$scrubbing"))
      gaps <- c(gaps, "postprocess/scrubbing/apply")
      ppcfg$scrubbing$apply <- NULL
    }
    if (!checkmate::test_string(ppcfg$scrubbing$prefix)) {
      if (!quiet) message(glue("No valid prefix found for $postprocess${cfg_name}$scrubbing. Defaulting to 'x'"))
      ppcfg$scrubbing$prefix <- "x"
    }
  }

  if (is.null(ppcfg$confound_regression$enable)) gaps <- c(gaps, "postprocess/confound_regression/enable")
  if ("confound_regression" %in% names(ppcfg) && isTRUE(ppcfg$confound_regression$enable)) {
    if (!checkmate::test_character(ppcfg$confound_regression$columns)) {
      if (!quiet) message(glue("Invalid columns field in $postprocess${cfg_name}$confound_regression"))
      gaps <- c(gaps, "postprocess/confound_regression/columns")
      ppcfg$confound_regression$columns <- NULL
    }
    ppcfg$confound_regression$noproc_columns <- validate_char(ppcfg$confound_regression$noproc_columns, empty_value = NULL)
    if (!is.null(ppcfg$confound_regression$noproc_columns) && !checkmate::test_character(ppcfg$confound_regression$noproc_columns)) {
      if (!quiet) message(glue("Invalid noproc_columns field in $postprocess${cfg_name}$confound_regression."))
      gaps <- c(gaps, "postprocess/confound_regression/noproc_columns")
      ppcfg$confound_regression$noproc_columns <- NULL
    }
    if (!checkmate::test_string(ppcfg$confound_regression$prefix)) {
      if (!quiet) message(glue("No valid prefix found for $postprocess${cfg_name}$confound_regression. Defaulting to 'r'"))
      ppcfg$confound_regression$prefix <- "r"
    }
  }

  # validate apply_mask
  if (is.null(ppcfg$apply_mask$enable)) gaps <- c(gaps, "postprocess/apply_mask/enable")
  if ("apply_mask" %in% names(ppcfg) && isTRUE(ppcfg$apply_mask$enable)) {
    if (!checkmate::test_string(ppcfg$apply_mask$mask_file, null.ok = TRUE, na.ok = TRUE) || (!ppcfg$apply_mask$mask_file[1L] == "template" && !checkmate::test_file_exists(ppcfg$apply_mask$mask_file))) {
      if (!quiet) message(glue("Invalid mask_file in $postprocess${cfg_name}$apply_mask. You will be asked for this."))
      gaps <- c(gaps, "postprocess/apply_mask/mask_file")
      ppcfg$apply_mask$mask_file <- NULL
    }
    if (!checkmate::test_string(ppcfg$apply_mask$prefix)) {
      if (!quiet) message(glue("No valid prefix found for $postprocess${cfg_name}$apply_mask. Defaulting to 'm'"))
      ppcfg$apply_mask$prefix <- "m"
    }
  }

  # validate AROMA application
  if (is.null(ppcfg$apply_aroma$enable)) gaps <- c(gaps, "postprocess/apply_aroma/enable")
  if ("apply_aroma" %in% names(ppcfg) && isTRUE(ppcfg$apply_aroma$enable)) {
    if (!checkmate::test_flag(ppcfg$apply_aroma$nonaggressive)) {
      if (!quiet) message(glue("Invalid nonaggressive field in $postprocess${cfg_name}$apply_aroma. You will be asked for this."))
      gaps <- c(gaps, "postprocess/apply_aroma/nonaggressive")
      ppcfg$apply_aroma$nonaggressive <- NULL
    }
    if (!checkmate::test_string(ppcfg$apply_aroma$prefix)) {
      if (!quiet) message(glue("No valid prefix found for $postprocess${cfg_name}$apply_aroma. Defaulting to 'a'"))
      ppcfg$apply_aroma$prefix <- "a"
    }
  }

  # validate max_concurrent_images (job array concurrency throttle)
  if (!is.null(ppcfg$max_concurrent_images)) {
    if (!checkmate::test_integerish(ppcfg$max_concurrent_images, len = 1L, lower = 1L, upper = 100L)) {
      if (!quiet) message(glue("Invalid max_concurrent_images in $postprocess${cfg_name}. Must be an integer 1-100. You will be asked for this."))
      gaps <- c(gaps, "postprocess/max_concurrent_images")
      ppcfg$max_concurrent_images <- NULL
    } else {
      ppcfg$max_concurrent_images <- as.integer(ppcfg$max_concurrent_images)
    }
  } else {
    # default silently if not set (no gap — this is optional)
    ppcfg$max_concurrent_images <- 4L
  }

  if (!checkmate::test_flag(ppcfg$force_processing_order)) {
    gaps <- c(gaps, "postprocess/force_processing_order")
    ppcfg$force_processing_order <- FALSE
  }

  if (isTRUE(ppcfg$force_processing_order) && !checkmate::test_character(ppcfg$processing_steps)) {
    gaps <- c(gaps, "postprocess/processing_steps")
    ppcfg$processing_steps <- NULL
  }

  return(list(postprocess = ppcfg, gaps = gaps))
}

validate_postprocess_configs <- function(ppcfg, quiet = FALSE) {
  reserved <- c("enable")
  cfg_names <- setdiff(names(ppcfg), reserved)
  gaps <- c()
  for (nm in cfg_names) {
    # validate stream job settings
    ppcfg <- validate_job_settings(ppcfg, nm)
    if (!is.null(attr(ppcfg, "gaps"))) gaps <- c(gaps, paste0("postprocess/", attr(ppcfg, "gaps")))

    res <- validate_postprocess_config_single(ppcfg[[nm]], nm, quiet)
    ppcfg[[nm]] <- res$postprocess

    # if there are gaps, rename by config, like postprocess/ppcfg1/temporal_filter/prefix
    if (!is.null(res$gaps)) gaps <- c(gaps, paste0("postprocess/", nm, "/", sub("^postprocess/", "", res$gaps)))
  }
  return(list(postprocess = ppcfg, gaps = gaps))
}

validate_extract_configs <- function(ecfg, quiet = FALSE) {
  reserved <- c("enable")
  cfg_names <- setdiff(names(ecfg), reserved)
  gaps <- c()
  for (nm in cfg_names) {
    # validate stream job settings
    ecfg <- validate_job_settings(ecfg, nm)
    if (!is.null(attr(ecfg, "gaps"))) gaps <- c(gaps, paste0("extract_rois/", attr(ecfg, "gaps")))

    res <- validate_extract_config_single(ecfg[[nm]], nm, quiet)
    ecfg[[nm]] <- res$extract_rois

    # rename gaps by config, like extract_rois/ecfg1/correlation
    if (length(res$gaps)) {
      gaps <- c(gaps, paste0("extract_rois/", nm, "/", sub("^extract_rois/", "", res$gaps)))
    }
  }
  return(list(extract_rois = ecfg, gaps = gaps))
}

validate_extract_config_single <- function(ecfg, cfg_name = NULL, quiet = FALSE) {
  gaps <- c()

  if (!"input_streams" %in% names(ecfg)) {
    gaps <- c(gaps, "extract_rois/input_streams")
  } else if (!checkmate::test_character(ecfg$input_streams)) {
    if (!quiet) message(glue("Invalid input_streams in $extract_rois${cfg_name}. You will be asked for this."))
    gaps <- c(gaps, "extract_rois/input_streams")
    ecfg$input_streams <- NULL
  }

  if (!"atlases" %in% names(ecfg)) {
    gaps <- c(gaps, "extract_rois/atlases")
  } else {
    atlas_exists <- sapply(ecfg$atlases, validate_exists)
    if (any(!atlas_exists)) {
      which_bad <- ecfg$atlases[!atlas_exists]
      message(glue("Invalid atlases in $extract_rois${cfg_name}. You will be asked for these: {paste(which_bad, collapse=', ')}"))
      gaps <- c(gaps, "extract_rois/atlases") # would be nice to have more fine-grained control
    }
  }

  if ("mask_file" %in% names(ecfg)) {
    mask_val <- validate_char(ecfg$mask_file, empty_value = NULL)
    ecfg$mask_file <- mask_val
    if (!is.null(mask_val) && !checkmate::test_string(mask_val)) {
      if (!quiet) message(glue("Invalid mask_file in $extract_rois${cfg_name}. You will be asked for this."))
      gaps <- c(gaps, "extract_rois/mask_file")
      ecfg$mask_file <- NULL
    } else if (!is.null(mask_val) && !checkmate::test_file_exists(mask_val)) {
      if (!quiet) message(glue("mask_file not found for $extract_rois${cfg_name}: {mask_val}. You will be asked for this."))
      gaps <- c(gaps, "extract_rois/mask_file")
      ecfg$mask_file <- NULL
    }
  }

  if (is.null(ecfg$allow_atlas_resampling)) {
    ecfg$allow_atlas_resampling <- FALSE
  } else if (!checkmate::test_flag(ecfg$allow_atlas_resampling)) {
    if (!quiet) message(glue("Invalid allow_atlas_resampling in $extract_rois${cfg_name}. You will be asked for this."))
    gaps <- c(gaps, "extract_rois/allow_atlas_resampling")
    ecfg$allow_atlas_resampling <- NULL
  }

  if (!is.null(ecfg$atlas_space)) {
    ecfg$atlas_space <- validate_char(ecfg$atlas_space, empty_value = NULL)
  }
  atlas_filename_spaces <- if (checkmate::test_character(
    ecfg$atlases, min.len = 1L, any.missing = FALSE
  )) {
    bids_space_from_filename(ecfg$atlases)
  } else {
    NA_character_
  }
  needs_space_fallback <- any(is.na(atlas_filename_spaces))
  has_space_fallback <- checkmate::test_string(
    ecfg$atlas_space, min.chars = 1L
  )
  filename_space_conflict <- has_space_fallback && any(
    !is.na(atlas_filename_spaces) &
      atlas_filename_spaces != ecfg$atlas_space
  )
  if (isTRUE(ecfg$allow_atlas_resampling) && filename_space_conflict) {
    if (!quiet) message(glue("atlas_space conflicts with an atlas filename space entity in $extract_rois${cfg_name}. You will be asked to correct or remove the fallback."))
    gaps <- c(gaps, "extract_rois/atlas_space")
    ecfg$atlas_space <- NULL
  } else if (isTRUE(ecfg$allow_atlas_resampling) &&
             needs_space_fallback && !has_space_fallback) {
    if (!quiet) message(glue("atlas_space is required for atlas filenames without a space entity when allow_atlas_resampling is enabled in $extract_rois${cfg_name}. You will be asked for this."))
    gaps <- c(gaps, "extract_rois/atlas_space")
    ecfg$atlas_space <- NULL
  } else if (!is.null(ecfg$atlas_space) &&
             !checkmate::test_string(ecfg$atlas_space, min.chars = 1L)) {
    if (!quiet) message(glue("Invalid atlas_space in $extract_rois${cfg_name}. You will be asked for this."))
    gaps <- c(gaps, "extract_rois/atlas_space")
    ecfg$atlas_space <- NULL
  }

  if (!"roi_reduce" %in% names(ecfg)) {
    gaps <- c(gaps, "extract_rois/roi_reduce")
  } else if (!checkmate::test_string(ecfg$roi_reduce) ||
    !checkmate::test_subset(ecfg$roi_reduce, c("mean", "median", "pca", "huber"))) {

    message(glue("Invalid roir_reduce method in $extract_rois${cfg_name}. You will be asked for this."))
    gaps <- c(gaps, "extract_rois/roi_reduce")
  }

  if (!"rtoz" %in% names(ecfg)) {
    gaps <- c(gaps, "extract_rois/rtoz")
  } else if (!checkmate::test_flag(ecfg$rtoz)) {
    message(glue("Invalid rtoz in $extract_rois${cfg_name}. You will be asked for this."))
    gaps <- c(gaps, "extract_rois/rtoz")
  }

  if (is.null(ecfg$save_diagnostics)) {
    ecfg$save_diagnostics <- FALSE
  } else if (!checkmate::test_flag(ecfg$save_diagnostics)) {
    if (!quiet) message(glue("Invalid save_diagnostics in $extract_rois${cfg_name}. You will be asked for this."))
    gaps <- c(gaps, "extract_rois/save_diagnostics")
    ecfg$save_diagnostics <- NULL
  }

  if (!"min_vox_per_roi" %in% names(ecfg)) {
    gaps <- c(gaps, "extract_rois/min_vox_per_roi")
  } else {
    valid_min_vox <- tryCatch({
      parse_min_vox_per_roi(ecfg$min_vox_per_roi)
      TRUE
    }, error = function(e) FALSE)

    if (!valid_min_vox) {
      message(glue("Invalid min_vox_per_roi in $extract_rois${cfg_name}. You will be asked for this."))
      gaps <- c(gaps, "extract_rois/min_vox_per_roi")
    }
  }

  return(list(extract_rois = ecfg, gaps = gaps))

}
