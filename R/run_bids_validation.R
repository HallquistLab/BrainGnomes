#' Run BIDS validation on the project BIDS directory
#'
#' Submit validation independently for the configured BIDS dataset.
#' Runs combining conversion and preprocessing also use this function once.
#' By default validation must succeed before preprocessing starts. With
#' `preprocessing_start = "per_participant"` the report is informational.
#'
#' @param scfg A `bg_project_cfg` object, YAML configuration file, or project
#'   directory containing `project_config.yaml`. Defaults to the current working
#'   directory.
#' @param outfile The output HTML report path for bids-validator. Relative paths are
#'   written under \code{scfg$metadata$log_directory} (to avoid contaminating the BIDS
#'   dataset); absolute paths are used as provided. If \code{NULL}, the value stored in
#'   \code{scfg$bids_validation$outfile} is used.
#' @param wait_jobs Optional character vector of upstream scheduler job IDs that
#'   must complete before this validation job starts.
#' @param sequence_id Optional sequence ID used for job tracking. When omitted,
#'   BrainGnomes creates one so that the validation job still receives a job
#'   manifest and can be found as one tracked submission.
#' @return The job id returned by the scheduler.
#' @export
#' @examples
#' \dontrun{
#'   run_bids_validation(study_config, outfile = "bids_validator_output.html")
#' }
run_bids_validation <- function(scfg = getwd(), outfile = NULL, wait_jobs = NULL, sequence_id = NULL) {
  scfg <- project_config_from_input(scfg)
  checkmate::assert_class(scfg, "bg_project_cfg")
  if (is.null(sequence_id)) sequence_id <- uuid::UUIDgenerate()
  checkmate::assert_string(sequence_id)

  if (!validate_exists(scfg$compute_environment$bids_validator)) {
    stop("Cannot run BIDS validation without a bids_validator location.")
  }

  if (is.null(outfile)) outfile <- scfg$bids_validation$outfile
  if (is.null(outfile)) outfile <- "bids_validator_output.html"
  checkmate::assert_string(outfile)

  log_file <- file.path(scfg$metadata$log_directory, "bids_validation_log.txt")
  lg <- lgr::get_logger_glue("bids_validation")
  # The logger persists across projects in an interactive R session.
  previous <- lg$appenders$bids_validation_log
  if (!is.null(previous) && !identical(previous$destination, log_file)) {
    lg$remove_appender("bids_validation_log")
  }
  if (!"bids_validation_log" %in% names(lg$appenders)) {
    lg$add_appender(lgr::AppenderFile$new(log_file), name = "bids_validation_log")
  }
  log_level_value <- resolve_log_level(scfg$log_level)
  if (is.null(log_level_value)) log_level_value <- "INFO"
  set_logger_threshold(lg, log_level_value)

  env_variables <- c(
    generation_evidence = attr(scfg, "validation_evidence", exact = TRUE),
    generation_id = attr(scfg, "bids_generation", exact = TRUE),
    debug_pipeline = scfg$debug,
    pkg_dir = find.package(package = "BrainGnomes"),
    R_HOME = R.home(),
    log_file = log_file,
    stdout_log = glue::glue("{scfg$metadata$log_directory}/bids_validation_jobid-%j_{format(Sys.time(), '%d%b%Y_%H.%M.%S')}.out"),
    stderr_log = glue::glue("{scfg$metadata$log_directory}/bids_validation_jobid-%j_{format(Sys.time(), '%d%b%Y_%H.%M.%S')}.err"),
    upd_job_status_path = system.file("upd_job_status.R", package = "BrainGnomes"),
    log_level = log_level_value
  )

  bv_cfg <- resolve_stage_job_config(scfg, "bids_validation")$merged
  sched_script <- get_job_script(scfg, "bids_validation", subject_suffix = FALSE)
  sched_args <- get_job_sched_args(scfg, "bids_validation", stdout_log = env_variables["stdout_log"], stderr_log = env_variables["stderr_log"])

  tracking_args <- list(
    job_name = "bids_validation_project",
    sequence_id = sequence_id,
    n_nodes = 1
  )
  if (!is.null(bv_cfg$ncores)) tracking_args$n_cpus <- bv_cfg$ncores
  if (!is.null(bv_cfg$nhours)) tracking_args$wall_time <- hours_to_dhms(bv_cfg$nhours)
  if (!is.null(bv_cfg$memgb)) tracking_args$mem_total <- bv_cfg$memgb
  if (!is.null(scfg$compute_environment$scheduler)) tracking_args$scheduler <- scfg$compute_environment$scheduler
  tracking_args$scheduler_options <- sched_args
  tracking_args <- enrich_job_tracking_args(
    scfg, tracking_args,
    stage = "bids_validation", job_role = "project",
    stdout_log = unname(env_variables["stdout_log"]),
    stderr_log = unname(env_variables["stderr_log"])
  )
  
  if (!is.null(attr(scfg, "bids_generation", exact = TRUE)) || isTRUE(attr(scfg, "per_participant"))) {
    tracking_args$unit_key <- paste(tracking_args$unit_key, sequence_id, sep = "::")
    tracking_args$cohort_subjects <- attr(scfg, "cohort_subjects", exact = TRUE)
  }
  job_id <- submit_bids_validation(
    scfg,
    sub_dir = scfg$metadata$bids_directory,
    outfile = outfile,
    env_variables = env_variables,
    sched_script = sched_script,
    sched_args = sched_args,
    parent_ids = wait_jobs,
    lg = lg,
    tracking_sqlite_db = scfg$metadata$sqlite_db,
    tracking_args = tracking_args
  )

  invisible(job_id)
}
