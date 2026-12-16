# Centralized scheduler argument resolution, normalization, and redaction.
#
# All preview, validation, job-contract, top-level submission, implicit-stage,
# sentinel, and dynamic child submission paths resolve scheduler options through
# this module so precedence, option normalization, conflict detection,
# environment defaults, and redaction are identical everywhere.

#' Canonical built-in resource defaults for implicit pipeline stages
#'
#' @return A named list of default job resource records keyed by canonical
#'   implicit stage name.
#' @noRd
implicit_stage_defaults <- function() {
  list(
    fsaverage_setup = list(ncores = 1, memgb = 8, nhours = 0.15, sched_args = NA_character_),
    prefetch_templates = list(ncores = 1, memgb = 16, nhours = 0.5, sched_args = NA_character_),
    submit_subjects = list(ncores = 1, memgb = 4, nhours = 0.5, sched_args = NA_character_),
    bids_publication = list(ncores = 1, memgb = 4, nhours = 2, sched_args = NA_character_),
    bids_release = list(ncores = 1, memgb = 4, nhours = 2, sched_args = NA_character_),
    postprocess_sentinel = list(ncores = 1L, memgb = 2L, nhours = 0.25, sched_args = NA_character_)
  )
}

#' Built-in fallback resource defaults for optional implicit validation stage
#'
#' @return Named list of fallback defaults for `bids_validation` when invoked
#'   implicitly (for example, inside a gated cohort run) without explicit user
#'   resource configuration.
#' @noRd
implicit_validation_defaults <- function() {
  list(ncores = 1L, memgb = 4, nhours = 2, sched_args = NA_character_)
}

#' Canonicalize stage name aliases
#'
#' @param job_name Stage or job identifier.
#' @return Canonical stage identifier (maps legacy `"fsaverage"` to
#'   `"fsaverage_setup"`).
#' @noRd
canonical_stage_name <- function(job_name) {
  checkmate::assert_string(job_name)
  if (identical(job_name, "fsaverage")) return("fsaverage_setup")
  job_name
}

#' Normalize scheduler names to internal canonical form
#'
#' @param scheduler Configured scheduler name (`"slurm"`, `"sbatch"`,
#'   `"torque"`, `"qsub"`, `"sh"`, `"local"`).
#' @return Canonical scheduler string (`"slurm"`, `"torque"`, or `"sh"`).
#' @noRd
normalize_scheduler_family <- function(scheduler) {
  checkmate::assert_string(scheduler)
  key <- tolower(trimws(scheduler))
  if (key %in% c("slurm", "sbatch")) return("slurm")
  if (key %in% c("torque", "qsub", "pbs")) return("torque")
  if (key %in% c("sh", "local")) return("sh")
  stop("Unsupported scheduler: ", scheduler, call. = FALSE)
}

#' Normalize project-level and implicit-stage scheduler fields in a config
#'
#' Preserves user-supplied implicit stage overrides while normalizing empty
#' scheduler argument values to `NA_character_` and aliasing legacy
#' `scfg$fsaverage` records into `scfg$fsaverage_setup`.
#'
#' @param scfg Project configuration list.
#' @return Normalized project configuration list.
#' @noRd
normalize_project_scheduler_config <- function(scfg) {
  if (!is.list(scfg)) return(scfg)

  if (is.list(scfg$compute_environment) &&
      "scheduler_args" %in% names(scfg$compute_environment)) {
    scfg$compute_environment$scheduler_args <- validate_char(
      scfg$compute_environment$scheduler_args
    )
  }

  # Alias legacy `fsaverage` configuration into canonical `fsaverage_setup`
  # without discarding explicit `fsaverage_setup` fields. Use exact `[[` lookup
  # to avoid R's `$` partial-matching `fsaverage_setup`.
  if ("fsaverage" %in% names(scfg) && is.list(scfg[["fsaverage"]])) {
    if (!("fsaverage_setup" %in% names(scfg)) || !is.list(scfg[["fsaverage_setup"]])) {
      scfg[["fsaverage_setup"]] <- scfg[["fsaverage"]]
    } else {
      scfg[["fsaverage_setup"]] <- utils::modifyList(scfg[["fsaverage"]], scfg[["fsaverage_setup"]])
    }
    scfg[["fsaverage"]] <- NULL
  }

  implicit_names <- names(implicit_stage_defaults())
  for (stage in implicit_names) {
    if (!is.list(scfg[[stage]])) next
    if ("sched_args" %in% names(scfg[[stage]])) {
      scfg[[stage]]$sched_args <- validate_char(scfg[[stage]]$sched_args)
    }
    if ("cli_options" %in% names(scfg[[stage]])) {
      scfg[[stage]]$cli_options <- validate_char(scfg[[stage]]$cli_options)
    }
  }

  scfg
}

#' Merge built-in defaults and user configuration for a stage or stream
#'
#' @param scfg Project configuration object.
#' @param job_name Stage name (explicit, implicit, or legacy `"fsaverage"`).
#' @param stream Optional stream name for `postprocess`, `extract_rois`, or
#'   `postprocess_sentinel`.
#' @return A list with elements:
#'   - `stage`: canonical stage name
#'   - `stream`: stream name or `NULL`
#'   - `defaults`: built-in default resource list (empty list for explicit stages)
#'   - `configured`: user-configured stage/stream list
#'   - `merged`: merged resource/config record (`ncores`, `memgb`, `nhours`, `sched_args`, ...)
#'   - `is_implicit`: logical scalar
#' @noRd
resolve_stage_job_config <- function(scfg, job_name, stream = NULL) {
  checkmate::assert_list(scfg)
  checkmate::assert_string(job_name)
  if (!is.null(stream) && (length(stream) == 0L || is.na(stream[[1L]]) || !nzchar(stream[[1L]]))) {
    stream <- NULL
  }

  stage <- canonical_stage_name(job_name)
  implicit_map <- implicit_stage_defaults()
  is_implicit <- stage %in% names(implicit_map)

  defaults <- if (is_implicit) {
    implicit_map[[stage]]
  } else if (identical(stage, "bids_validation")) {
    implicit_validation_defaults()
  } else {
    list()
  }

  configured <- NULL
  if (stage %in% c("postprocess", "extract_rois") && !is.null(stream)) {
    if (is.list(scfg[[stage]]) && is.list(scfg[[stage]][[stream]])) {
      configured <- scfg[[stage]][[stream]]
    }
  } else if (identical(stage, "fsaverage_setup")) {
    legacy <- if ("fsaverage" %in% names(scfg) && is.list(scfg[["fsaverage"]])) scfg[["fsaverage"]] else list()
    modern <- if ("fsaverage_setup" %in% names(scfg) && is.list(scfg[["fsaverage_setup"]])) scfg[["fsaverage_setup"]] else list()
    if (length(legacy) > 0L || length(modern) > 0L) {
      configured <- utils::modifyList(legacy, modern)
    }
  } else if (is.list(scfg[[stage]])) {
    configured <- scfg[[stage]]
  }

  if (is.null(configured) && !is_implicit && !identical(stage, "bids_validation")) {
    stop("Cannot find job in scfg: ", job_name, call. = FALSE)
  }
  if (is.null(configured)) configured <- list()

  merged <- defaults
  for (field in names(configured)) {
    val <- configured[[field]]
    if (is.null(val)) next
    if (field %in% c("sched_args", "cli_options")) {
      norm_val <- validate_char(val)
      if (!all(is.na(norm_val))) merged[[field]] <- norm_val
    } else if (!(length(val) == 1L && is.na(val))) {
      merged[[field]] <- val
    }
  }

  # Normalize sched_args on both configured and merged records
  configured$sched_args <- validate_char(configured$sched_args)
  merged$sched_args <- validate_char(merged$sched_args)

  list(
    stage = stage,
    stream = stream,
    defaults = defaults,
    configured = configured,
    merged = merged,
    is_implicit = is_implicit
  )
}

#' Determine active implicit stages for a resolved set of steps
#'
#' @param scfg Project configuration list.
#' @param steps Character vector of enabled or selected stage names.
#' @return Character vector of implicit stage names active for those steps.
#' @noRd
active_implicit_stages <- function(scfg, steps) {
  steps <- unique(as.character(steps))
  steps <- steps[!is.na(steps) & nzchar(steps)]
  out <- character()
  if ("fmriprep" %in% steps) out <- c(out, "fsaverage_setup")
  if (any(steps %in% c("mriqc", "fmriprep", "aroma"))) out <- c(out, "prefetch_templates")
  if (needs_dicom_preflight(scfg, steps) ||
      ("flywheel_sync" %in% steps && length(setdiff(steps, "flywheel_sync")) > 0L)) {
    out <- c(out, "submit_subjects")
  }
  start <- preprocessing_start(scfg, steps)
  if (identical(start, "after_all")) {
    out <- c(out, "bids_publication", "bids_validation", "bids_release")
  } else if (identical(start, "per_participant")) {
    out <- c(out, "bids_validation")
  }
  if ("postprocess" %in% steps) out <- c(out, "postprocess_sentinel")
  unique(out)
}

#' Tokenize shell-style scheduler arguments while preserving quotes and escapes
#'
#' Handles scalar strings, multi-element vectors of option strings, and
#' already-split argv vectors whose value elements may contain spaces.
#' Strips leading `#SBATCH` / `#PBS` directive prefixes when present.
#'
#' @param args Character vector, scalar string, `NULL`, or `NA`.
#' @param scheduler Canonical scheduler family (`"slurm"` or `"torque"`).
#' @return Character vector of unquoted argument tokens.
#' @noRd
tokenize_scheduler_args <- function(args, scheduler = "slurm") {
  if (is.null(args) || length(args) == 0L) return(character())
  args <- as.character(args)
  args <- args[!is.na(args)]
  if (length(args) == 0L) return(character())

  # Split one shell-quoted string into unquoted argv tokens
  split_shell_string <- function(str) {
    chars <- strsplit(str, "", fixed = TRUE)[[1L]]
    n <- length(chars)
    tokens <- character()
    buf <- character()
    in_token <- FALSE
    quote_char <- ""
    i <- 1L

    while (i <= n) {
      ch <- chars[[i]]
      if (quote_char == "'") {
        if (ch == "'") {
          quote_char <- ""
        } else {
          buf <- c(buf, ch)
        }
        in_token <- TRUE
      } else if (quote_char == '"') {
        if (ch == '"') {
          quote_char <- ""
        } else if (ch == "\\" && i < n && chars[[i + 1L]] %in% c('"', "\\", "$", "`")) {
          i <- i + 1L
          buf <- c(buf, chars[[i]])
        } else {
          buf <- c(buf, ch)
        }
        in_token <- TRUE
      } else {
        if (grepl("^[[:space:]]$", ch)) {
          if (in_token) {
            tokens <- c(tokens, paste0(buf, collapse = ""))
            buf <- character()
            in_token <- FALSE
          }
        } else if (ch == "'" || ch == '"') {
          quote_char <- ch
          in_token <- TRUE
        } else if (ch == "\\") {
          if (i < n) {
            i <- i + 1L
            buf <- c(buf, chars[[i]])
            in_token <- TRUE
          } else {
            stop("Trailing escape backslash in scheduler arguments: ", str, call. = FALSE)
          }
        } else {
          buf <- c(buf, ch)
          in_token <- TRUE
        }
      }
      i <- i + 1L
    }

    if (nzchar(quote_char)) {
      stop("Unclosed quote in scheduler arguments.", call. = FALSE)
    }
    if (in_token) {
      tokens <- c(tokens, paste0(buf, collapse = ""))
    }
    tokens
  }

  # Strip leading #SBATCH or #PBS directive prefix from each line
  strip_directive_prefix <- function(elem) {
    lines <- strsplit(elem, "\r?\n", perl = TRUE)[[1L]]
    if (scheduler == "slurm") {
      lines <- sub("^\\s*#SBATCH\\s+", "", lines, ignore.case = TRUE)
    } else if (scheduler == "torque") {
      lines <- sub("^\\s*#PBS\\s+", "", lines, ignore.case = TRUE)
    }
    lines <- trimws(lines)
    lines[nzchar(lines)]
  }

  # Check whether a token is a standalone flag expecting a following value element
  expects_following_value <- function(tok) {
    if (!checkmate::test_string(tok) || !startsWith(tok, "-") || grepl("=", tok, fixed = TRUE)) {
      return(FALSE)
    }
    if (scheduler == "slurm") {
      spec <- slurm_option_lookup(tok)
      if (!is.null(spec)) return(identical(spec$takes_value, "required"))
      return(startsWith(tok, "--"))
    }
    if (scheduler == "torque") {
      spec <- torque_option_lookup(tok)
      if (!is.null(spec)) return(identical(spec$takes_value, "required"))
      return(FALSE)
    }
    FALSE
  }

  out <- character()
  for (raw_elem in args) {
    lines <- strip_directive_prefix(raw_elem)
    if (length(lines) == 0L) next
    for (line in lines) {
      prev_tok <- if (length(out) > 0L) out[[length(out)]] else NULL
      is_bare_value <- !startsWith(line, "-") && !is.null(prev_tok) && expects_following_value(prev_tok)
      if (is_bare_value) {
        # If the caller passed an explicitly quoted value (e.g. shQuote()), unquote it;
        # otherwise preserve an unquoted multi-word vector element verbatim as one token.
        trimmed <- trimws(line)
        wrapped_single <- startsWith(trimmed, "'") && endsWith(trimmed, "'") && nchar(trimmed) >= 2L
        wrapped_double <- startsWith(trimmed, '"') && endsWith(trimmed, '"') && nchar(trimmed) >= 2L
        if (wrapped_single || wrapped_double) {
          parsed <- split_shell_string(trimmed)
          if (length(parsed) == 1L) {
            out <- c(out, parsed)
          } else {
            out <- c(out, line)
          }
        } else {
          out <- c(out, line)
        }
      } else {
        out <- c(out, split_shell_string(line))
      }
    }
  }
  out
}

#' Slurm option metadata specification table
#'
#' @return A list of option specification entries.
#' @noRd
slurm_option_table <- function() {
  list(
    list(key = "nodes", aliases = c("-N", "--nodes"), takes_value = "required", repeatable = FALSE,
         conflict_group = NULL, controller_scope = "none", render_flag = "-N", render_style = "space", order_rank = 10L),
    list(key = "ntasks", aliases = c("-n", "--ntasks"), takes_value = "required", repeatable = FALSE,
         conflict_group = NULL, controller_scope = "none", render_flag = "-n", render_style = "space", order_rank = 20L),
    list(key = "time", aliases = c("-t", "--time"), takes_value = "required", repeatable = FALSE,
         conflict_group = NULL, controller_scope = "none", render_flag = "--time", render_style = "equals", order_rank = 30L),
    list(key = "mem", aliases = c("--mem"), takes_value = "required", repeatable = FALSE,
         conflict_group = "memory", controller_scope = "none", render_flag = "--mem", render_style = "equals", order_rank = 40L),
    list(key = "mem-per-gpu", aliases = c("--mem-per-gpu"), takes_value = "required", repeatable = FALSE,
         conflict_group = "memory", controller_scope = "none", render_flag = "--mem-per-gpu", render_style = "equals", order_rank = 40L),
    list(key = "mem-per-cpu", aliases = c("--mem-per-cpu"), takes_value = "required", repeatable = FALSE,
         conflict_group = "memory", controller_scope = "none", render_flag = "--mem-per-cpu", render_style = "equals", order_rank = 40L),
    list(key = "job-name", aliases = c("-J", "--job-name"), takes_value = "required", repeatable = FALSE,
         conflict_group = NULL, controller_scope = "config_forbidden", render_flag = "--job-name", render_style = "equals", order_rank = 50L),
    list(key = "output", aliases = c("-o", "--output"), takes_value = "required", repeatable = FALSE,
         conflict_group = NULL, controller_scope = "config_forbidden", render_flag = "--output", render_style = "equals", order_rank = 60L),
    list(key = "error", aliases = c("-e", "--error"), takes_value = "required", repeatable = FALSE,
         conflict_group = NULL, controller_scope = "config_forbidden", render_flag = "--error", render_style = "equals", order_rank = 70L),
    list(key = "array", aliases = c("-a", "--array"), takes_value = "required", repeatable = FALSE,
         conflict_group = NULL, controller_scope = "config_forbidden", render_flag = "--array", render_style = "equals", order_rank = 80L),
    list(key = "partition", aliases = c("-p", "--partition"), takes_value = "required", repeatable = FALSE,
         conflict_group = NULL, controller_scope = "none", render_flag = "--partition", render_style = "equals", order_rank = 100L),
    list(key = "reservation", aliases = c("--reservation"), takes_value = "required", repeatable = FALSE,
         conflict_group = NULL, controller_scope = "none", render_flag = "--reservation", render_style = "equals", order_rank = 110L),
    list(key = "account", aliases = c("-A", "--account"), takes_value = "required", repeatable = FALSE,
         conflict_group = NULL, controller_scope = "none", render_flag = "--account", render_style = "equals", order_rank = 120L),
    list(key = "qos", aliases = c("-q", "--qos"), takes_value = "required", repeatable = FALSE,
         conflict_group = NULL, controller_scope = "none", render_flag = "--qos", render_style = "equals", order_rank = 130L),
    list(key = "cpus-per-task", aliases = c("-c", "--cpus-per-task"), takes_value = "required", repeatable = FALSE,
         conflict_group = NULL, controller_scope = "none", render_flag = "--cpus-per-task", render_style = "equals", order_rank = 200L),
    list(key = "constraint", aliases = c("-C", "--constraint"), takes_value = "required", repeatable = FALSE,
         conflict_group = NULL, controller_scope = "none", render_flag = "--constraint", render_style = "equals", order_rank = 200L),
    list(key = "chdir", aliases = c("-D", "--chdir"), takes_value = "required", repeatable = FALSE,
         conflict_group = NULL, controller_scope = "none", render_flag = "--chdir", render_style = "equals", order_rank = 200L),
    list(key = "begin", aliases = c("-b", "--begin"), takes_value = "required", repeatable = FALSE,
         conflict_group = NULL, controller_scope = "none", render_flag = "--begin", render_style = "equals", order_rank = 200L),
    list(key = "comment", aliases = c("--comment"), takes_value = "required", repeatable = FALSE,
         conflict_group = NULL, controller_scope = "none", render_flag = "--comment", render_style = "equals", order_rank = 200L),
    list(key = "gpus", aliases = c("-G", "--gpus"), takes_value = "required", repeatable = FALSE,
         conflict_group = NULL, controller_scope = "none", render_flag = "--gpus", render_style = "equals", order_rank = 200L),
    list(key = "gres", aliases = c("--gres"), takes_value = "required", repeatable = TRUE,
         conflict_group = NULL, controller_scope = "none", render_flag = "--gres", render_style = "equals", order_rank = 200L),
    list(key = "mail-type", aliases = c("--mail-type"), takes_value = "required", repeatable = TRUE,
         conflict_group = NULL, controller_scope = "none", render_flag = "--mail-type", render_style = "equals", order_rank = 200L),
    list(key = "mail-user", aliases = c("--mail-user"), takes_value = "required", repeatable = FALSE,
         conflict_group = NULL, controller_scope = "none", render_flag = "--mail-user", render_style = "equals", order_rank = 200L),
    list(key = "bb", aliases = c("--bb"), takes_value = "required", repeatable = TRUE,
         conflict_group = NULL, controller_scope = "none", render_flag = "--bb", render_style = "equals", order_rank = 200L),
    list(key = "input", aliases = c("-i", "--input"), takes_value = "required", repeatable = FALSE,
         conflict_group = NULL, controller_scope = "none", render_flag = "--input", render_style = "equals", order_rank = 200L),
    list(key = "licenses", aliases = c("-L", "--licenses"), takes_value = "required", repeatable = FALSE,
         conflict_group = NULL, controller_scope = "none", render_flag = "--licenses", render_style = "equals", order_rank = 200L),
    list(key = "clusters", aliases = c("-M", "--clusters"), takes_value = "required", repeatable = FALSE,
         conflict_group = NULL, controller_scope = "none", render_flag = "--clusters", render_style = "equals", order_rank = 200L),
    list(key = "distribution", aliases = c("-m", "--distribution"), takes_value = "required", repeatable = FALSE,
         conflict_group = NULL, controller_scope = "none", render_flag = "--distribution", render_style = "equals", order_rank = 200L),
    list(key = "core-spec", aliases = c("-S", "--core-spec"), takes_value = "required", repeatable = FALSE,
         conflict_group = NULL, controller_scope = "none", render_flag = "--core-spec", render_style = "equals", order_rank = 200L),
    list(key = "nodelist", aliases = c("-w", "--nodelist"), takes_value = "required", repeatable = FALSE,
         conflict_group = NULL, controller_scope = "none", render_flag = "--nodelist", render_style = "equals", order_rank = 200L),
    list(key = "exclude", aliases = c("-x", "--exclude"), takes_value = "required", repeatable = FALSE,
         conflict_group = NULL, controller_scope = "none", render_flag = "--exclude", render_style = "equals", order_rank = 200L),
    list(key = "wckey", aliases = c("--wckey"), takes_value = "required", repeatable = FALSE,
         conflict_group = NULL, controller_scope = "none", render_flag = "--wckey", render_style = "equals", order_rank = 200L),
    list(key = "nice", aliases = c("--nice"), takes_value = "optional", repeatable = FALSE,
         conflict_group = NULL, controller_scope = "none", render_flag = "--nice", render_style = "equals", order_rank = 200L),
    list(key = "exclusive", aliases = c("--exclusive"), takes_value = "optional", repeatable = FALSE,
         conflict_group = NULL, controller_scope = "none", render_flag = "--exclusive", render_style = "equals", order_rank = 200L),
    list(key = "no-kill", aliases = c("-k", "--no-kill"), takes_value = "optional", repeatable = FALSE,
         conflict_group = NULL, controller_scope = "none", render_flag = "--no-kill", render_style = "equals", order_rank = 200L),
    list(key = "kill-on-invalid-dep", aliases = c("--kill-on-invalid-dep"), takes_value = "required", repeatable = FALSE,
         conflict_group = NULL, controller_scope = "none", render_flag = "--kill-on-invalid-dep", render_style = "equals", order_rank = 200L),
    list(key = "get-user-env", aliases = c("--get-user-env"), takes_value = "optional", repeatable = FALSE,
         conflict_group = NULL, controller_scope = "none", render_flag = "--get-user-env", render_style = "equals", order_rank = 200L),
    list(key = "requeue", aliases = c("--requeue"), takes_value = "none", repeatable = FALSE,
         conflict_group = "requeue", controller_scope = "none", render_flag = "--requeue", render_style = "flag", order_rank = 200L),
    list(key = "no-requeue", aliases = c("--no-requeue"), takes_value = "none", repeatable = FALSE,
         conflict_group = "requeue", controller_scope = "none", render_flag = "--no-requeue", render_style = "flag", order_rank = 200L),
    list(key = "hold", aliases = c("-H", "--hold"), takes_value = "none", repeatable = FALSE,
         conflict_group = NULL, controller_scope = "none", render_flag = "--hold", render_style = "flag", order_rank = 200L),
    list(key = "overcommit", aliases = c("-O", "--overcommit"), takes_value = "none", repeatable = FALSE,
         conflict_group = NULL, controller_scope = "none", render_flag = "--overcommit", render_style = "flag", order_rank = 200L),
    list(key = "oversubscribe", aliases = c("-s", "--oversubscribe"), takes_value = "none", repeatable = FALSE,
         conflict_group = NULL, controller_scope = "none", render_flag = "--oversubscribe", render_style = "flag", order_rank = 200L),
    # A submission must produce a real job ID for tracking and dependencies.
    list(key = "test-only", aliases = c("--test-only"), takes_value = "none", repeatable = FALSE,
         conflict_group = NULL, controller_scope = "always_forbidden", render_flag = "--test-only", render_style = "flag", order_rank = 200L),
    list(key = "quiet", aliases = c("-Q", "--quiet"), takes_value = "none", repeatable = FALSE,
         conflict_group = NULL, controller_scope = "always_forbidden", render_flag = "--quiet", render_style = "flag", order_rank = 200L),
    list(key = "wait", aliases = c("-W", "--wait"), takes_value = "none", repeatable = FALSE,
         conflict_group = NULL, controller_scope = "always_forbidden", render_flag = "--wait", render_style = "flag", order_rank = 200L),
    list(key = "verbose", aliases = c("-v", "--verbose"), takes_value = "none", repeatable = TRUE,
         conflict_group = NULL, controller_scope = "none", render_flag = "--verbose", render_style = "flag", order_rank = 200L),
    list(key = "dependency", aliases = c("-d", "--dependency"), takes_value = "required", repeatable = FALSE,
         conflict_group = NULL, controller_scope = "always_forbidden", render_flag = "--dependency", render_style = "equals", order_rank = 300L),
    list(key = "export", aliases = c("--export"), takes_value = "required", repeatable = FALSE,
         conflict_group = NULL, controller_scope = "always_forbidden", render_flag = "--export", render_style = "equals", order_rank = 300L),
    list(key = "export-file", aliases = c("--export-file"), takes_value = "required", repeatable = FALSE,
         conflict_group = NULL, controller_scope = "always_forbidden", render_flag = "--export-file", render_style = "equals", order_rank = 300L),
    list(key = "wrap", aliases = c("--wrap"), takes_value = "required", repeatable = FALSE,
         conflict_group = NULL, controller_scope = "always_forbidden", render_flag = "--wrap", render_style = "equals", order_rank = 300L)
  )
}

#' Look up a Slurm option specification by flag token
#'
#' @param flag Flag token such as `"-p"` or `"--partition"`.
#' @return Matching specification entry or `NULL`.
#' @noRd
slurm_option_lookup <- function(flag) {
  for (entry in slurm_option_table()) {
    if (flag %in% entry$aliases) return(entry)
  }
  NULL
}

#' PBS/Torque option metadata specification table
#'
#' @return A list of option specification entries.
#' @noRd
torque_option_table <- function() {
  list(
    list(key = "resource", aliases = c("-l"), takes_value = "required", repeatable = TRUE,
         conflict_group = NULL, controller_scope = "none", render_flag = "-l", render_style = "space", order_rank = 10L),
    list(key = "job-name", aliases = c("-N"), takes_value = "required", repeatable = FALSE,
         conflict_group = NULL, controller_scope = "config_forbidden", render_flag = "-N", render_style = "space", order_rank = 50L),
    list(key = "output", aliases = c("-o"), takes_value = "required", repeatable = FALSE,
         conflict_group = NULL, controller_scope = "config_forbidden", render_flag = "-o", render_style = "space", order_rank = 60L),
    list(key = "error", aliases = c("-e"), takes_value = "required", repeatable = FALSE,
         conflict_group = NULL, controller_scope = "config_forbidden", render_flag = "-e", render_style = "space", order_rank = 70L),
    list(key = "array", aliases = c("-t"), takes_value = "required", repeatable = FALSE,
         conflict_group = NULL, controller_scope = "config_forbidden", render_flag = "-t", render_style = "space", order_rank = 80L),
    list(key = "queue", aliases = c("-q"), takes_value = "required", repeatable = FALSE,
         conflict_group = NULL, controller_scope = "none", render_flag = "-q", render_style = "space", order_rank = 100L),
    list(key = "account", aliases = c("-A"), takes_value = "required", repeatable = FALSE,
         conflict_group = NULL, controller_scope = "none", render_flag = "-A", render_style = "space", order_rank = 120L),
    list(key = "W", aliases = c("-W"), takes_value = "required", repeatable = TRUE,
         conflict_group = NULL, controller_scope = "none", render_flag = "-W", render_style = "space", order_rank = 140L),
    list(key = "join", aliases = c("-j"), takes_value = "required", repeatable = FALSE,
         conflict_group = NULL, controller_scope = "none", render_flag = "-j", render_style = "space", order_rank = 200L),
    list(key = "mail-points", aliases = c("-m"), takes_value = "required", repeatable = FALSE,
         conflict_group = NULL, controller_scope = "none", render_flag = "-m", render_style = "space", order_rank = 200L),
    list(key = "mail-users", aliases = c("-M"), takes_value = "required", repeatable = FALSE,
         conflict_group = NULL, controller_scope = "none", render_flag = "-M", render_style = "space", order_rank = 200L),
    list(key = "project", aliases = c("-P"), takes_value = "required", repeatable = FALSE,
         conflict_group = NULL, controller_scope = "none", render_flag = "-P", render_style = "space", order_rank = 200L),
    list(key = "priority", aliases = c("-p"), takes_value = "required", repeatable = FALSE,
         conflict_group = NULL, controller_scope = "none", render_flag = "-p", render_style = "space", order_rank = 200L),
    list(key = "rerunnable", aliases = c("-r"), takes_value = "required", repeatable = FALSE,
         conflict_group = NULL, controller_scope = "none", render_flag = "-r", render_style = "space", order_rank = 200L),
    list(key = "shell", aliases = c("-S"), takes_value = "required", repeatable = FALSE,
         conflict_group = NULL, controller_scope = "none", render_flag = "-S", render_style = "space", order_rank = 200L),
    list(key = "user-list", aliases = c("-u"), takes_value = "required", repeatable = FALSE,
         conflict_group = NULL, controller_scope = "none", render_flag = "-u", render_style = "space", order_rank = 200L),
    list(key = "begin", aliases = c("-a"), takes_value = "required", repeatable = FALSE,
         conflict_group = NULL, controller_scope = "none", render_flag = "-a", render_style = "space", order_rank = 200L),
    list(key = "checkpoint", aliases = c("-c"), takes_value = "required", repeatable = FALSE,
         conflict_group = NULL, controller_scope = "none", render_flag = "-c", render_style = "space", order_rank = 200L),
    list(key = "chdir", aliases = c("-d"), takes_value = "required", repeatable = FALSE,
         conflict_group = NULL, controller_scope = "none", render_flag = "-d", render_style = "space", order_rank = 200L),
    list(key = "keep", aliases = c("-k"), takes_value = "required", repeatable = FALSE,
         conflict_group = NULL, controller_scope = "none", render_flag = "-k", render_style = "space", order_rank = 200L),
    list(key = "suppress-id", aliases = c("-z"), takes_value = "none", repeatable = FALSE,
         conflict_group = NULL, controller_scope = "always_forbidden", render_flag = "-z", render_style = "flag", order_rank = 200L),
    list(key = "interactive", aliases = c("-I"), takes_value = "none", repeatable = FALSE,
         conflict_group = NULL, controller_scope = "always_forbidden", render_flag = "-I", render_style = "flag", order_rank = 200L),
    list(key = "export-all", aliases = c("-V"), takes_value = "none", repeatable = FALSE,
         conflict_group = NULL, controller_scope = "none", render_flag = "-V", render_style = "flag", order_rank = 210L),
    list(key = "hold", aliases = c("-h"), takes_value = "none", repeatable = FALSE,
         conflict_group = NULL, controller_scope = "none", render_flag = "-h", render_style = "flag", order_rank = 200L),
    list(key = "export", aliases = c("-v"), takes_value = "required", repeatable = FALSE,
         conflict_group = NULL, controller_scope = "always_forbidden", render_flag = "-v", render_style = "space", order_rank = 300L)
  )
}

#' Look up a PBS/Torque option specification by flag token
#'
#' @param flag Flag token such as `"-q"` or `"-l"`.
#' @return Matching specification entry or `NULL`.
#' @noRd
torque_option_lookup <- function(flag) {
  for (entry in torque_option_table()) {
    if (flag %in% entry$aliases) return(entry)
  }
  NULL
}

#' Map Slurm SBATCH_* environment variables to canonical option definitions
#'
#' @return Named list keyed by `SBATCH_*` environment variable name.
#' @noRd
slurm_env_option_map <- function() {
  list(
    SBATCH_ACCOUNT = list(key = "account", takes_value = "required"),
    SBATCH_ACCTG_FREQ = list(key = "acctg-freq", takes_value = "required"),
    SBATCH_CLUSTERS = list(key = "clusters", takes_value = "required"),
    SBATCH_CONSTRAINT = list(key = "constraint", takes_value = "required"),
    SBATCH_CORE_SPEC = list(key = "core-spec", takes_value = "required"),
    SBATCH_CPU_FREQ = list(key = "cpu-freq", takes_value = "required"),
    SBATCH_CPUS_PER_GPU = list(key = "cpus-per-gpu", takes_value = "required"),
    SBATCH_DELAY_BOOT = list(key = "delay-boot", takes_value = "required"),
    SBATCH_DISTRIBUTION = list(key = "distribution", takes_value = "required"),
    SBATCH_ERROR = list(key = "error", takes_value = "required"),
    SBATCH_EXCLUSIVE = list(key = "exclusive", takes_value = "optional"),
    SBATCH_DEPENDENCY = list(key = "dependency", takes_value = "required", controller_only = TRUE),
    SBATCH_EXPORT = list(key = "export", takes_value = "required", controller_only = TRUE),
    SBATCH_GET_USER_ENV = list(key = "get-user-env", takes_value = "optional"),
    SBATCH_GPUS = list(key = "gpus", takes_value = "required"),
    SBATCH_GPUS_PER_NODE = list(key = "gpus-per-node", takes_value = "required"),
    SBATCH_GPUS_PER_TASK = list(key = "gpus-per-task", takes_value = "required"),
    SBATCH_GRES = list(key = "gres", takes_value = "required"),
    SBATCH_GRES_FLAGS = list(key = "gres-flags", takes_value = "required"),
    SBATCH_HINT = list(key = "hint", takes_value = "required"),
    SBATCH_IGNORE_PBS = list(key = "ignore-pbs", takes_value = "none"),
    SBATCH_JOB_NAME = list(key = "job-name", takes_value = "required"),
    SBATCH_MAIL_TYPE = list(key = "mail-type", takes_value = "required"),
    SBATCH_MAIL_USER = list(key = "mail-user", takes_value = "required"),
    SBATCH_MEM_BIND = list(key = "mem-bind", takes_value = "required"),
    SBATCH_MEM_PER_CPU = list(key = "mem-per-cpu", takes_value = "required", conflict_group = "memory"),
    SBATCH_MEM_PER_GPU = list(key = "mem-per-gpu", takes_value = "required", conflict_group = "memory"),
    SBATCH_MEM_PER_NODE = list(key = "mem", takes_value = "required", conflict_group = "memory"),
    SBATCH_NETWORK = list(key = "network", takes_value = "required"),
    SBATCH_NICE = list(key = "nice", takes_value = "optional"),
    SBATCH_NO_KILL = list(key = "no-kill", takes_value = "optional"),
    SBATCH_NO_REQUEUE = list(key = "no-requeue", takes_value = "none", conflict_group = "requeue"),
    SBATCH_OPEN_MODE = list(key = "open-mode", takes_value = "required"),
    SBATCH_OUTPUT = list(key = "output", takes_value = "required"),
    SBATCH_OVERCOMMIT = list(key = "overcommit", takes_value = "none"),
    SBATCH_PARTITION = list(key = "partition", takes_value = "required"),
    SBATCH_POWER = list(key = "power", takes_value = "required"),
    SBATCH_PROFILE = list(key = "profile", takes_value = "required"),
    SBATCH_QOS = list(key = "qos", takes_value = "required"),
    SBATCH_REQUEUE = list(key = "requeue", takes_value = "none", conflict_group = "requeue"),
    SBATCH_RESERVATION = list(key = "reservation", takes_value = "required"),
    SBATCH_SIGNAL = list(key = "signal", takes_value = "required"),
    SBATCH_TIMELIMIT = list(key = "time", takes_value = "required"),
    SBATCH_TIMELIMIT_MIN = list(key = "time-min", takes_value = "required"),
    SBATCH_TRES_PER_TASK = list(key = "tres-per-task", takes_value = "required"),
    SBATCH_WAIT = list(key = "wait", takes_value = "none", controller_only = TRUE),
    SBATCH_WAIT_ALL_NODES = list(key = "wait-all-nodes", takes_value = "required"),
    SBATCH_WCKEY = list(key = "wckey", takes_value = "required")
  )
}

#' Parse a PBS `-l` resource list into structured option entries
#'
#' @param raw_value Value following `-l` (e.g. `"nodes=1:ppn=4,walltime=02:00:00"`).
#' @param source Label identifying the layer providing this option.
#' @return List of canonical option entry lists.
#' @noRd
parse_torque_resource_entries <- function(raw_value, source) {
  parts <- strsplit(raw_value, ",", fixed = TRUE)[[1L]]
  parts <- trimws(parts)
  parts <- parts[nzchar(parts)]
  if (length(parts) == 0L) {
    stop("Empty PBS resource specification (-l) in ", source, ".", call. = FALSE)
  }

  single_keys <- c(
    "nodes", "select", "walltime", "mem", "pmem", "vmem", "pvmem", "ncpus",
    "mpiprocs", "ompthreads", "place", "advres", "qos", "cput", "pcput",
    "file", "nice", "host", "arch"
  )
  order_map <- c(nodes = 10L, select = 10L, walltime = 20L, mem = 30L, pmem = 30L)

  entries <- list()
  for (part in parts) {
    eq <- regexpr("=", part, fixed = TRUE)[[1L]]
    if (eq > 0L) {
      res_key <- tolower(trimws(substr(part, 1L, eq - 1L)))
      res_val <- substring(part, eq + 1L)
      if (!nzchar(res_key) || !nzchar(res_val)) {
        stop("Malformed PBS resource argument '-l ", part, "' in ", source, ".", call. = FALSE)
      }
      rendered <- paste0(res_key, "=", res_val)
    } else {
      res_key <- tolower(trimws(part))
      rendered <- res_key
    }
    conflict_group <- if (res_key %in% c("mem", "pmem")) {
      "memory"
    } else if (res_key %in% c("nodes", "select")) {
      "placement"
    } else {
      NULL
    }
    rank <- if (res_key %in% names(order_map)) order_map[[res_key]] else 150L
    entries[[length(entries) + 1L]] <- list(
      key = paste0("l:", res_key),
      value = rendered,
      repeatable = !(res_key %in% single_keys),
      conflict_group = conflict_group,
      render_flag = "-l",
      render_style = "space",
      order_rank = rank,
      source = source
    )
  }
  entries
}

#' Parse a PBS `-W` attribute list into structured option entries
#'
#' Rejects controller-owned `depend=...` attributes while preserving
#' non-dependency attributes such as `group_list=...` and `x=FLAGS:ADVRES:...`.
#'
#' @param raw_value Value following `-W`.
#' @param source Label identifying the layer providing this option.
#' @return List of canonical option entry lists.
#' @noRd
parse_torque_w_entries <- function(raw_value, source) {
  parts <- strsplit(raw_value, ",", fixed = TRUE)[[1L]]
  parts <- trimws(parts)
  parts <- parts[nzchar(parts)]
  if (length(parts) == 0L) {
    stop("Empty PBS -W attribute specification in ", source, ".", call. = FALSE)
  }
  entries <- list()
  for (part in parts) {
    eq <- regexpr("=", part, fixed = TRUE)[[1L]]
    attr_key <- if (eq > 0L) tolower(trimws(substr(part, 1L, eq - 1L))) else tolower(trimws(part))
    if (identical(attr_key, "block") &&
        !tolower(trimws(substring(part, eq + 1L))) %in% c("false", "no", "0")) {
      stop("Blocking PBS submission in ", source,
           " conflicts with controller-owned asynchronous job tracking.", call. = FALSE)
    }
    if (identical(attr_key, "depend")) {
      stop(
        "Scheduler option '-W ", part, "' in ", source,
        " conflicts with controller-owned dependency management.",
        call. = FALSE
      )
    }
    entries[[length(entries) + 1L]] <- list(
      key = paste0("W:", attr_key),
      value = part,
      repeatable = identical(attr_key, "x"),
      conflict_group = NULL,
      render_flag = "-W",
      render_style = "space",
      order_rank = 140L,
      source = source
    )
  }
  entries
}

#' Parse tokenized scheduler arguments into normalized canonical entries
#'
#' @param tokens Character vector of tokens from `tokenize_scheduler_args()`.
#' @param scheduler Canonical scheduler family (`"slurm"` or `"torque"`).
#' @param source Descriptive source label for error messages.
#' @param allow_job_controls Logical; if `FALSE`, controller-owned per-job
#'   options (`job-name`, `output`, `error`, `array`) raise an explicit conflict
#'   error. Dependency, export, and wrap options always raise a conflict error.
#' @return A list of normalized option entry lists.
#' @noRd
parse_scheduler_tokens <- function(tokens, scheduler = "slurm",
                                   source = "scheduler arguments",
                                   allow_job_controls = FALSE) {
  if (length(tokens) == 0L) return(list())
  entries <- list()
  i <- 1L
  n <- length(tokens)

  check_controller_conflict <- function(spec, raw_flag) {
    if (identical(spec$controller_scope, "always_forbidden")) {
      stop(
        "Scheduler option '", raw_flag, "' in ", source,
        " conflicts with controller-owned scheduler management.",
        call. = FALSE
      )
    }
    if (!isTRUE(allow_job_controls) && identical(spec$controller_scope, "config_forbidden")) {
      stop(
        "Scheduler option '", raw_flag, "' in ", source,
        " conflicts with controller-owned job metadata (", spec$key, ").",
        call. = FALSE
      )
    }
  }

  # Reject a missing required value before it consumes another option.
  # Attached values can start with a dash, as can negative numbers.
  check_required_value <- function(flag, value, attached) {
    if (!nzchar(trimws(value)) || (!attached && grepl("^-(?:-|[[:alpha:]])", value, perl = TRUE))) {
      stop("Missing value for scheduler option '", flag, "' in ", source, ".", call. = FALSE)
    }
  }

  while (i <= n) {
    tok <- tokens[[i]]
    if (!startsWith(tok, "-") || identical(tok, "-") || identical(tok, "--")) {
      stop("Unexpected positional argument in ", source, ": '", tok, "'.", call. = FALSE)
    }

    if (scheduler == "slurm") {
      has_eq <- FALSE
      flag <- tok
      attached_val <- NA_character_

      if (startsWith(tok, "--")) {
        eq <- regexpr("=", tok, fixed = TRUE)[[1L]]
        if (eq > 0L) {
          has_eq <- TRUE
          flag <- substr(tok, 1L, eq - 1L)
          attached_val <- substring(tok, eq + 1L)
        }
      } else if (nchar(tok) > 2L) {
        # Short flag with attached value (e.g. -pgeneral, -n4, -p=general)
        # or repeated short flag (e.g. -vv).
        short_flag <- substr(tok, 1L, 2L)
        rest <- substring(tok, 3L)
        spec_short <- slurm_option_lookup(short_flag)
        if (!is.null(spec_short) && spec_short$takes_value %in% c("required", "optional")) {
          flag <- short_flag
          has_eq <- TRUE
          attached_val <- sub("^=", "", rest)
        } else if (grepl("^-v+$", tok)) {
          # Expand -vv into repeated --verbose flags
          for (k in seq_len(nchar(tok) - 1L)) {
            entries[[length(entries) + 1L]] <- list(
              key = "verbose", value = NA_character_, repeatable = TRUE,
              conflict_group = NULL, render_flag = "--verbose",
              render_style = "flag", order_rank = 200L, source = source
            )
          }
          i <- i + 1L
          next
        } else {
          flag <- short_flag
          has_eq <- TRUE
          attached_val <- sub("^=", "", rest)
        }
      }

      spec <- slurm_option_lookup(flag)
      if (!is.null(spec)) {
        check_controller_conflict(spec, flag)
        if (identical(spec$takes_value, "none")) {
          if (has_eq) {
            stop("Scheduler flag '", flag, "' in ", source, " does not accept a value.", call. = FALSE)
          }
          val <- NA_character_
        } else if (identical(spec$takes_value, "optional")) {
          val <- if (has_eq) attached_val else NA_character_
        } else {
          if (has_eq) {
            val <- attached_val
          } else if (i < n) {
            i <- i + 1L
            val <- tokens[[i]]
          } else {
            stop("Missing value for scheduler option '", flag, "' in ", source, ".", call. = FALSE)
          }
        }
        if (identical(spec$takes_value, "required")) check_required_value(flag, val, has_eq)
        entries[[length(entries) + 1L]] <- list(
          key = spec$key,
          value = val,
          repeatable = isTRUE(spec$repeatable),
          conflict_group = spec$conflict_group,
          render_flag = spec$render_flag,
          render_style = if (is.na(val)) "flag" else spec$render_style,
          order_rank = spec$order_rank,
          source = source
        )
      } else {
        # Preserve unknown/site-specific Slurm option cleanly
        is_long <- startsWith(flag, "--")
        key <- if (is_long) sub("^--", "", flag) else paste0("short:", sub("^-", "", flag))
        if (has_eq) {
          val <- attached_val
          style <- if (is_long) "equals" else "space"
        } else if (i < n && !startsWith(tokens[[i + 1L]], "-")) {
          i <- i + 1L
          val <- tokens[[i]]
          style <- if (is_long) "equals" else "space"
        } else {
          val <- NA_character_
          style <- "flag"
        }
        entries[[length(entries) + 1L]] <- list(
          key = key,
          value = val,
          repeatable = FALSE,
          conflict_group = NULL,
          render_flag = flag,
          render_style = style,
          order_rank = 220L,
          source = source
        )
      }
    } else if (scheduler == "torque") {
      has_eq <- FALSE
      flag <- tok
      attached_val <- NA_character_
      if (!startsWith(tok, "--") && nchar(tok) > 2L) {
        short_flag <- substr(tok, 1L, 2L)
        spec_short <- torque_option_lookup(short_flag)
        # Combined switches can conceal -z, -I or a controller-owned option.
        if (!is.null(spec_short) && identical(spec_short$takes_value, "none")) {
          flag <- short_flag
          tokens <- append(tokens, paste0("-", substring(tok, 3L)), after = i)
          n <- n + 1L
        }
        if (!is.null(spec_short) && identical(spec_short$takes_value, "required")) {
          flag <- short_flag
          has_eq <- TRUE
          attached_val <- substring(tok, 3L)
        }
      } else if (startsWith(tok, "--")) {
        eq <- regexpr("=", tok, fixed = TRUE)[[1L]]
        if (eq > 0L) {
          has_eq <- TRUE
          flag <- substr(tok, 1L, eq - 1L)
          attached_val <- substring(tok, eq + 1L)
        }
      }

      spec <- torque_option_lookup(flag)
      if (!is.null(spec)) {
        check_controller_conflict(spec, flag)
        if (identical(spec$takes_value, "none")) {
          val <- NA_character_
        } else if (has_eq) {
          val <- attached_val
        } else if (i < n) {
          i <- i + 1L
          val <- tokens[[i]]
        } else {
          stop("Missing value for scheduler option '", flag, "' in ", source, ".", call. = FALSE)
        }

        if (identical(spec$takes_value, "required")) check_required_value(flag, val, has_eq)
        if (identical(spec$key, "resource")) {
          entries <- c(entries, parse_torque_resource_entries(val, source))
        } else if (identical(spec$key, "W")) {
          entries <- c(entries, parse_torque_w_entries(val, source))
        } else {
          entries[[length(entries) + 1L]] <- list(
            key = spec$key,
            value = val,
            repeatable = isTRUE(spec$repeatable),
            conflict_group = spec$conflict_group,
            render_flag = spec$render_flag,
            render_style = if (is.na(val)) "flag" else spec$render_style,
            order_rank = spec$order_rank,
            source = source
          )
        }
      } else {
        is_long <- startsWith(flag, "--")
        key <- if (is_long) sub("^--", "", flag) else paste0("short:", sub("^-", "", flag))
        if (has_eq) {
          val <- attached_val
          style <- if (is_long) "equals" else "space"
        } else if (i < n && !startsWith(tokens[[i + 1L]], "-")) {
          i <- i + 1L
          val <- tokens[[i]]
          style <- if (is_long) "equals" else "space"
        } else {
          val <- NA_character_
          style <- "flag"
        }
        entries[[length(entries) + 1L]] <- list(
          key = key,
          value = val,
          repeatable = FALSE,
          conflict_group = NULL,
          render_flag = flag,
          render_style = style,
          order_rank = 220L,
          source = source
        )
      }
    }

    i <- i + 1L
  }

  entries
}

#' Read scheduler environment default entries (lowest precedence layer)
#'
#' @param scheduler Canonical scheduler family (`"slurm"` or `"torque"`).
#' @param env Optional named character vector of environment variables; defaults
#'   to the current process environment (`Sys.getenv()`).
#' @return A list with `entries` (parsed canonical entries) and `raw` (named
#'   character vector of observed non-empty scheduler environment variables).
#' @noRd
read_scheduler_env_defaults <- function(scheduler = "slurm", env = NULL) {
  if (is.null(env)) env <- Sys.getenv()
  env_names <- names(env)
  if (is.null(env_names) || length(env) == 0L) {
    return(list(entries = list(), raw = character()))
  }
  env <- stats::setNames(as.character(env), env_names)

  entries <- list()
  observed <- character()

  if (scheduler == "slurm") {
    env_map <- slurm_env_option_map()
    for (var_name in names(env_map)) {
      if (!var_name %in% names(env)) next
      val <- env[[var_name]]
      if (is.na(val) || !nzchar(trimws(val))) next
      observed[[var_name]] <- val
      info <- env_map[[var_name]]
      if (isTRUE(info$controller_only)) next

      spec <- slurm_option_lookup(paste0("--", info$key))
      if (identical(info$takes_value, "none")) {
        flag_val <- tolower(trimws(val))
        if (flag_val %in% c("0", "false", "no", "off")) next
        entry_val <- NA_character_
      } else if (identical(info$takes_value, "optional") && tolower(trimws(val)) %in% c("1", "true", "yes")) {
        entry_val <- NA_character_
      } else {
        entry_val <- val
      }

      entries[[length(entries) + 1L]] <- list(
        key = info$key,
        value = entry_val,
        repeatable = if (!is.null(spec)) isTRUE(spec$repeatable) else FALSE,
        conflict_group = if (!is.null(info$conflict_group)) info$conflict_group else if (!is.null(spec)) spec$conflict_group else NULL,
        render_flag = if (!is.null(spec)) spec$render_flag else paste0("--", info$key),
        render_style = if (is.na(entry_val)) "flag" else if (!is.null(spec)) spec$render_style else "equals",
        order_rank = if (!is.null(spec)) spec$order_rank else 200L,
        source = paste0("env:", var_name),
        env_var = var_name
      )
    }
  } else if (scheduler == "torque") {
    if ("PBS_ACCOUNT" %in% names(env)) {
      val <- env[["PBS_ACCOUNT"]]
      if (!is.na(val) && nzchar(trimws(val))) {
        observed[["PBS_ACCOUNT"]] <- val
        entries[[length(entries) + 1L]] <- list(
          key = "account",
          value = val,
          repeatable = FALSE,
          conflict_group = NULL,
          render_flag = "-A",
          render_style = "space",
          order_rank = 120L,
          source = "env:PBS_ACCOUNT",
          env_var = "PBS_ACCOUNT"
        )
      }
    }
  }

  list(entries = entries, raw = observed)
}

#' Merge ordered precedence layers of canonical scheduler entries
#'
#' Later layers override earlier layers on matching canonical key or shared
#' conflict group (e.g., `--mem` vs `--mem-per-cpu`, `--requeue` vs
#' `--no-requeue`, PBS `-l mem` vs `-l pmem`). Repeatable options preserve
#' distinct values while deduplicating exact duplicates.
#'
#' @param layers List of entry lists in increasing precedence order.
#' @return Merged list of canonical option entries in deterministic render order.
#' @noRd
merge_scheduler_entries <- function(layers) {
  merged <- list()

  for (layer in layers) {
    if (length(layer) == 0L) next
    for (entry in layer) {
      if (isTRUE(entry$repeatable)) {
        # Environment defaults fill omissions only, even for repeatable flags.
        if (is.null(entry$env_var)) {
          merged <- Filter(function(old) is.null(old$env_var) || old$key != entry$key, merged)
        }
        # Each -v increases verbosity. Deduplicate identical resource requests.
        dup <- vapply(merged, function(existing) {
          identical(existing$key, entry$key) && identical(existing$value, entry$value)
        }, logical(1))
        if (any(dup) && entry$key != "verbose") next
        merged[[length(merged) + 1L]] <- entry
      } else {
        # Remove any prior entry with the same canonical key or conflict group
        keep <- vapply(merged, function(existing) {
          same_key <- identical(existing$key, entry$key)
          same_group <- !is.null(entry$conflict_group) &&
            !is.null(existing$conflict_group) &&
            identical(existing$conflict_group, entry$conflict_group)
          !(same_key || same_group)
        }, logical(1))
        merged <- merged[keep]
        merged[[length(merged) + 1L]] <- entry
      }
    }
  }

  if (length(merged) == 0L) return(list())
  ranks <- vapply(merged, function(e) as.integer(if (is.null(e$order_rank)) 200L else e$order_rank), integer(1))
  ord <- order(ranks, seq_along(merged))
  merged[ord]
}

#' Render merged canonical scheduler entries to an argv vector and shell string
#'
#' @param entries Merged list of canonical entries from `merge_scheduler_entries()`.
#' @return List with `args` (character vector of raw argv tokens) and
#'   `command_string` (shell-quoted scalar string).
#' @noRd
render_scheduler_entries <- function(entries) {
  argv <- character()
  shell_tokens <- character()

  for (entry in entries) {
    if (identical(entry$render_style, "flag") || is.na(entry$value)) {
      argv <- c(argv, entry$render_flag)
      shell_tokens <- c(shell_tokens, shell_quote_scheduler_token(entry$render_flag))
    } else if (identical(entry$render_style, "space")) {
      argv <- c(argv, entry$render_flag, entry$value)
      shell_tokens <- c(
        shell_tokens,
        shell_quote_scheduler_token(entry$render_flag),
        shell_quote_scheduler_token(entry$value)
      )
    } else {
      tok <- paste0(entry$render_flag, "=", entry$value)
      argv <- c(argv, tok)
      shell_tokens <- c(shell_tokens, shell_quote_scheduler_token(tok))
    }
  }

  list(
    args = argv,
    command_string = paste(shell_tokens, collapse = " ")
  )
}

#' Shell-quote one scheduler argument token only when necessary
#'
#' Keeps simple tokens (`-N`, `1`, `--time=02:00:00`, `-l`, `nodes=1:ppn=4`)
#' clean and readable, while quoting values containing whitespace or shell
#' metacharacters (`--comment='cohort run 1'`).
#'
#' @param token Scalar character token.
#' @return Shell-safe character scalar.
#' @noRd
shell_quote_scheduler_token <- function(token) {
  checkmate::assert_string(token)
  if (!nzchar(token)) return("''")
  if (grepl("^[A-Za-z0-9_./:@%+=,-]+$", token)) return(token)
  if (startsWith(token, "--") && grepl("=", token, fixed = TRUE)) {
    eq <- regexpr("=", token, fixed = TRUE)[[1L]]
    lhs <- substr(token, 1L, eq - 1L)
    rhs <- substring(token, eq + 1L)
    if (grepl("^[A-Za-z0-9_-]+$", sub("^--", "", lhs))) {
      return(paste0(lhs, "=", shQuote(rhs, type = "sh")))
    }
  }
  shQuote(token, type = "sh")
}

#' Build canonical resource option entries from structured resource fields
#'
#' @param scheduler Canonical scheduler family (`"slurm"` or `"torque"`).
#' @param ncores Numeric CPU count or `NULL`.
#' @param nhours Numeric walltime hours or `NULL`.
#' @param memgb Numeric memory in GB or `NULL`.
#' @param include_nodes Logical; include `-N 1` on Slurm.
#' @param source Descriptive source label.
#' @return List of canonical option entries.
#' @noRd
resource_scheduler_entries <- function(scheduler, ncores = NULL, nhours = NULL,
                                       memgb = NULL, include_nodes = FALSE,
                                       source = "stage resources") {
  tokens <- character()
  has_num <- function(x) !is.null(x) && length(x) == 1L && !is.na(x)

  if (scheduler == "slurm") {
    if (isTRUE(include_nodes)) tokens <- c(tokens, "-N", "1")
    if (has_num(ncores)) tokens <- c(tokens, "-n", as.character(ncores))
    if (has_num(nhours)) tokens <- c(tokens, paste0("--time=", hours_to_dhms(nhours)))
    if (has_num(memgb)) tokens <- c(tokens, paste0("--mem=", memgb, "g"))
  } else if (scheduler == "torque") {
    if (has_num(ncores)) {
      tokens <- c(tokens, "-l", paste0("nodes=1:ppn=", ncores))
    } else if (isTRUE(include_nodes)) {
      tokens <- c(tokens, "-l", "nodes=1")
    }
    if (has_num(nhours)) tokens <- c(tokens, "-l", paste0("walltime=", hours_to_dhms(nhours)))
    if (has_num(memgb)) tokens <- c(tokens, "-l", paste0("mem=", memgb, "gb"))
  }

  parse_scheduler_tokens(tokens, scheduler = scheduler, source = source, allow_job_controls = TRUE)
}

#' Resolve scheduler arguments centrally for a BrainGnomes stage or job
#'
#' Merges scheduler options in strictly increasing precedence:
#' 1. Scheduler environment defaults (`SBATCH_*` on Slurm; `PBS_ACCOUNT` on PBS/Torque)
#' 2. Built-in stage resources (including `-N 1` and implicit stage defaults)
#' 3. Project-wide `compute_environment.scheduler_args`
#' 4. Stage overrides (explicit stage resources + stage `sched_args`, with empty
#'    stage arguments treated as inheritance; debug resource overrides when
#'    `isTRUE(scfg$debug)`)
#' 5. Explicit invocation overrides (`jobid_str`, `stdout_log`, `stderr_log`,
#'    `array`, and `overrides`)
#'
#' @param scfg Project configuration object (`bg_project_cfg`).
#' @param job_name Stage or job name (explicit, implicit, or legacy `"fsaverage"`).
#' @param jobid_str Optional job name override. Defaults to `job_name` with
#'   whitespace stripped.
#' @param stdout_log Optional stdout log file path.
#' @param stderr_log Optional stderr log file path.
#' @param stream Optional stream name for `postprocess`, `extract_rois`, or
#'   `postprocess_sentinel`.
#' @param array Optional job array specification (e.g. `"0-3%2"`).
#' @param overrides Optional character vector of explicit invocation overrides.
#' @param env Optional named character vector of environment variables used for
#'   environment-default inspection (defaults to `Sys.getenv()`).
#' @return A list with `scheduler`, `stage`, `stream`, `resources`, `entries`,
#'   `args` (argv vector), `command_string` (shell-quoted string),
#'   `env_defaults` (observed env vars), and `env_overridden` (env vars
#'   overridden by higher-precedence configuration).
#' @noRd
resolve_job_sched_args <- function(scfg = NULL, job_name, jobid_str = NULL,
                                   stdout_log = NULL, stderr_log = NULL,
                                   stream = NULL, array = NULL, overrides = NULL,
                                   env = NULL) {
  checkmate::assert_class(scfg, "bg_project_cfg")
  checkmate::assert_string(job_name)
  checkmate::assert_string(jobid_str, null.ok = TRUE)
  checkmate::assert_string(stdout_log, null.ok = TRUE)
  checkmate::assert_string(stderr_log, null.ok = TRUE)
  checkmate::assert_string(stream, null.ok = TRUE)
  checkmate::assert_string(array, null.ok = TRUE)

  scheduler <- normalize_scheduler_family(scfg$compute_environment$scheduler)
  stage_info <- resolve_stage_job_config(scfg, job_name, stream = stream)
  stage <- stage_info$stage

  if (is.null(jobid_str)) jobid_str <- job_name
  jobid_str <- gsub("\\s", "", jobid_str)

  if (scheduler == "sh") {
    return(list(
      scheduler = "sh",
      stage = stage,
      stream = stage_info$stream,
      resources = list(
        ncores = stage_info$merged$ncores,
        memgb = stage_info$merged$memgb,
        nhours = stage_info$merged$nhours
      ),
      entries = list(),
      args = character(),
      command_string = "",
      env_defaults = character(),
      env_overridden = character()
    ))
  }

  # Layer 1: Scheduler environment defaults (fills omissions only)
  env_info <- read_scheduler_env_defaults(scheduler = scheduler, env = env)

  # Layer 2: Built-in stage resources
  builtin_entries <- resource_scheduler_entries(
    scheduler = scheduler,
    ncores = stage_info$defaults$ncores,
    nhours = stage_info$defaults$nhours,
    memgb = stage_info$defaults$memgb,
    include_nodes = TRUE,
    source = paste0(stage, " built-in defaults")
  )

  # Layer 3: Project-wide compute_environment.scheduler_args
  project_raw <- validate_char(scfg$compute_environment$scheduler_args)
  project_tokens <- if (all(is.na(project_raw))) character() else {
    tokenize_scheduler_args(project_raw, scheduler = scheduler)
  }
  project_entries <- parse_scheduler_tokens(
    project_tokens, scheduler = scheduler,
    source = "compute_environment.scheduler_args",
    allow_job_controls = FALSE
  )

  # Layer 4: Stage overrides
  # For postprocess_sentinel, inherit the owning postprocess stream's sched_args
  # before applying the sentinel's own lightweight resources and optional overrides
  # so partition/reservation overrides on a stream flow to its sentinel without
  # inflating sentinel memory or walltime.
  sentinel_parent_entries <- list()
  if (identical(stage, "postprocess_sentinel")) {
    stream_cfg <- if (!is.null(stage_info$stream) &&
      is.list(scfg$postprocess) && is.list(scfg$postprocess[[stage_info$stream]])) {
      scfg$postprocess[[stage_info$stream]]
    } else if (is.list(scfg$postprocess) && !is.null(scfg$postprocess$sched_args)) {
      scfg$postprocess
    } else {
      NULL
    }
    if (!is.null(stream_cfg)) {
      parent_raw <- validate_char(stream_cfg$sched_args)
      if (!all(is.na(parent_raw))) {
        parent_tokens <- tokenize_scheduler_args(parent_raw, scheduler = scheduler)
        sentinel_parent_entries <- parse_scheduler_tokens(
          parent_tokens, scheduler = scheduler,
          source = paste0("postprocess", if (!is.null(stage_info$stream)) paste0(".", stage_info$stream) else "", ".sched_args"),
          allow_job_controls = FALSE
        )
      }
    }
  }

  configured_res <- stage_info$configured
  stage_res_ncores <- configured_res$ncores
  stage_res_nhours <- configured_res$nhours
  stage_res_memgb <- configured_res$memgb
  if (isTRUE(scfg$debug)) {
    stage_res_memgb <- 4
    stage_res_nhours <- 0.1
    stage_res_ncores <- 1
  }

  stage_res_entries <- resource_scheduler_entries(
    scheduler = scheduler,
    ncores = stage_res_ncores,
    nhours = stage_res_nhours,
    memgb = stage_res_memgb,
    include_nodes = FALSE,
    source = paste0(stage, " resources")
  )

  stage_raw <- validate_char(stage_info$configured$sched_args)
  stage_label <- if (!is.null(stage_info$stream)) {
    paste0(stage, ".", stage_info$stream, ".sched_args")
  } else {
    paste0(stage, ".sched_args")
  }
  stage_arg_entries <- if (all(is.na(stage_raw))) list() else {
    parse_scheduler_tokens(
      tokenize_scheduler_args(stage_raw, scheduler = scheduler),
      scheduler = scheduler,
      source = stage_label,
      allow_job_controls = FALSE
    )
  }

  # Layer 5: Explicit invocation overrides (job name, logs, array, explicit overrides)
  invoc_tokens <- character()
  if (scheduler == "slurm") {
    if (checkmate::test_string(jobid_str, min.chars = 1L)) {
      invoc_tokens <- c(invoc_tokens, paste0("--job-name=", jobid_str))
    }
    if (checkmate::test_string(stdout_log, min.chars = 1L)) {
      invoc_tokens <- c(invoc_tokens, paste0("--output=", stdout_log))
    }
    if (checkmate::test_string(stderr_log, min.chars = 1L)) {
      invoc_tokens <- c(invoc_tokens, paste0("--error=", stderr_log))
    }
    if (checkmate::test_string(array, min.chars = 1L)) {
      invoc_tokens <- c(invoc_tokens, paste0("--array=", array))
    }
  } else if (scheduler == "torque") {
    if (checkmate::test_string(jobid_str, min.chars = 1L)) {
      invoc_tokens <- c(invoc_tokens, "-N", jobid_str)
    }
    if (checkmate::test_string(stdout_log, min.chars = 1L)) {
      invoc_tokens <- c(invoc_tokens, "-o", stdout_log)
    }
    if (checkmate::test_string(stderr_log, min.chars = 1L)) {
      invoc_tokens <- c(invoc_tokens, "-e", stderr_log)
    }
    if (checkmate::test_string(array, min.chars = 1L)) {
      invoc_tokens <- c(invoc_tokens, "-t", array)
    }
  }
  invoc_base_entries <- parse_scheduler_tokens(
    invoc_tokens, scheduler = scheduler,
    source = "invocation options",
    allow_job_controls = TRUE
  )

  override_raw <- validate_char(overrides)
  override_entries <- if (all(is.na(override_raw))) list() else {
    parse_scheduler_tokens(
      tokenize_scheduler_args(override_raw, scheduler = scheduler),
      scheduler = scheduler,
      source = "invocation overrides",
      allow_job_controls = TRUE
    )
  }

  layers <- if (identical(stage, "postprocess_sentinel")) {
    # For sentinels, inherited parent stream sched_args sit beneath the
    # sentinel's own lightweight resource defaults so stream memory/time flags
    # cannot accidentally bloat the sentinel while partition/reservation persist.
    list(
      env_info$entries,
      project_entries,
      sentinel_parent_entries,
      builtin_entries,
      stage_res_entries,
      stage_arg_entries,
      invoc_base_entries,
      override_entries
    )
  } else {
    list(
      env_info$entries,
      builtin_entries,
      project_entries,
      stage_res_entries,
      stage_arg_entries,
      invoc_base_entries,
      override_entries
    )
  }

  merged <- merge_scheduler_entries(layers)
  rendered <- render_scheduler_entries(merged)

  # Track which observed environment defaults were overridden by explicit config
  surviving_env <- unique(unlist(lapply(merged, function(e) {
    if (!is.null(e$env_var)) e$env_var else character()
  })))
  overridden_env <- setdiff(names(env_info$raw), surviving_env)

  eff_resources <- list(
    ncores = if (isTRUE(scfg$debug)) 1 else stage_info$merged$ncores,
    memgb = if (isTRUE(scfg$debug)) 4 else stage_info$merged$memgb,
    nhours = if (isTRUE(scfg$debug)) 0.1 else stage_info$merged$nhours
  )

  list(
    scheduler = scheduler,
    stage = stage,
    stream = stage_info$stream,
    resources = eff_resources,
    entries = merged,
    args = rendered$args,
    command_string = rendered$command_string,
    env_defaults = env_info$raw,
    env_overridden = overridden_env
  )
}

#' Resolve scheduler arguments for a dynamic child submission (e.g. postprocess array)
#'
#' Parses the parent's resolved scheduler arguments, overrides per-child job
#' identity, logs, and array spec through the centralized normalizer, and
#' respects scheduler environment defaults for any omitted options.
#'
#' @param scheduler Scheduler name (`"slurm"`, `"sbatch"`, `"torque"`, `"qsub"`).
#' @param parent_sched_args Inherited scheduler argument string or vector.
#' @param job_name Optional child job name.
#' @param stdout_log Optional child stdout log path.
#' @param stderr_log Optional child stderr log path.
#' @param array Optional child job array specification.
#' @param overrides Optional extra child override arguments.
#' @param env Optional named environment vector (defaults to `Sys.getenv()`).
#' @return A list with `scheduler`, `entries`, `args`, `command_string`,
#'   `env_defaults`, and `env_overridden`.
#' @noRd
resolve_child_sched_args <- function(scheduler, parent_sched_args = NULL,
                                     job_name = NULL, stdout_log = NULL,
                                     stderr_log = NULL, array = NULL,
                                     overrides = NULL, env = NULL) {
  family <- normalize_scheduler_family(scheduler)
  if (family == "sh") {
    return(list(
      scheduler = "sh", entries = list(), args = character(),
      command_string = "", env_defaults = character(), env_overridden = character()
    ))
  }

  env_info <- read_scheduler_env_defaults(scheduler = family, env = env)

  parent_raw <- validate_char(parent_sched_args)
  parent_entries <- if (all(is.na(parent_raw))) list() else {
    parsed <- parse_scheduler_tokens(
      tokenize_scheduler_args(parent_raw, scheduler = family),
      scheduler = family,
      source = "inherited child scheduler_options",
      allow_job_controls = TRUE
    )
    # Strip parent job identity/log/array flags so child values cleanly replace them
    Filter(function(e) !e$key %in% c("job-name", "output", "error", "array"), parsed)
  }

  invoc_tokens <- character()
  if (family == "slurm") {
    if (checkmate::test_string(job_name, min.chars = 1L)) {
      invoc_tokens <- c(invoc_tokens, paste0("--job-name=", gsub("\\s", "", job_name)))
    }
    if (checkmate::test_string(stdout_log, min.chars = 1L)) {
      invoc_tokens <- c(invoc_tokens, paste0("--output=", stdout_log))
    }
    if (checkmate::test_string(stderr_log, min.chars = 1L)) {
      invoc_tokens <- c(invoc_tokens, paste0("--error=", stderr_log))
    }
    if (checkmate::test_string(array, min.chars = 1L)) {
      invoc_tokens <- c(invoc_tokens, paste0("--array=", array))
    }
  } else if (family == "torque") {
    if (checkmate::test_string(job_name, min.chars = 1L)) {
      invoc_tokens <- c(invoc_tokens, "-N", gsub("\\s", "", job_name))
    }
    if (checkmate::test_string(stdout_log, min.chars = 1L)) {
      invoc_tokens <- c(invoc_tokens, "-o", stdout_log)
    }
    if (checkmate::test_string(stderr_log, min.chars = 1L)) {
      invoc_tokens <- c(invoc_tokens, "-e", stderr_log)
    }
    if (checkmate::test_string(array, min.chars = 1L)) {
      invoc_tokens <- c(invoc_tokens, "-t", array)
    }
  }

  invoc_entries <- parse_scheduler_tokens(
    invoc_tokens, scheduler = family,
    source = "child invocation options",
    allow_job_controls = TRUE
  )

  override_raw <- validate_char(overrides)
  override_entries <- if (all(is.na(override_raw))) list() else {
    parse_scheduler_tokens(
      tokenize_scheduler_args(override_raw, scheduler = family),
      scheduler = family,
      source = "child invocation overrides",
      allow_job_controls = TRUE
    )
  }

  merged <- merge_scheduler_entries(list(
    env_info$entries, parent_entries, invoc_entries, override_entries
  ))
  rendered <- render_scheduler_entries(merged)
  surviving_env <- unique(unlist(lapply(merged, function(e) {
    if (!is.null(e$env_var)) e$env_var else character()
  })))

  list(
    scheduler = family,
    entries = merged,
    args = rendered$args,
    command_string = rendered$command_string,
    env_defaults = env_info$raw,
    env_overridden = setdiff(names(env_info$raw), surviving_env)
  )
}

#' Normalize and validate scheduler arguments passed directly to cluster_job_submit()
#'
#' Rejects controller-owned options (`--dependency`/`-d`, `--export`,
#' `--export-file`, `--wrap`, PBS `-v`, PBS `-W depend=...`), merges environment
#' defaults for omitted fields, and identifies any `SBATCH_*` environment
#' variables that conflict with explicit CLI options so submission can unset
#' them cleanly.
#'
#' @param sched_args Character vector or scalar string of scheduler arguments.
#' @param scheduler Canonical scheduler family (`"slurm"` or `"torque"`).
#' @param export_all Logical; if `TRUE` on Torque, includes `-V`.
#' @param env Optional named environment vector (defaults to `Sys.getenv()`).
#' @return A list with `entries`, `args` (argv vector), `command_string`,
#'   and `conflicting_env_vars` (character vector of env var names to unset
#'   around the scheduler child process).
#' @noRd
normalize_submission_sched_args <- function(sched_args, scheduler,
                                            export_all = FALSE, env = NULL) {
  family <- normalize_scheduler_family(scheduler)
  if (family == "sh") {
    return(list(
      entries = list(), args = character(), command_string = "",
      conflicting_env_vars = character()
    ))
  }

  env_info <- read_scheduler_env_defaults(scheduler = family, env = env)
  raw <- validate_char(sched_args)
  user_entries <- if (all(is.na(raw))) list() else {
    parse_scheduler_tokens(
      tokenize_scheduler_args(raw, scheduler = family),
      scheduler = family,
      source = "sched_args",
      allow_job_controls = TRUE
    )
  }
  export_all_entries <- if (family == "torque" && isTRUE(export_all)) {
    parse_scheduler_tokens("-V", scheduler = "torque", source = "export_all", allow_job_controls = TRUE)
  } else {
    list()
  }

  merged <- merge_scheduler_entries(list(env_info$entries, export_all_entries, user_entries))
  rendered <- render_scheduler_entries(merged)

  # Identify any process environment defaults that conflict with resolved CLI
  # options or controller-owned options (such as SBATCH_EXPORT, SBATCH_MEM_PER_CPU
  # when --mem is passed, or SBATCH_PARTITION when --partition is passed).
  conflicting_env <- character()
  if (family == "slurm" && length(env_info$raw) > 0L) {
    env_map <- slurm_env_option_map()
    resolved_keys <- vapply(merged, `[[`, character(1), "key")
    resolved_groups <- unique(unlist(lapply(merged, `[[`, "conflict_group")))
    for (var_name in names(env_info$raw)) {
      info <- env_map[[var_name]]
      if (is.null(info)) next
      is_conflict <- isTRUE(info$controller_only) ||
        info$key %in% resolved_keys ||
        (!is.null(info$conflict_group) && info$conflict_group %in% resolved_groups)
      if (is_conflict) conflicting_env <- c(conflicting_env, var_name)
    }
  } else if (family == "torque" && "PBS_ACCOUNT" %in% names(env_info$raw)) {
    resolved_keys <- vapply(merged, `[[`, character(1), "key")
    if ("account" %in% resolved_keys) conflicting_env <- "PBS_ACCOUNT"
  }

  list(
    entries = merged,
    args = rendered$args,
    command_string = rendered$command_string,
    conflicting_env_vars = unique(conflicting_env)
  )
}

#' Redact sensitive values in a scheduler argument vector or string
#'
#' Protects both known sensitive environment variable values and inline
#' `KEY=VALUE` assignments whose key matches `is_sensitive_environment_name()`.
#'
#' @param values Character vector of scheduler arguments or command strings.
#' @param env_variables Optional named character vector of environment variables.
#' @return Character vector of the same length with sensitive values replaced
#'   by `"<redacted>"`.
#' @noRd
redact_scheduler_values <- function(values, env_variables = NULL) {
  if (is.null(values) || length(values) == 0L) return(values)
  out <- as.character(values)

  # Redact explicit sensitive environment variable values (raw and shell-quoted)
  if (!is.null(env_variables) && length(env_variables) > 0L && !is.null(names(env_variables))) {
    nms <- names(env_variables)
    sensitive <- vapply(nms, is_sensitive_environment_name, logical(1))
    raw_vals <- as.character(env_variables[sensitive])
    # Include forwarded env values from Sys.getenv() when env_variables entry is NA
    na_idx <- is.na(raw_vals)
    if (any(na_idx)) {
      raw_vals[na_idx] <- Sys.getenv(nms[sensitive][na_idx], unset = NA_character_)
    }
    raw_vals <- unique(raw_vals[!is.na(raw_vals) & nzchar(raw_vals)])
    # Redact longest values first to avoid partial substring collisions
    if (length(raw_vals) > 0L) {
      raw_vals <- raw_vals[order(nchar(raw_vals), decreasing = TRUE)]
      for (val in raw_vals) {
        quoted <- shQuote(val, type = "sh")
        out <- gsub(quoted, "'<redacted>'", out, fixed = TRUE)
        out <- gsub(val, "<redacted>", out, fixed = TRUE)
      }
    }
  }

  # An argv value may contain unquoted spaces or commas. Once a sensitive
  # assignment is found its boundary in a rendered string is ambiguous, so
  # omit the remainder of that field. Explicit values masked above are safe.
  pattern <- paste0(
    "(?<![A-Za-z0-9_])",
    "((?:[A-Za-z0-9_]*_)?(?:TOKEN|SECRET|PASSWORD|PASSWD|CREDENTIAL|AUTH|KEY)(?:_[A-Za-z0-9_]*)?)",
    "=(?!['\"]?<redacted>['\"]?(?:[,[:space:]]|$))(?s:.*)"
  )
  sub(pattern, "\\1=<redacted>", out, perl = TRUE, ignore.case = TRUE)
}
