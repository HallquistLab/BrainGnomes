#!/bin/bash
# Default SLURM requests if not overridden on command line
# These values are typically overridden by get_job_sched_args in R.
#SBATCH -N 1
#SBATCH -n 1
#SBATCH --time=1:00:00
#SBATCH --mem=8g

set -eE  # 'E' ensures ERR trap inherits in functions/subshells

# source bash functions used in pipeline shell scripts (logging, traps)
[ -z "$pkg_dir" ] && echo "pkg_dir not set. Cannot locate required helper scripts" && exit 1
source "${pkg_dir}/shell_functions"

# Set traps for robust error handling
trap 'trap_job_failure submit_subjects SIGTERM' SIGTERM
trap 'trap_job_failure submit_subjects SIGINT' SIGINT
trap 'trap_job_failure submit_subjects SIGHUP' SIGHUP
trap 'trap_job_failure submit_subjects SIGQUIT' SIGQUIT
trap 'traperror submit_subjects $? $LINENO ${BASH_LINENO[0]} "$BASH_COMMAND" $(printf "::%s" ${FUNCNAME[@]:-})' ERR

[ -z "$snapshot_rds" ] && echo "snapshot_rds not set. Exiting." && exit 1
[ ! -f "$snapshot_rds" ] && echo "snapshot_rds $snapshot_rds not found. Exiting." && exit 1
[ ! -r "$snapshot_rds" ] && echo "snapshot_rds $snapshot_rds not readable. Exiting." && exit 1

log_message INFO "Starting submit_subjects controller using snapshot $snapshot_rds"

# Prefer the invoking R's R_HOME if provided
RSCRIPT_BIN="Rscript"
if [ -n "$R_HOME" ] && [ -x "$R_HOME/bin/Rscript" ]; then
  RSCRIPT_BIN="$R_HOME/bin/Rscript"
fi

bg_report_status --job_id "$SLURM_JOB_ID" --sqlite_db "$sqlite_db" --status "STARTED"

"$RSCRIPT_BIN" --vanilla -e '
  if (nzchar(Sys.getenv("BG_RUNTIME_LOADER"))) source(Sys.getenv("BG_RUNTIME_LOADER"));
  snap <- readRDS(Sys.getenv("snapshot_rds"));
  if (!requireNamespace("BrainGnomes", quietly = TRUE)) stop("BrainGnomes package is required.");
  snap$resolved_subjects <- BrainGnomes:::realize_deferred_subjects(snap);
  resolved_subjects <- do.call(BrainGnomes:::submit_subjects, snap);
  BrainGnomes:::update_run_provenance_submission(
    snap$scfg, snap$sequence_id, deferred = TRUE,
    resolved_subjects = resolved_subjects
  )
'

bg_report_status --job_id "$SLURM_JOB_ID" --sqlite_db "$sqlite_db" --status "COMPLETED"

log_message INFO "Finished submit_subjects controller"
exit 0
