#!/bin/bash
#Default SLURM requests if not overridden on command line
#SBATCH -N 1
#SBATCH -n 1
#SBATCH --time=2:00:00
#SBATCH --mem=16g

set -eE  # 'E' ensures ERR trap inherits in functions/subshells

# source bash functions used in pipeline shell scripts
[ -z "$pkg_dir" ] && echo "pkg_dir not set. Cannot locate required helper scripts" && exit 1
source "${pkg_dir}/shell_functions"

# Set trap for common termination signals
trap 'trap_job_failure bids_validation SIGTERM' SIGTERM
trap 'trap_job_failure bids_validation SIGINT' SIGINT
trap 'trap_job_failure bids_validation SIGHUP' SIGHUP
trap 'trap_job_failure bids_validation SIGQUIT' SIGQUIT
trap 'traperror bids_validation $? $LINENO ${BASH_LINENO[0]} "$BASH_COMMAND" $(printf "::%s" ${FUNCNAME[@]:-})' ERR

####
#verify necessary arguments
[ -z "$bids_validator" ] && echo "bids_validator not set. Exiting" && exit 1
[ ! -f "$bids_validator" ] && echo "bids_validator $bids_validator not found. Exiting" && exit 1
[ ! -r "$bids_validator" ] && echo "bids_validator $bids_validator not readable. Exiting" && exit 1
[ -z "$bids_dir" ] && echo "bids_dir not set. Exiting." && exit 1
[ ! -d "$bids_dir" ] && echo "bids_dir $bids_dir not found. Exiting" && exit 1
[ ! -r "$bids_dir" ] && echo "bids_dir $bids_dir not readable. Exiting" && exit 1
if [[ "$debug_pipeline" == "TRUE" || "$debug_pipeline" -eq 1 ]]; then
  debug_pipeline=1
  log_message INFO "Running in debug mode; commands will not be executed"
  rel_flag=c
else
  debug_pipeline=0
fi

# add the job id to the log file variables in case of crash
[ -z "$stdout_log" ] && echo "stdout_log not set. Exiting." && exit 1
[ -z "$stderr_log" ] && echo "stderr_log not set. Exiting." && exit 1
stdout_log="${stdout_log//%j/$SLURM_JOB_ID}"
stderr_log="${stderr_log//%j/$SLURM_JOB_ID}"
report_dir="$(dirname "$stdout_log")"
[ -z "$outfile" ] && outfile="${report_dir}/bids_validator_output.html" # default output file path
if [[ "$outfile" != /* ]]; then
  outfile="${report_dir}/${outfile}"
fi
mkdir -p "$(dirname "$outfile")"

# Generation validation reads a sealed view and creates the evidence itself.
if [[ $debug_pipeline -eq 0 && ( -z "${generation_id:-}" || -z "${generation_evidence:-}" ) ]]; then
  bg_bids_lock "$bids_dir" shared
fi
cd "$bids_dir" || { echo "Failed to change directory to $bids_dir"; exit 1; }

####
#run bids-validator

log_flag=""
[[ -n "$log_file" ]] && log_flag="-l $log_file" # if log_file is set, pass it to rel

log_message INFO Starting bids validation for dataset in $bids_dir

bg_report_status --job_id "$SLURM_JOB_ID" --sqlite_db "$sqlite_db" --status "STARTED"

rel $rel_flag $log_flag "$bids_validator" "$bids_dir" --outfile "$outfile" &
cmd_pid=$!
run_bg_and_wait "$cmd_pid" success

if [[ $success -eq 0 ]]; then
  if [[ $debug_pipeline -eq 1 ]]; then
    log_message INFO "Debug mode: skipping validation evidence"
  elif [[ "${BG_VALIDATION_REPORT_ONLY:-0}" == 1 ]]; then
    log_message INFO "Saved validation report at $outfile"
  elif [[ -n "${generation_evidence:-}" ]]; then
    temp=$(mktemp "${generation_evidence}.XXXXXXXX")
    printf '%s\n' "$generation_id" > "$temp"
    mv -- "$temp" "$generation_evidence"
  else
    cleanup_fail_marker "${bids_dir}/.bids_validation_complete"
    date +"%Y-%m-%d %H:%M:%S" > "${bids_dir}/.bids_validation_complete"
  fi
  bg_report_status --job_id "$SLURM_JOB_ID" --sqlite_db "$sqlite_db" --status "COMPLETED"
  log_message INFO Finished bids validation for dataset
else
  bg_report_status --job_id "$SLURM_JOB_ID" --sqlite_db "$sqlite_db" --status "FAILED" --cascade
  log_message ERROR "Bids validation failed for dataset"
fi
exit $success
