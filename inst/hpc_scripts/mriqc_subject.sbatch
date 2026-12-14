#!/bin/bash
# Default SLURM requests if not overridden on command line
#SBATCH -N 1
#SBATCH -n 4
#SBATCH --time=8:00:00
#SBATCH --mem=32g

set -eE  # 'E' ensures ERR trap inherits in functions/subshells

# source bash functions used in pipeline shell scripts
[ -z "$pkg_dir" ] && echo "pkg_dir not set. Cannot locate required helper scripts" && exit 1
source "${pkg_dir}/shell_functions"

# Set trap for common termination signals
trap 'trap_job_failure mriqc SIGTERM' SIGTERM
trap 'trap_job_failure mriqc SIGINT' SIGINT
trap 'trap_job_failure mriqc SIGHUP' SIGHUP
trap 'trap_job_failure mriqc SIGQUIT' SIGQUIT
trap 'traperror mriqc $? $LINENO ${BASH_LINENO[0]} "$BASH_COMMAND" $(printf "::%s" ${FUNCNAME[@]:-})' ERR

#https://stackoverflow.com/questions/51026315/how-to-solve-unicodedecodeerror-in-python-3-6/51027262#51027262
#LANG=en_US.UTF-8
#export LANG

####
#verify required arguments
[ -z "$mriqc_container" ] && echo "mriqc_container not set. Exiting" && exit 1
[ ! -f "$mriqc_container" ] && echo "mriqc_container $mriqc_container not found. Exiting" && exit 1
[ ! -r "$mriqc_container" ] && echo "mriqc_container $mriqc_container not readable. Exiting" && exit 1
[ -z "$loc_mriqc_root" ] && echo "loc_mriqc_root not set. Exiting." && exit 1
[ -z "$loc_scratch" ] && echo "loc_scratch not set. Exiting." && exit 1
[ -z "$loc_bids_root" ] && echo "loc_bids_root not set. Exiting." && exit 1
[ ! -d "$loc_bids_root" ] && echo "loc_bids_root $loc_bids_root not found. Exiting" && exit 1
[ ! -r "$loc_bids_root" ] && echo "loc_bids_root $loc_bids_root not readable. Exiting" && exit 1
loc_bids_root=$(CDPATH= cd -P -- "$loc_bids_root" && pwd -P)
[ -z "$templateflow_home" ] && echo "templateflow_home not set. Exiting." && exit 1
[ ! -d "$templateflow_home" ] && log_message INFO "Creating missing templateflow_home directory: $templateflow_home" && mkdir -p "$templateflow_home"
[ -z "$sub_id" ] && echo "sub_id not set. Exiting." && exit 1
[ -z "$complete_file" ] && echo "complete_file not set. Exiting." && exit 1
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

###
out_dir="${loc_mriqc_root}/sub-${sub_id}"
mkdir -p "$out_dir"
cd "$out_dir" || { echo "Failed to change directory to $out_dir"; exit 1; }

####
log_flag=""
[[ -n "$log_file" ]] && log_flag="-l $log_file" # if log_file is set, pass it to rel

# normalize important paths for binding
templateflow_home=$(abspath "$templateflow_home")
bg_bids_reader "$loc_bids_root"

log_message INFO Starting mriqc for subject $sub_id in $out_dir

bg_report_status --job_id "$SLURM_JOB_ID" --sqlite_db "$sqlite_db" --status "STARTED"
# expose TemplateFlow cache inside the container
rel $rel_flag $log_flag export TEMPLATEFLOW_HOME="$templateflow_home"
rel $rel_flag $log_flag export APPTAINERENV_TEMPLATEFLOW_HOME="$templateflow_home"
rel $rel_flag $log_flag export SINGULARITYENV_TEMPLATEFLOW_HOME="$templateflow_home"

bg_container_tmp_prepare "$bg_bids_bind" "$loc_scratch" "$loc_mriqc_root" "$templateflow_home"

# to trap sigterm, we need to background the main compute and then wait (during which time signals are received)
rel $rel_flag $log_flag singularity run --cleanenv --containall --net --network none -B "$bg_ctmp_bind" -B "$bg_bids_bind" -B "$loc_scratch" \
  -B "$loc_mriqc_root" -B "$templateflow_home" "$mriqc_container" \
  "$loc_bids_root" "$loc_mriqc_root/" participant \
  $cli_options & # all options setup by submit_mriqc()
cmd_pid=$!
run_bg_and_wait "$cmd_pid" cmd_status
bg_container_tmp_finish "$cmd_status"

if [[ $cmd_status -eq 0 ]]; then
  cleanup_fail_marker "$complete_file"
  [[ $debug_pipeline -eq 0 ]] && bg_complete_marker "$complete_file" "$out_dir"
  bg_report_status --job_id "$SLURM_JOB_ID" --sqlite_db "$sqlite_db" --status "COMPLETED" --output_dir "$out_dir"
  log_message INFO Finished mriqc for subject $sub_id
else
  bg_report_status --job_id "$SLURM_JOB_ID" --sqlite_db "$sqlite_db" --status "FAILED" --cascade
  log_message ERROR "mriqc failed for subject $sub_id (exit code $cmd_status)"
fi
exit $cmd_status
