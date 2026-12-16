#!/bin/bash
# Default SLURM requests if not overridden on command line
#SBATCH -N 1
#SBATCH -n 4
#SBATCH --time=24:00:00
#SBATCH --mem=48g

set -eE  # 'E' ensures ERR trap inherits in functions/subshells

# source bash functions used in pipeline shell scripts
[ -z "$pkg_dir" ] && echo "pkg_dir not set. Cannot locate required helper scripts" && exit 1
source "${pkg_dir}/shell_functions"

# Set trap for common termination signals
trap 'trap_job_failure fmriprep SIGTERM' SIGTERM
trap 'trap_job_failure fmriprep SIGINT' SIGINT
trap 'trap_job_failure fmriprep SIGHUP' SIGHUP
trap 'trap_job_failure fmriprep SIGQUIT' SIGQUIT
trap 'traperror fmriprep $? $LINENO ${BASH_LINENO[0]} "$BASH_COMMAND" $(printf "::%s" ${FUNCNAME[@]:-})' ERR

ncores=$SLURM_NTASKS

####
#verify required arguments
[ -z "$fmriprep_container" ] && echo "fmriprep_container not set. Exiting" && exit 1
[ ! -f "$fmriprep_container" ] && echo "fmriprep_container $fmriprep_container not found. Exiting" && exit 1
[ ! -r "$fmriprep_container" ] && echo "fmriprep_container $fmriprep_container not readable. Exiting" && exit 1
[ -z "$loc_mrproc_root" ] && echo "loc_mrproc_root not set. Exiting." && exit 1
[ -z "$loc_scratch" ] && echo "loc_scratch not set. Exiting." && exit 1
[ -z "$loc_bids_root" ] && echo "loc_bids_root not set. Exiting." && exit 1
[ ! -d "$loc_bids_root" ] && echo "loc_bids_root $loc_bids_root not found. Exiting" && exit 1
[ ! -r "$loc_bids_root" ] && echo "loc_bids_root $loc_bids_root not readable. Exiting" && exit 1
loc_bids_root=$(CDPATH= cd -P -- "$loc_bids_root" && pwd -P)
[ -z "$templateflow_home" ] && echo "templateflow_home not set. Exiting." && exit 1
if [ ! -d "$templateflow_home" ]; then
  log_message WARN templateflow_home directory $templateflow_home does not exist. Creating it inside fmriprep_subject.sbatch script.
  mkdir -p "$templateflow_home"
fi

[ -z "$sub_id" ] && echo "sub_id not set. Exiting." && exit 1
[ -z "$complete_file" ] && echo "complete_file not set. Exiting." && exit 1
if [[ "$debug_pipeline" == "TRUE" || "$debug_pipeline" -eq 1 ]]; then
  debug_pipeline=1
  log_message INFO "Running in debug mode; commands will not be executed"
  rel_flag=c
else
  debug_pipeline=0
fi

[ -z "$fs_license_file" ] && fs_license_file="$FS_LICENSE" # fall back to global freesurfer license file if not set
[ -z "$fs_license_file" ] && fs_license_file="$FREESURFER_HOME/license.txt" # fall back to freesurfer license file in $FREESURFER_HOME if not set
[ -z "$fs_license_file" ] && echo "fs_license_file not set and cannot find a fallback. Exiting." && exit 1
[ ! -f "$fs_license_file" ] && echo "FreeSurfer license file $fs_license_file not found. Exiting" && exit 1
[ ! -r "$fs_license_file" ] && echo "FreeSurfer license file $fs_license_file not readable. Exiting" && exit 1

fs_dir=$(dirname "$fs_license_file")

# add the job id to the log file variables in case of crash
[ -z "$stdout_log" ] && echo "stdout_log not set. Exiting." && exit 1
[ -z "$stderr_log" ] && echo "stderr_log not set. Exiting." && exit 1
stdout_log="${stdout_log//%j/$SLURM_JOB_ID}"
stderr_log="${stderr_log//%j/$SLURM_JOB_ID}"

###
# handle multi-session setup
if [ -n "$ses_id" ]; then
  out_dir="${loc_mrproc_root}/sub-${sub_id}/ses-${ses_id}"
  ses_str="session $ses_id"
else
  out_dir="${loc_mrproc_root}/sub-${sub_id}"
  ses_str=""
fi
mkdir -p "$out_dir"
cd "$out_dir" || { echo "Failed to change directory to $out_dir"; exit 1; }

####
log_flag=""
[[ -n "$log_file" ]] && log_flag="-l $log_file" # if log_file is set, pass it to rel

# ensure that all paths to singularity are absolute paths
vars=(loc_scratch loc_mrproc_root templateflow_home fs_dir)

# Convert each to absolute path using abspath
for var in "${vars[@]}"; do
  abs=$(abspath "${!var}")
  eval "$var=\"\$abs\""
done

bg_bids_reader "$loc_bids_root"

mem=$((SLURM_MEM_PER_NODE / 1024))GB
start_time=$(date +%s)

log_message INFO Starting fmriprep for subject $sub_id $ses_str in $out_dir with mem: $mem and cpus: $SLURM_JOB_CPUS_PER_NODE

# export necessary environment variables for fmriprep in singularity
rel $rel_flag $log_flag export APPTAINERENV_TEMPLATEFLOW_HOME="$templateflow_home" # set the environment variable for templateflow in the singularity container
rel $rel_flag $log_flag export SINGULARITYENV_TEMPLATEFLOW_HOME="$templateflow_home"
rel $rel_flag $log_flag export APPTAINERENV_FS_LICENSE="$fs_license_file" # set the environment variable for freesurfer license in the singularity container
rel $rel_flag $log_flag export SINGULARITYENV_FS_LICENSE="$fs_license_file"

bg_report_status --job_id "$SLURM_JOB_ID" --sqlite_db "$sqlite_db" --status "STARTED"

bg_container_tmp_prepare "$bg_bids_bind" "$loc_scratch" "$loc_mrproc_root" "$templateflow_home" "$fs_dir"

# to trap sigterm, we need to background the main compute and then wait (during which time signals are received)
# disable ERR trap in the subshell so fmriprep's non-zero exit (even on success) does not write a fail file
(
  set +eE
  trap - ERR
  bg_log_application $rel_flag $log_flag singularity run --cleanenv --containall --net --network none -B "$bg_ctmp_bind" -B "$bg_bids_bind" -B "$loc_scratch" \
    -B "$loc_mrproc_root" -B "$templateflow_home" -B "$fs_dir" "$fmriprep_container" \
    "$loc_bids_root" "$loc_mrproc_root/" participant \
    $cli_options # all options setup by submit_fmriprep()
) &
cmd_pid=$!
# run_bg_and_wait suppresses/restores ERR handling around wait so caller can reconcile
# non-zero exits against success tokens below.
run_bg_and_wait "$cmd_pid" cmd_status

# fmriprep somehow decides to throw a non-zero exit status even when it completes successfully.
# fall back to looking for success string in fmriprep log file
success=1
if [[ $debug_pipeline -eq 1 ]] || grep -Fq "fMRIPrep finished successfully!" "$bg_ctmp_host_dir/application.stdout"; then
  success=0
fi
bg_container_tmp_finish "$cmd_status" "" "$success"

log_message DEBUG "Exit status of fmriprep is $cmd_status, success is $success"

if [[ $success -eq 0 ]]; then
  [[ $debug_pipeline -eq 0 ]] && cleanup_fail_marker "$complete_file"
  [[ $debug_pipeline -eq 0 ]] && bg_complete_marker "$complete_file" "$out_dir"
  bg_report_status --job_id "$SLURM_JOB_ID" --sqlite_db "$sqlite_db" --status "COMPLETED" --output_dir "$out_dir"
  log_message INFO "Finished fmriprep for subject $sub_id $ses_str (time elapsed: $(time_elapsed))"
else
  fail_file="${complete_file%_complete}_fail"
  archive_file "$fail_file"
  [[ $debug_pipeline -eq 0 ]] && date +"%Y-%m-%d %H:%M:%S" > "$fail_file"
  bg_report_status --job_id "$SLURM_JOB_ID" --sqlite_db "$sqlite_db" --status "FAILED" --cascade
  log_message ERROR "fmriprep failed for subject $sub_id $ses_str (exit status $cmd_status; success flag $success)"
fi
exit $success
