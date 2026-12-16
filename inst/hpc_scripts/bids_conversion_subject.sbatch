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
trap 'trap_job_failure bids_conversion SIGTERM' SIGTERM
trap 'trap_job_failure bids_conversion SIGINT' SIGINT
trap 'trap_job_failure bids_conversion SIGHUP' SIGHUP
trap 'trap_job_failure bids_conversion SIGQUIT' SIGQUIT
trap 'traperror bids_conversion $? $LINENO ${BASH_LINENO[0]} "$BASH_COMMAND" $(printf "::%s" ${FUNCNAME[@]:-})' ERR

####
#verify necessary arguments
[ -z "$heudiconv_container" ] && echo "heudiconv_container not set. Exiting" && exit 1
[ ! -f "$heudiconv_container" ] && echo "heudiconv_container $heudiconv_container not found. Exiting" && exit 1
[ ! -r "$heudiconv_container" ] && echo "heudiconv_container $heudiconv_container not readable. Exiting" && exit 1
[ -z "$loc_sub_dicoms" ] && echo "loc_sub_dicoms not set. Exiting." && exit 1
[ -z "$loc_bids_root" ] && echo "loc_bids_root not set. Exiting." && exit 1
[ -z "$heudiconv_heuristic" ] && echo "No heudiconv_heuristic variable set." && exit 1
[ ! -f "$heudiconv_heuristic" ] && echo "Heuristic file $heudiconv_heuristic not found." && exit 1
[ ! -r "$heudiconv_heuristic" ] && echo "Heuristic file $heudiconv_heuristic not readable." && exit 1
[ -z "$sub_id" ] && echo "sub_id not set. Exiting." && exit 1
[ -z "$complete_file" ] && echo "complete_file not set. Exiting." && exit 1

# These labels become directory names, including cache deletion targets.
[[ "$sub_id" =~ ^[a-zA-Z0-9]+$ && ( -z "${ses_id:-}" || "$ses_id" =~ ^[a-zA-Z0-9]+$ ) ]] ||
  { echo "Invalid BIDS participant or session label" >&2; exit 1; }

cli_options=${cli_options:-}
heudiconv_clear_cache=${heudiconv_clear_cache:-0}

if [[ "$debug_pipeline" == "TRUE" || "$debug_pipeline" -eq 1 ]]; then
  debug_pipeline=1
  log_message INFO "Running in debug mode; commands will not be executed"
  rel_flag=c
else
  debug_pipeline=0
fi

heuristic_dir=$(dirname "$heudiconv_heuristic")

# add the job id to the log file variables in case of crash
[ -z "$stdout_log" ] && echo "stdout_log not set. Exiting." && exit 1
[ -z "$stderr_log" ] && echo "stderr_log not set. Exiting." && exit 1
stdout_log="${stdout_log//%j/$SLURM_JOB_ID}"
stderr_log="${stderr_log//%j/$SLURM_JOB_ID}"

# Cohort workers never open the shared BIDS root for output.
if [[ -n "${conversion_stage:-}" ]]; then
  stage="$conversion_stage/${BG_ATTEMPT_ID:?}/${BG_EXECUTION:?}"
  complete_file="$stage/conversion_complete"
  if [[ $debug_pipeline -eq 0 ]]; then
    mkdir -p -m 700 "$stage"
    mkdir "$stage/dataset"
    python3 "$pkg_dir/bids_generation.py" prepare "$stage" "$loc_bids_root" "$sub_id" "${ses_id:-}"
  fi
  loc_bids_root="$stage/dataset"
elif [[ $debug_pipeline -eq 0 ]]; then
  if [[ "${BG_PER_PARTICIPANT:-0}" == 1 ]]; then
    bg_bids_lock "$loc_bids_root" participant_write
  else
    bg_bids_lock "$loc_bids_root" exclusive
  fi
fi

###
# handle multi-session setup
cache_dir="${loc_bids_root%/}/.heudiconv/${sub_id}"
if [ -n "$ses_id" ]; then
  out_dir=${loc_bids_root}/sub-${sub_id}/ses-${ses_id}
  ses_flag="--ses $ses_id"
  ses_str="session $ses_id"
  cache_dirs=("$cache_dir/ses-$ses_id" "$cache_dir/$ses_id")
else
  out_dir=${loc_bids_root}/sub-${sub_id}
  ses_flag=""
  ses_str=""
  cache_dirs=("$cache_dir")
fi
if [[ $debug_pipeline -eq 0 ]]; then
  mkdir -p "$out_dir"
  cd "$out_dir" || { echo "Failed to change directory to $out_dir"; exit 1; }
fi

# Staging handles cache seeding before any verified retry is restored.
if [[ $debug_pipeline -eq 0 && -z "${conversion_stage:-}" && "$heudiconv_clear_cache" =~ ^(1|TRUE|true|yes|YES)$ ]]; then
  for cache in "${cache_dirs[@]}"; do
    if [[ -d "$cache" ]]; then
      log_message INFO "Clearing heudiconv cache at $cache"
      rm -rf -- "$cache"
    fi
  done
fi

####
#run heudiconv
log_flag=""
[[ -n "$log_file" ]] && log_flag="-l $log_file" # if log_file is set, pass it to rel

mem=$((SLURM_MEM_PER_NODE / 1024))GB
start_time=$(date +%s)

log_message INFO Starting heudiconv for subject $sub_id $ses_str in $out_dir with mem: $mem and cpus: $SLURM_JOB_CPUS_PER_NODE

bg_report_status --job_id "$SLURM_JOB_ID" --sqlite_db "$sqlite_db" --status "STARTED"

# to trap sigterm, we need to background the main compute and then wait (during which time signals are received)
# we now use --files to specify the dicoms to convert rather than -d since we don't want to assume
# the dicoms are in a specific directory structure (esp. in terms of level of nesting).
if [[ -n "${conversion_stage:-}" && -f "$stage/reused.json" ]]; then
  log_message INFO "Reusing verified staged HeuDiConv output"
  cmd_status=0
else
  bg_container_tmp_prepare "$loc_bids_root" "$loc_sub_dicoms" "$heuristic_dir"
  rel $rel_flag $log_flag singularity run --cleanenv --containall -B "$bg_ctmp_bind" -B "$loc_bids_root" -B "$loc_sub_dicoms" -B "$heuristic_dir" \
   "$heudiconv_container" --files "$loc_sub_dicoms" -s "$sub_id" $ses_flag \
    -f "$heudiconv_heuristic" -c dcm2niix \
    -o "$loc_bids_root" $cli_options &
  cmd_pid=$!
  run_bg_and_wait "$cmd_pid" cmd_status
  conversion_status=$cmd_status
  if [[ $debug_pipeline -eq 0 && $cmd_status -eq 0 ]] && ! bg_conversion_has_image "$out_dir"; then
    log_message ERROR "HeuDiConv produced no nonempty NIfTI files in $out_dir. Check the conversion heuristic."
    conversion_status=1
  fi
  bg_container_tmp_finish "$cmd_status" "" "$conversion_status"
  cmd_status=$conversion_status
fi

if [[ $cmd_status -eq 0 ]]; then
  if [[ $debug_pipeline -eq 0 ]]; then
    if [[ -n "${conversion_stage:-}" ]]; then
      python3 "$pkg_dir/bids_generation.py" ready "$stage" "$sub_id" "${ses_id:-}" "$BG_ATTEMPT_ID"
    fi
    cleanup_fail_marker "$complete_file"
    bg_complete_marker "$complete_file" "$out_dir"
  fi
  bg_report_status --job_id "$SLURM_JOB_ID" --sqlite_db "$sqlite_db" --status "COMPLETED" --output_dir "$out_dir"
  log_message INFO Finished heudiconv for subject $sub_id $ses_str "(time elapsed: $(time_elapsed))"
else
  bg_report_status --job_id "$SLURM_JOB_ID" --sqlite_db "$sqlite_db" --status "FAILED" --cascade
  log_message ERROR "Heudiconv failed for subject $sub_id $ses_str (exit code $cmd_status)"
fi
exit $cmd_status

#######
# example call
# singularity run --cleanenv -B /proj/mnhallqlab/projects/preproc_pipeline_test_data/dicoms \
#   -B /proj/mnhallqlab/projects/preproc_pipeline_test_data/data_BIDS \
#   /proj/mnhallqlab/users/michael/fmriprep_pipeline_setup/heudiconv_latest.sif \
#   --files /proj/mnhallqlab/projects/preproc_pipeline_test_data/dicoms/540311 -f heuristic.py -s 540311 -c dcm2niix --bids \
#   -o /proj/mnhallqlab/projects/preproc_pipeline_test_data/data_BIDS
