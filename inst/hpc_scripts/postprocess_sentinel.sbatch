#!/bin/bash
# Lightweight sentinel job that runs after all postprocess array tasks complete.
# It checks per-task exit codes and writes .complete or marks failure in the tracking DB.
#
# This sentinel is submitted from R-side with an initial dependency of afterany:parent_jid.
# The parent shell script updates the dependency to afterany:array_jid at runtime via scontrol.
# If the parent crashes before updating the dependency, the sentinel still starts (afterany
# includes failure), discovers no array metadata, and marks the subject as FAILED.
#SBATCH -N 1
#SBATCH -n 1
#SBATCH --time=0:15:00
#SBATCH --mem=2g

set -eE

# source bash functions used in pipeline shell scripts
[ -z "$pkg_dir" ] && echo "pkg_dir not set. Cannot locate required helper scripts" && exit 1
source "${pkg_dir}/shell_functions"

trap 'trap_job_failure postprocess_sentinel SIGTERM' SIGTERM
trap 'trap_job_failure postprocess_sentinel SIGINT' SIGINT
trap 'trap_job_failure postprocess_sentinel SIGHUP' SIGHUP
trap 'trap_job_failure postprocess_sentinel SIGQUIT' SIGQUIT
trap 'traperror postprocess_sentinel $? $LINENO ${BASH_LINENO[0]} "$BASH_COMMAND" $(printf "::%s" ${FUNCNAME[@]:-})' ERR

# add the job id to the log file variables in case of crash
[ -z "$stdout_log" ] && echo "stdout_log not set. Exiting." && exit 1
[ -z "$stderr_log" ] && echo "stderr_log not set. Exiting." && exit 1
stdout_log="${stdout_log//%j/$SLURM_JOB_ID}"
stderr_log="${stderr_log//%j/$SLURM_JOB_ID}"

# Verify required arguments
[ -z "$complete_file" ] && echo "complete_file not set. Exiting." && exit 1
[ -z "$parent_job_id" ] && echo "parent_job_id not set. Exiting." && exit 1
[ -z "$out_dir" ] && echo "out_dir not set. Exiting." && exit 1
[ -z "$stream_name" ] && echo "stream_name not set. Exiting." && exit 1

ses_str=""
ses_suffix=""
if [ -n "$ses_id" ]; then
  ses_str="session $ses_id"
  ses_suffix="_ses-${ses_id}"
fi

sentinel_jid_file="$(dirname "$stdout_log")/.postprocess_${stream_name}${ses_suffix}_sentinel_jid"
filelist_path_default="${out_dir}/.postprocess_${stream_name}_filelist.txt"
task_status_dir_default="${out_dir}/.postprocess_${stream_name}_task_status"
summary_json_default="${out_dir}/.postprocess_${stream_name}_array_summary.json"
summary_tsv_default="${summary_json_default%.json}.tsv"

cleanup_postprocess_sidecars() {
  local cleanup_filelist_path="${filelist_path:-$filelist_path_default}"
  local cleanup_task_status_dir="${task_status_dir:-$task_status_dir_default}"
  local cleanup_summary_tsv="${summary_tsv:-$summary_tsv_default}"

  rm -f "$cleanup_filelist_path" "$sentinel_meta_file" "$sentinel_jid_file" "$cleanup_summary_tsv"
  if [[ -d "$cleanup_task_status_dir" ]]; then
    rm -f "$cleanup_task_status_dir"/*.env
    rmdir "$cleanup_task_status_dir" 2>/dev/null || true
  fi
  log_message DEBUG "Cleaned up postprocess array handoff artifacts for stream $stream_name"
}

bg_report_status --job_id "$SLURM_JOB_ID" --sqlite_db "$sqlite_db" --status "STARTED"

# Read array metadata written by the parent shell script
sentinel_meta_file="${out_dir}/.postprocess_${stream_name}_sentinel_meta.env"

if [[ ! -f "$sentinel_meta_file" ]]; then
  # Parent crashed before writing metadata — no array was submitted
  log_message ERROR "No sentinel metadata found at $sentinel_meta_file. Parent job $parent_job_id likely failed before submitting the array."
  bg_report_status --job_id "$parent_job_id" --sqlite_db "$sqlite_db" --status "FAILED" --cascade
  bg_report_status --job_id "$SLURM_JOB_ID" --sqlite_db "$sqlite_db" --status "FAILED"
  cleanup_postprocess_sidecars
  exit 1
fi

# Source the metadata (sets array_job_id and n_tasks)
source "$sentinel_meta_file"

[ -z "$array_job_id" ] && echo "array_job_id not set in metadata. Exiting." && exit 1
[ -z "$n_tasks" ] && echo "n_tasks not set in metadata. Exiting." && exit 1

log_message INFO "Sentinel checking results for array job $array_job_id ($n_tasks tasks)"

task_status_dir="${task_status_dir:-${out_dir}/.postprocess_${stream_name}_task_status}"
summary_json="${summary_json:-${out_dir}/.postprocess_${stream_name}_array_summary.json}"
summary_tsv="${summary_json%.json}.tsv"

tsv_escape() {
  local value="$1"
  value="${value//$'\t'/ }"
  value="${value//$'\n'/ }"
  printf '%s' "$value"
}

printf 'task_index\ttask_job_id\tinput_file\tstatus\texit_code\tstdout_log\tstderr_log\tstatus_source\n' > "$summary_tsv"

# Query sacct for per-task results
failed=0
failed_count=0
failed_ids=()
failed_inputs=()

# sacct may take a moment to register all tasks; wait briefly
sleep 10

for task_idx in $(seq 0 $((n_tasks - 1))); do
  task_jid="${array_job_id}_${task_idx}"
  task_status_file="${task_status_dir}/task_${task_idx}.env"
  resolved_task_job_id="$task_jid"
  resolved_input_file=""
  resolved_status="UNKNOWN"
  resolved_exit_code=""
  resolved_stdout_log=""
  resolved_stderr_log=""
  status_source="scheduler"

  if [[ -f "$task_status_file" ]]; then
    unset task_index task_job_id task_array_job_id task_input_file task_status task_exit_code task_stdout_log task_stderr_log
    source "$task_status_file"
    resolved_task_job_id="${task_job_id:-$task_jid}"
    resolved_input_file="${task_input_file:-}"
    resolved_status="${task_status:-UNKNOWN}"
    resolved_exit_code="${task_exit_code:-}"
    resolved_stdout_log="${task_stdout_log:-}"
    resolved_stderr_log="${task_stderr_log:-}"
    status_source="sidecar"
  else
    state=$(sacct -n -j "$task_jid" -o State | head -n 1 | awk '{print $1}')
    exit_code=$(sacct -n -j "$task_jid" -o ExitCode | head -n 1 | awk '{print $1}')
    exit_main=${exit_code%%:*}
    if [[ "$state" == "COMPLETED" && "$exit_main" == "0" ]]; then
      resolved_status="COMPLETED"
      resolved_exit_code="0"
    else
      resolved_status="FAILED"
      resolved_exit_code="${exit_main:-1}"
    fi
  fi

  printf '%s\t%s\t%s\t%s\t%s\t%s\t%s\t%s\n' \
    "$(tsv_escape "$task_idx")" \
    "$(tsv_escape "$resolved_task_job_id")" \
    "$(tsv_escape "$resolved_input_file")" \
    "$(tsv_escape "$resolved_status")" \
    "$(tsv_escape "$resolved_exit_code")" \
    "$(tsv_escape "$resolved_stdout_log")" \
    "$(tsv_escape "$resolved_stderr_log")" \
    "$(tsv_escape "$status_source")" >> "$summary_tsv"

  if [[ "$resolved_status" != "COMPLETED" ]]; then
    log_message ERROR "Array task $resolved_task_job_id failed with status $resolved_status exit code ${resolved_exit_code:-unknown}"
    failed=1
    failed_count=$((failed_count + 1))
    failed_ids+=("$resolved_task_job_id")
    if [[ -n "$resolved_input_file" ]]; then
      failed_inputs+=("$resolved_input_file")
    fi
  else
    log_message DEBUG "Array task $resolved_task_job_id completed successfully"
  fi
done

"${R_HOME}/bin/Rscript" --vanilla - "$summary_tsv" "$summary_json" "$array_job_id" "$stream_name" "$sub_id" "${ses_id:-}" "$failed_count" "$n_tasks" <<'RS'
args <- commandArgs(trailingOnly = TRUE)
summary_tsv <- args[[1]]
summary_json <- args[[2]]
array_job_id <- args[[3]]
stream_name <- args[[4]]
sub_id <- args[[5]]
ses_id <- args[[6]]
failed_count <- as.integer(args[[7]])
n_tasks <- as.integer(args[[8]])
pkg_dir <- Sys.getenv("pkg_dir", unset = "")
if (nzchar(pkg_dir)) {
  lib_dir <- dirname(pkg_dir)
  if (!(lib_dir %in% .libPaths())) {
    .libPaths(c(lib_dir, .libPaths()))
  }
}
if (!requireNamespace("jsonlite", quietly = TRUE)) {
  stop("jsonlite is required to write the postprocess array summary.")
}
summary_df <- utils::read.delim(summary_tsv, sep = "\t", header = TRUE, stringsAsFactors = FALSE, quote = "", comment.char = "")
summary_df[summary_df == ""] <- NA_character_
task_records <- lapply(seq_len(nrow(summary_df)), function(i) {
  rec <- as.list(summary_df[i, , drop = FALSE])
  for (nm in names(rec)) {
    if (length(rec[[nm]]) == 1L && is.na(rec[[nm]])) rec[[nm]] <- NULL
  }
  rec
})
payload <- list(
  array_job_id = array_job_id,
  stream_name = stream_name,
  sub_id = sub_id,
  ses_id = if (nzchar(ses_id)) ses_id else NULL,
  n_tasks = n_tasks,
  failed_count = failed_count,
  succeeded_count = n_tasks - failed_count,
  tasks = task_records
)
writeLines(jsonlite::toJSON(payload, auto_unbox = TRUE, pretty = TRUE, null = "null"), summary_json)
RS
log_message INFO "Wrote postprocess array summary to $summary_json"

succeeded=$((n_tasks - failed_count))

if [[ $failed -eq 0 ]]; then
  cleanup_fail_marker "$complete_file"
  bg_complete_marker "$complete_file" "$out_dir"
  bg_report_status --job_id "$parent_job_id" --sqlite_db "$sqlite_db" --status "COMPLETED" --output_dir "$out_dir"
  bg_report_status --job_id "$array_job_id" --sqlite_db "$sqlite_db" --status "COMPLETED" --output_dir "$out_dir"
  bg_report_status --job_id "$SLURM_JOB_ID" --sqlite_db "$sqlite_db" --status "COMPLETED"
  cleanup_postprocess_sidecars
  log_message INFO "Postprocessing completed for subject $sub_id $ses_str ($succeeded/$n_tasks tasks succeeded)."
else
  bg_report_status --job_id "$parent_job_id" --sqlite_db "$sqlite_db" --status "FAILED" --cascade
  bg_report_status --job_id "$array_job_id" --sqlite_db "$sqlite_db" --status "FAILED"
  bg_report_status --job_id "$SLURM_JOB_ID" --sqlite_db "$sqlite_db" --status "FAILED"
  log_message ERROR "Postprocessing failed for subject $sub_id $ses_str ($failed_count/$n_tasks tasks failed)."
  if [[ $failed_count -gt 0 ]]; then
    log_message ERROR "Failed array task IDs: ${failed_ids[*]}"
  fi
  if [[ ${#failed_inputs[@]} -gt 0 ]]; then
    log_message ERROR "Failed input files: ${failed_inputs[*]}"
  fi
  cleanup_postprocess_sidecars
fi
exit $failed
