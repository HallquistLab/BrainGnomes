# Publish an emergency update when the sealed R reporter cannot run.
# The header contains JSON-escaped contract metadata generated at submission.
bg_fallback_event() {
  local kind=$1 code=$2 tmp
  if [[ "$bg_job_id" =~ ^[0-9]+(\[[0-9]*\])?([.][a-zA-Z0-9_-]+)*$ && "$BG_RESTART" =~ ^[0-9]+$ ]] &&
     mkdir -p -m 700 "$BG_FALLBACK_DIR" && tmp=$(mktemp "$BG_FALLBACK_DIR/.fb.XXXXXXXXXXXX") &&
     printf '%s,"job_id":"%s","task_id":"%s","execution":"%s","restart":"%s","kind":"%s","exit_code":%s,"timestamp":"%s","signal":"%s"}\n' \
       "$bg_fallback_header" "$bg_job_id" "$BG_TASK_ID" "$BG_EXECUTION" "$BG_RESTART" \
       "$kind" "$code" "$(date -u +%Y-%m-%dT%H:%M:%SZ)" "$bg_signal_name" > "$tmp" &&
     mv -- "$tmp" "$BG_FALLBACK_DIR/${BG_ATTEMPT_ID}-${BG_EXECUTION}-${tmp##*.}.json"; then
    return 0
  fi
  printf 'BrainGnomes status fallback unavailable (%s, %s)\n' "$BG_FALLBACK_DIR" "$kind" >&2
  return 0
}
