# Emergency fallback when the verified R reporter cannot run.
bg_fallback_event() {
  local kind=$1 code=$2 tmp
  if mkdir -p -m 700 "$BG_FALLBACK_DIR" && tmp=$(mktemp "$BG_FALLBACK_DIR/.fb.XXXXXXXXXXXX") &&
     printf '1\t%s\t%s\t%s\t%s\t%s\t%s\t%s\t%s\t%s\t%s\t%s\n' \
       "$BG_ATTEMPT_ID" "$bg_job_id" "$BG_TASK_ID" "$BG_EXECUTION" "$BG_RESTART" \
       "$kind" "$code" "$(date -u +%Y-%m-%dT%H:%M:%S.%NZ)" "$bg_signal_name" \
       "$BG_EVENT_STAGE" "$BG_EVENT_UNIT" > "$tmp" &&
     mv -- "$tmp" "$BG_FALLBACK_DIR/${BG_ATTEMPT_ID}-${BG_EXECUTION}-${tmp##*.}.tsv"; then
    return 0
  fi
  printf 'BrainGnomes status fallback unavailable (%s, %s)\n' "$BG_FALLBACK_DIR" "$kind" >&2
  return 0
}
