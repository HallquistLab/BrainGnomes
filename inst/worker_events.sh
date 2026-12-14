# Emergency fallback when the verified R reporter cannot run.
bg_event() {
  local kind=$1 code=$2 tmp
  if mkdir -p -m 700 "$BG_RECEIPT_DIR" && tmp=$(mktemp "$BG_RECEIPT_DIR/.event.XXXXXXXXXXXX") &&
     printf '1\t%s\t%s\t%s\t%s\t%s\t%s\t%s\t%s\t%s\t%s\t%s\t%s\t%s\t%s\t%s\n' \
       "$BG_ATTEMPT_ID" "$bg_job_id" "$BG_TASK_ID" "$BG_EXECUTION" "$BG_RESTART" \
       "$kind" "$code" "$(date -u +%Y-%m-%dT%H:%M:%S.%NZ)" "$bg_job_id" - 0 "$bg_signal_name" "$BG_EXECUTION-${tmp##*.}" "$BG_EVENT_STAGE" "$BG_EVENT_UNIT" > "$tmp" &&
     mv -- "$tmp" "$BG_RECEIPT_DIR/$BG_EXECUTION-${tmp##*.}.tsv"; then
    return 0
  fi
  printf 'BrainGnomes status fallback unavailable (%s, %s)\n' "$BG_RECEIPT_DIR" "$kind" >&2
  return 0
}
