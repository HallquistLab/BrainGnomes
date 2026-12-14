#!/usr/bin/env bash
# Run inside one Slurm task with a shared probe directory and a selected
# host scratch volume. Only the helper and image need to be visible here.
set -euo pipefail
source ./shell_functions
image=$1
runtime=$(command -v singularity || command -v apptainer)
scratch=$(mktemp -d "$2/bg-ctmp-integration.XXXXXXXX")
trap 'rm -rf -- "$scratch"' EXIT
export container_tmp_directory="$scratch/long_cluster_storage_path_segment_one_for_af_unix_verification/long_cluster_storage_path_segment_two_for_af_unix_verification/container_tmp"
export container_tmp_mount=/ctmp
export BG_CONTAINER_TMP_RECEIPT_DIR="$PWD"
bg_container_tmp_prepare
host_dir=$bg_ctmp_host_dir
original_tmp_usage=$(df -Pk /tmp | awk 'NR==2 {print $3}')
status=0
"$runtime" exec --cleanenv --containall -B "$bg_ctmp_bind" "$image" /bin/sh -eu -c '
  test "$TMPDIR" = /ctmp
  dd if=/dev/zero of="$TMPDIR/probe.bin" bs=1048576 count=4 2>/dev/null
  py=$(command -v python3 || command -v python || true)
  if [ -n "$py" ]; then
    # Python forkserver cannot re-import a program read from stdin.
    "$py" -c "$(cat <<PY
import multiprocessing
import tempfile
assert tempfile.gettempdir() == "/ctmp"
with multiprocessing.Manager() as manager:
    assert manager.address.startswith("/ctmp/"), manager.address
    assert len(manager.address.encode()) < 104
    probe = manager.dict()
    probe["value"] = 42
    assert probe["value"] == 42
    print("SOCKET=" + manager.address)
PY
)"
  fi
' || status=$?
current_tmp_usage=$(df -Pk /tmp | awk 'NR==2 {print $3}')
printf 'NODE_TMP_KB_DELTA=%s\n' "$((current_tmp_usage - original_tmp_usage))"
if [[ $status == 0 ]]; then
  test "$(wc -c < "$host_dir/probe.bin")" -eq 4194304
fi
bg_container_tmp_finish "$status"
if [[ $status != 0 ]]; then exit "$status"; fi
test ! -e "$host_dir"
test -s "$bg_ctmp_receipt_path"
