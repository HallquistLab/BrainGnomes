"""Check direct worker overlap and snapshot isolation using the real shell locks."""
import fcntl
import os
from pathlib import Path
import subprocess
import sys
from tempfile import TemporaryDirectory


def assert_locked(path, mode):
    """Fail if a separate file description can take a conflicting lock."""
    with path.open("r+") as handle:
        try:
            fcntl.flock(handle, mode | fcntl.LOCK_NB)
        except BlockingIOError:
            return
        raise AssertionError(f"Missing worker lock on {path}")


with TemporaryDirectory() as tmp:
    base = Path(tmp)
    root = base / "bids"
    state = base / ".bids.braingnomes"
    state.mkdir()
    (state / "linked-files").touch()
    for subject in ("01", "02"):
        tree = root / ("sub-" + subject)
        tree.mkdir(parents=True)
        (tree / "image").write_text("original")
        os.link(tree / "image", base / subject)
    (root / "dataset_description.json").write_text("{}")
    script = 'set -eu; source "$1"; pkg_dir=$(dirname "$1"); sub_id=$3; bg_bids_lock "$2" "$4"; '
    args = ["worker", sys.argv[1], str(root)]
    with subprocess.Popen(["bash", "-c", script + "echo ready; read -r done", *args,
                           "01", "participant_write"], stdin=subprocess.PIPE, stdout=subprocess.PIPE) as writer:
        try:
            assert writer.stdout.readline() == b"ready\n"
            assert_locked(state / "lock", fcntl.LOCK_EX)
            assert_locked(state / "writers", fcntl.LOCK_EX)
            assert_locked(state / "sub-01.lock", fcntl.LOCK_SH)
            (root / "sub-01" / "image").write_text("changed")
            assert (base / "01").read_text() == "original"
            assert (base / "02").samefile(root / "sub-02" / "image")
            assert (state / "linked-files").exists()
            for mode in ("participant_read", "participant_write"):
                subprocess.run(["bash", "-c", script + "true", *args, "02", mode],
                               check=True, timeout=15)
        finally:
            writer.communicate(b"done\n", timeout=15)
    assert writer.returncode == 0
