"""Exercise publisher process death, competing publication and conversion reuse on POSIX."""
import fcntl
import importlib.util
import json
import multiprocessing
import os
from pathlib import Path
import signal
import sys
from tempfile import TemporaryDirectory
from unittest.mock import patch


def interrupt_swap(module, plan, run, connection):
    """Pause a publisher after the backup rename, while it still owns the lock."""
    rename = Path.rename

    def rename_and_pause(path, destination):
        result = rename(path, destination)
        if path == Path(plan["root"]).resolve() / "sub-A":
            connection.send("old tree moved")
            signal.pause()
        return result

    with patch.object(Path, "rename", rename_and_pause):
        module.publish(plan, run)


def exercise(module, base):
    """Run two generations against one canonical root, then retry a staged unit."""
    root = base / "bids"
    state = base / ".bids.braingnomes"
    (root / "sub-A" / "ses-old").mkdir(parents=True)
    (root / "sub-A" / "ses-old" / "old.nii").write_text("existing")
    raw = base / "raw"
    raw.mkdir()
    (raw / "image.dcm").write_text("dicom")
    for name in ("heuristic", "container"):
        (base / name).write_text(name)
    os.environ.update(loc_sub_dicoms=str(raw), heudiconv_heuristic=str(base / "heuristic"),
                      heudiconv_container=str(base / "container"), reuse_conversion="1")
    runs = []
    for generation, session in (("one", "first"), ("two", "second")):
        run = base / generation
        stage = run / "stage"
        (stage / "dataset").mkdir(parents=True)
        module.prepare(stage, root, "A", session)
        unit = stage / "dataset" / "sub-A" / ("ses-" + session)
        unit.mkdir(parents=True)
        (unit / "image.nii").write_text(session)
        module.ready(stage, "A", session, generation)
        row = dict(sub_id="A", ses_id=session, stage=str(stage), attempt=generation,
                   marker=str(run / "conversion_complete"), successful=True, route="conversion")
        runs.append((dict(root=str(root), units=[row], generation=generation, overwrite=False), run))

    ctx = multiprocessing.get_context("fork")
    reader, writer = ctx.Pipe(duplex=False)
    first = ctx.Process(target=interrupt_swap, args=(module, *runs[0], writer))
    second = ctx.Process(target=module.publish, args=runs[1])
    first.start()
    try:
        assert reader.poll(15) and reader.recv() == "old tree moved"
        with (state / "lock").open("rb") as lock:
            try:
                fcntl.flock(lock, fcntl.LOCK_SH | fcntl.LOCK_NB)
            except BlockingIOError:
                pass
            else:
                raise AssertionError("Reader admitted during the swap")
        second.start()
        first.kill()
        first.join(15)
        second.join(20)
        assert first.exitcode == -signal.SIGKILL and second.exitcode == 0
    finally:
        for process in (first, second):
            if process.is_alive():
                process.kill()
                process.join(5)
    # The second publisher replayed the journal. Replaying the first controller
    # retrieves its original view even though the canonical dataset has advanced.
    module.publish(*runs[0])
    snapshots = [Path(json.loads((run / "publication.json").read_text())["dataset"]) for _, run in runs]
    assert {p.name for p in (snapshots[0] / "sub-A").iterdir()} == {"ses-old", "ses-first"}
    for tree in (root, snapshots[1]):
        assert {p.name for p in (tree / "sub-A").iterdir()} == {"ses-old", "ses-first", "ses-second"}
    assert not (state / "publication.json").exists()

    # A cleanup error after commit must not invalidate a successful publication.
    # Retrying that generation can reclaim the leftover backup.
    from unittest.mock import patch
    from io import StringIO
    backup = snapshots[0].parent / "backup"
    backup.mkdir()
    with patch.object(module.shutil, "rmtree", side_effect=PermissionError("busy")), patch("sys.stderr", new_callable=StringIO) as warning:
        module.publish(*runs[0])
        assert "could not reclaim publication backup" in warning.getvalue()
    assert backup.is_dir() and not (state / "publication.json").exists()
    module.publish(*runs[0])
    assert not backup.exists()

    # A failed detach must leave a retryable marker and the shared data intact.
    marker = state / "linked-files"
    with patch.object(module.shutil, "copy2", side_effect=OSError("no space")):
        try:
            module.detach_for_legacy_write(root, marker)
        except OSError as exc:
            assert "no space" in str(exc)
        else:
            raise AssertionError("Legacy writer admitted after failed detach")
    assert marker.exists()
    module.detach_for_legacy_write(root, marker)
    assert not marker.exists()

    for name, reuse in (("unchanged", True), ("changed", False)):
        stage = base / name
        (stage / "dataset").mkdir(parents=True)
        if not reuse:
            (raw / "image.dcm").write_text("replacement")
        module.prepare(stage, root, "A", "first")
        assert (stage / "reused.json").exists() == reuse


if __name__ == "__main__":
    sys.dont_write_bytecode = True
    spec = importlib.util.spec_from_file_location("bids_generation", sys.argv[1])
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    with TemporaryDirectory() as directory:
        exercise(module, Path(directory))
