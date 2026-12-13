"""Stage HeuDiConv output and journal publication on a shared POSIX filesystem."""
import csv
import fcntl
from contextlib import contextmanager
import hashlib
import json
import os
from pathlib import Path
import re
import shutil
import sys
import tempfile


def put_json(path, data):
    """Publish a JSON document by same-directory rename."""
    with tempfile.NamedTemporaryFile(mode="w", dir=path.parent, delete=False) as out:
        json.dump(data, out)
        out.flush()
        os.fsync(out.fileno())
    os.replace(out.name, path)


def digest(path):
    """Hash a regular file in bounded memory."""
    h = hashlib.sha256()
    with path.open("rb") as src:
        for block in iter(lambda: src.read(1024 * 1024), b""):
            h.update(block)
    return h.hexdigest()


def inventory(tree):
    """Record all staged files and reject links or special files."""
    files = {}
    for path in sorted(tree.rglob("*")):
        if path.is_symlink() or not (path.is_file() or path.is_dir()):
            raise ValueError(f"Unsupported staged entry {path}")
        if path.is_file():
            files[str(path.relative_to(tree))] = digest(path)
    return files


def unit_dir(row):
    """Return the BIDS-relative directory for a selected subject/session."""
    subject, session = row["sub_id"], row.get("ses_id")
    if not re.fullmatch("[A-Za-z0-9]+", subject) or (session and not re.fullmatch("[A-Za-z0-9]+", session)):
        raise ValueError("Invalid BIDS subject/session label")
    path = Path("sub-" + subject)
    return path / ("ses-" + session) if session else path


@contextmanager
def dataset_lock(root, state, mode):
    """Hold the cross-host advisory lock also used by the shell readers."""
    state.mkdir(exist_ok=True)
    if root.stat().st_dev != state.stat().st_dev:
        raise ValueError("BIDS root and staging must share a filesystem")
    with (state / "lock").open("a+b") as lock:
        fcntl.flock(lock, mode)
        yield


def prepare(stage, root, subject, session):
    """Seed a private cache and identify reusable work from matching inputs."""
    state = root.parent / ("." + root.name + ".braingnomes")
    unit = unit_dir(dict(sub_id=subject, ses_id=session))
    journal = state / "publication.json"
    # The normal case takes only a shared lock. If a publisher was killed,
    # finish its journal before taking a cache or overwrite baseline.
    while True:
        with dataset_lock(root, state, fcntl.LOCK_SH):
            if not journal.exists():
                return prepare_from_root(stage, root, state, unit, subject, session)
        with dataset_lock(root, state, fcntl.LOCK_EX):
            if journal.exists():
                finish(root, journal)


def heudiconv_cache_paths(subject, session=None):
    """Return candidate HeuDiConv cache directories (modern ses- prefix and legacy)."""
    base = Path(".heudiconv") / subject
    if session:
        return [base / ("ses-" + session), base / session]
    return [base]


def prepare_from_root(stage, root, state, unit, subject, session):
    """Copy shared inputs under the dataset lock and check the private cache."""
    baseline = inventory(root / unit) if (root / unit).exists() else None
    cache_candidates = heudiconv_cache_paths(subject, session)
    cache_path = next((p for p in cache_candidates if (root / p).is_dir()), cache_candidates[0])
    cache = root / cache_path
    private_cache = stage / "dataset" / cache_path
    if os.environ.get("heudiconv_clear_cache") != "1" and cache.is_dir():
        inventory(cache)  # Reject links before following any cache paths.
        shutil.copytree(cache, private_cache)
    raw = Path(os.environ["loc_sub_dicoms"])
    # Metadata and identity changes invalidate reuse. Stream the raw contents
    # so replacing inputs while preserving names and mtimes also invalidates it.
    image = Path(os.environ["heudiconv_container"]).resolve()
    image_stat = image.stat()
    inputs = [str(unit), str(raw.resolve()), inventory(raw),
              digest(Path(os.environ["heudiconv_heuristic"])), os.environ.get("cli_options"),
              str(image), image_stat.st_size, image_stat.st_ctime_ns,
              inventory(private_cache), os.environ.get("heudiconv_clear_cache")]
    key = hashlib.sha256(json.dumps(inputs, sort_keys=True).encode()).hexdigest()
    put_json(stage / "inputs.json", dict(key=key, baseline=baseline, state=str(state)))
    cached = state / "ready" / key
    if os.environ.get("reuse_conversion") != "1" or not cached.is_file():
        return
    prior = Path(json.loads(cached.read_text())["stage"])
    if not (prior / "ready.json").is_file():
        return
    previous = json.loads((prior / "ready.json").read_text())
    if previous["files"] != inventory(prior / "dataset"):
        return
    # The new execution is private, even if a later requeue modifies its cache.
    shutil.copytree(prior / "dataset", stage / "dataset", dirs_exist_ok=True)
    put_json(stage / "reused.json", dict(attempt=previous["attempt"]))


def ready(stage, subject, session, attempt):
    """Seal a conversion only after the expected unit contains imaging output."""
    tree = stage / "dataset"
    # This dataset belongs exclusively to the finished conversion process.
    (tree / "heudiconv.lock").unlink(missing_ok=True)
    unit = tree / unit_dir(dict(sub_id=subject, ses_id=session))
    if not any(p.stat().st_size for p in unit.rglob("*.nii*") if p.name.endswith((".nii", ".nii.gz"))):
        raise ValueError(f"No converted NIfTI found in {unit}")
    put_json(stage / "ready.json", dict(attempt=attempt, files=inventory(tree)))
    inputs_file = stage / "inputs.json"
    if inputs_file.is_file():
        inputs = json.loads(inputs_file.read_text())
        if inputs.get("state") and inputs.get("key"):
            index = Path(inputs["state"]) / "ready"
            index.mkdir(parents=True, exist_ok=True)
            put_json(index / inputs["key"], dict(stage=str(stage)))


def clone(src, dst, independent=False):
    """Clone a complete entry. Its regular files are immutable between generations."""
    if src.is_symlink():
        raise ValueError(f"Cannot seal symbolic link {src}")
    if src.is_dir():
        dst.mkdir()
        for child in src.iterdir():
            clone(child, dst / child.name, independent)
    elif src.is_file():
        if independent:
            # A legacy HeuDiConv run or another cooperating writer can modify
            # canonical files in place. Isolate the validated generation.
            shutil.copy2(src, dst)
        else:
            os.link(src, dst)
    else:
        raise ValueError(f"Cannot seal special file {src}")


def merge_keyed_tsv(src, dst, key_column, overwrite_keys=None):
    """Merge BIDS TSV rows by key_column, allowing updates only for overwrite_keys."""
    rows = {}
    columns = [key_column]
    allowed_overwrite = set(overwrite_keys or ())
    for is_incoming, path in ((False, dst), (True, src)):
        if not path.exists():
            continue
        with path.open(newline="") as file:
            reader = csv.DictReader(file, delimiter="\t")
            if not reader.fieldnames or key_column not in reader.fieldnames:
                raise ValueError(f"Missing {key_column} in {path}")
            columns.extend(c for c in reader.fieldnames if c not in columns)
            for row in reader:
                key = row[key_column]
                if not key or None in row:
                    raise ValueError(f"Malformed {dst.name} row in {path}")
                old = rows.setdefault(key, {})
                for column, value in row.items():
                    if value in (None, "", "n/a"):
                        continue
                    if column in old and old[column] != value:
                        if not (is_incoming and key in allowed_overwrite):
                            raise ValueError(f"Conflicting {dst.name} value for {key}, {column}")
                    old[column] = value
    # Replace the hard link before writing to preserve the previous generation.
    dst.unlink(missing_ok=True)
    with dst.open("w", newline="") as file:
        writer = csv.DictWriter(file, columns, delimiter="\t", restval="n/a", lineterminator="\n")
        writer.writeheader()
        writer.writerows(rows[key] for key in sorted(rows))


def merge_participants(src, dst, overwrite_keys=None):
    """Merge rows by participant_id, retaining every non-conflicting attribute."""
    merge_keyed_tsv(src, dst, "participant_id", overwrite_keys=overwrite_keys)


def merge_entry(src, dst, overwrite_participants=None, overwrite_sessions=None):
    """Merge staged content without silently replacing differing shared files."""
    if src.name == "participants.tsv" and src.is_file() and dst.exists():
        merge_participants(src, dst, overwrite_keys=overwrite_participants)
    elif re.fullmatch(r"sub-[A-Za-z0-9]+_sessions\.tsv", src.name) and src.is_file() and dst.exists():
        merge_keyed_tsv(src, dst, "session_id", overwrite_keys=overwrite_sessions)
    elif not dst.exists():
        clone(src, dst)
    elif src.is_dir() and dst.is_dir():
        for item in src.iterdir():
            merge_entry(item, dst / item.name,
                        overwrite_participants=overwrite_participants,
                        overwrite_sessions=overwrite_sessions)
    elif src.is_file() and dst.is_file():
        if digest(src) == digest(dst):
            return
        if src.suffix == ".json" and json.loads(src.read_text()) == json.loads(dst.read_text()):
            return
        raise ValueError(f"Conflicting BIDS file {dst.name}")
    else:
        raise ValueError(f"Conflicting BIDS entry {dst.name}")


def clear_unit_heudiconv_cache(dest, item, subject, ses_id):
    """Replace only the converted unit's HeuDiConv cache entries, preserving other sessions."""
    if ses_id:
        for rel in (Path(subject) / ("ses-" + ses_id), Path(subject) / ses_id):
            old_cache = dest / rel
            if old_cache.is_dir() and (item / rel).is_dir():
                shutil.rmtree(old_cache)
    elif (dest / subject).is_dir() and (item / subject).is_dir():
        for child in (item / subject).iterdir():
            old_entry = dest / subject / child.name
            if old_entry.is_dir() and not old_entry.is_symlink():
                shutil.rmtree(old_entry)
            elif old_entry.exists() or old_entry.is_symlink():
                old_entry.unlink()


def finish(root, journal):
    """Replay an interrupted publication under the canonical root's exclusive lock."""
    record = json.loads(journal.read_text())
    work = Path(record["work"])
    for name in record["changes"]:
        replacement = work / "publish" / name
        old = work / "backup" / name
        dest = root / name
        if replacement.exists():
            if dest.exists():
                if old.exists():
                    raise ValueError(f"Unexpected destination during journal recovery: {dest}")
                dest.rename(old)
            replacement.rename(dest)
        elif not dest.exists():
            raise ValueError(f"Missing journaled replacement: {dest}")
    for marker in record["markers"]:
        path = Path(marker["path"])
        path.parent.mkdir(parents=True, exist_ok=True)
        put_json(path, {"generation": record["generation"], "attempt": marker["attempt"]})
        path.with_name(path.name.removesuffix("_complete") + "_fail").unlink(missing_ok=True)
    put_json(work / "published.json", record)
    journal.unlink()


def publish(plan, run):
    """Verify exact attempts, assemble complete participants and publish a stable view."""
    root = Path(plan["root"]).resolve(strict=True)
    state = root.parent / ("." + root.name + ".braingnomes")
    state.mkdir(exist_ok=True)
    if root.stat().st_dev != state.stat().st_dev:
        raise ValueError("BIDS root and its publication workspace must share a filesystem")
    generation = plan["generation"]
    workbase = state / generation
    workbase.mkdir(exist_ok=True)
    # All aliases resolve to the same sibling lock. An exclusive NFS lock needs write access.
    lock = os.open(state / "lock", os.O_CREAT | os.O_RDWR, 0o660)
    try:
        fcntl.flock(lock, fcntl.LOCK_EX)
        journal = state / "publication.json"
        if journal.exists():
            finish(root, journal)
        current = workbase / "result.json"
        if current.exists():
            result = json.loads(current.read_text())
            if (Path(result["work"]) / "published.json").exists():
                put_json(run / "publication.json", result)
                return
        work = Path(tempfile.mkdtemp(prefix="build-", dir=workbase))
        view = work / "dataset"
        changes = work / "publish"
        view.mkdir()
        changes.mkdir()
        (work / "backup").mkdir()
        if (root / "heudiconv.lock").exists():
            raise ValueError("Active external HeuDiConv lock at BIDS root")
        groups = {}
        for row in plan["units"]:
            groups.setdefault(row["sub_id"], []).append(row)
        eligible, rejected, markers = [], {}, []
        for subject, rows in groups.items():
            stages = []
            for row in rows:
                unit = unit_dir(row)
                if row["route"] == "existing":
                    if not (root / unit).is_dir():
                        rejected[subject] = "Selected BIDS input is missing"
                    continue
                stage = Path(row["stage"]) if row.get("stage") else None
                if stage is None or not row.get("successful") or not (stage / "ready.json").is_file():
                    rejected[subject] = "Selected conversion lacks successful attempt evidence"
                    break
                if stage.stat().st_dev != root.stat().st_dev:
                    rejected[subject] = "Staged conversion is on a different filesystem from BIDS root"
                    break
                try:
                    sealed = json.loads((stage / "ready.json").read_text())
                    staged_files = inventory(stage / "dataset")
                except (OSError, ValueError) as exc:
                    rejected[subject] = f"Staged conversion could not be verified: {exc}"
                    break
                if sealed["attempt"] != row["attempt"] or sealed["files"] != staged_files:
                    rejected[subject] = "Staged manifest does not match selected attempt"
                    break
                inputs_file = stage / "inputs.json"
                if inputs_file.exists():
                    inputs = json.loads(inputs_file.read_text())
                    index = state / "ready"
                    index.mkdir(exist_ok=True)
                    put_json(index / inputs["key"], dict(stage=str(stage)))
                    if plan["overwrite"]:
                        current_files = inventory(root / unit) if (root / unit).exists() else None
                        if current_files != inputs["baseline"] and current_files != inventory(stage / "dataset" / unit):
                            rejected[subject] = f"Selected input changed before overwrite: {unit}"
                            break
                stages.append((row, stage))
            if subject in rejected:
                continue
            if not stages:
                eligible.append(subject)
                continue
            # Stage each participant in isolation so per-subject defects quarantine
            # only that participant while shared metadata conflicts still fail closed.
            trial = work / ("trial-" + subject)
            trial.mkdir()
            subject_dir_name = "sub-" + subject
            overwrite_participants = {subject_dir_name} if plan["overwrite"] else None
            overwrite_sessions = {
                "ses-" + row["ses_id"] for row, _ in stages if row.get("ses_id")
            } if plan["overwrite"] else None
            shared_items = []
            try:
                for row, stage in stages:
                    unit = unit_dir(row)
                    for item in (stage / "dataset").iterdir():
                        if item.name.startswith("sub-") and item.name != unit.parts[0]:
                            raise ValueError("HeuDiConv emitted an unselected participant")
                        if item.name == unit.parts[0] and len(unit.parts) == 2:
                            unexpected = [p for p in item.glob("ses-*") if p.name != unit.parts[1]]
                            if unexpected:
                                raise ValueError("HeuDiConv emitted an unselected session")
                        if item.name not in (subject_dir_name, ".heudiconv"):
                            shared_items.append(item)
                            continue
                        dest = trial / item.name
                        if not dest.exists():
                            source_base = changes / item.name if (changes / item.name).exists() else root / item.name
                            if source_base.exists():
                                clone(source_base, dest)
                        if plan["overwrite"] and item.name == unit.parts[0]:
                            target = trial / unit
                            if target.exists():
                                if len(unit.parts) == 1 and any(target.glob("ses-*")):
                                    raise ValueError("Sessionless replacement would discard existing sessions")
                                shutil.rmtree(target)
                        if item.name == ".heudiconv":
                            clear_unit_heudiconv_cache(dest, item, subject, row.get("ses_id"))
                        merge_entry(item, dest, overwrite_sessions=overwrite_sessions)
            except ValueError as exc:
                rejected[subject] = str(exc)
                shutil.rmtree(trial, ignore_errors=True)
                continue
            # Merge dataset-level metadata; conflicts here abort publication before root is touched.
            for item in shared_items:
                dest = trial / item.name
                if not dest.exists():
                    source_base = changes / item.name if (changes / item.name).exists() else root / item.name
                    if source_base.exists():
                        clone(source_base, dest)
                merge_entry(item, dest, overwrite_participants=overwrite_participants)
            for entry in trial.iterdir():
                target = changes / entry.name
                if target.is_dir() and not target.is_symlink():
                    shutil.rmtree(target)
                elif target.exists() or target.is_symlink():
                    target.unlink()
                entry.rename(target)
            trial.rmdir()
            eligible.append(subject)
            for row, _ in stages:
                markers.append(dict(path=row["marker"], attempt=row["attempt"]))
        # A conversion-only run still needs publication but has no dataset reader.
        for item in root.iterdir() if plan.get("gated", True) else ():
            if item.name not in (".bids_validation_complete", ".bids_validation_fail") and not (changes / item.name).exists():
                clone(item, view / item.name, independent=True)
        for item in changes.iterdir() if plan.get("gated", True) else ():
            clone(item, view / item.name, independent=True)
        result = dict(work=str(work), dataset=str(view), eligible=eligible, rejected=rejected,
                      generation=generation, markers=markers, changes=sorted(p.name for p in changes.iterdir()))
        put_json(current, result)
        put_json(journal, result)
        finish(root, journal)
        put_json(run / "publication.json", result)
    finally:
        os.close(lock)


if __name__ == "__main__":
    if sys.argv[1] == "prepare":
        prepare(Path(sys.argv[2]), Path(sys.argv[3]).resolve(strict=True), *sys.argv[4:])
    elif sys.argv[1] == "ready":
        ready(Path(sys.argv[2]), *sys.argv[3:])
    elif sys.argv[1] == "publish":
        plan_file = Path(sys.argv[2])
        publish(json.loads(plan_file.read_text()), plan_file.parent)
    else:
        raise SystemExit("Expected ready or publish")
