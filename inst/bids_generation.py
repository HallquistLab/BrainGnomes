"""Stage HeuDiConv output and journal publication on a shared POSIX filesystem."""
import csv
import fcntl
from contextlib import contextmanager
from datetime import datetime, timezone
import hashlib
import json
import os
from pathlib import Path
import re
import shutil
import stat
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


def inventory(tree, same_device=False):
    """Record all staged files and reject links or special files."""
    if tree.is_symlink():
        raise ValueError(f"Unsupported staged entry {tree}")
    files = {}
    device = tree.stat().st_dev if same_device else None
    for path in sorted(tree.rglob("*")):
        info = path.lstat()
        if not (stat.S_ISREG(info.st_mode) or stat.S_ISDIR(info.st_mode)):
            raise ValueError(f"Unsupported staged entry {path}")
        if same_device and info.st_dev != device:
            raise ValueError(f"Entry crosses a filesystem boundary: {path}")
        if stat.S_ISREG(info.st_mode):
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
                # A direct writer may be replacing this participant's cache.
                with (state / ("sub-" + subject + ".lock")).open("a+b") as lock:
                    fcntl.flock(lock, fcntl.LOCK_SH)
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
    if os.environ.get("heudiconv_clear_cache", "").lower() not in ("1", "true", "yes") and cache.is_dir():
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
              str(cache_path), inventory(private_cache), os.environ.get("heudiconv_clear_cache")]
    key = hashlib.sha256(json.dumps(inputs, sort_keys=True).encode()).hexdigest()
    put_json(stage / "inputs.json", dict(key=key, baseline=baseline, state=str(state)))
    cached = state / "ready" / key
    if os.environ.get("reuse_conversion") != "1" or not cached.is_file():
        return
    # A stale, incomplete or damaged cache entry is a miss. Check the input
    # identity as well as the output hashes before skipping HeuDiConv.
    try:
        entry = json.loads(cached.read_text())
        prior = Path(entry["stage"])
        previous = json.loads((prior / "ready.json").read_text())
        if (not isinstance(previous, dict)
                or json.loads((prior / "inputs.json").read_text())["key"] != key
                or previous.get("inputs_digest") != digest(prior / "inputs.json")
                or previous["attempt"] != entry["attempt"]
                or previous["files"] != inventory(prior / "dataset")):
            return
        validate_scope(prior / "dataset", unit, subject, session)
    except (OSError, KeyError, TypeError, ValueError, csv.Error):
        return
    # Replace the seed completely using same-filesystem hard links (zero byte
    # copies): the finished conversion may have removed files or migrated from
    # a legacy cache layout to a modern one, and HeuDiConv will be skipped.
    shutil.rmtree(stage / "dataset")
    clone(prior / "dataset", stage / "dataset")
    put_json(stage / "reused.json", dict(attempt=previous["attempt"]))


def validate_scope(tree, unit, subject, session):
    """Check that staged images, metadata rows and caches belong to this unit."""
    if not any(p.is_file() and p.stat().st_size for p in (tree / unit).rglob("*.nii*")
               if p.name.endswith((".nii", ".nii.gz"))):
        raise ValueError(f"No converted NIfTI found in {unit}")
    if any(p.name != unit.parts[0] for p in tree.glob("sub-*")):
        raise ValueError("HeuDiConv emitted an unselected participant")
    participant = tree / unit.parts[0]
    if any(not session or p.name != "ses-" + session for p in participant.glob("ses-*")):
        raise ValueError("HeuDiConv emitted an unselected session")
    cache = tree / ".heudiconv"
    if cache.exists():
        if not cache.is_dir() or any(p.name != subject for p in cache.iterdir()):
            raise ValueError("HeuDiConv emitted an unselected participant cache")
        if session and (cache / subject).exists():
            allowed = {tree / p for p in heudiconv_cache_paths(subject, session)}
            if any(p not in allowed or not p.is_dir() for p in (cache / subject).iterdir()):
                raise ValueError("HeuDiConv emitted an unselected session cache")
    for path, column, expected in (
        (tree / "participants.tsv", "participant_id", participant.name),
        (participant / (participant.name + "_sessions.tsv"), "session_id", "ses-" + (session or "")),
    ):
        if path.exists():
            with path.open(newline="") as file:
                reader = csv.DictReader(file, delimiter="\t")
                if not reader.fieldnames or column not in reader.fieldnames:
                    raise ValueError(f"Missing {column} in {path.name}")
                for index, row in enumerate(reader):
                    if index or row[column] != expected or None in row or None in row.values():
                        raise ValueError(f"Invalid or unselected {column} in {path.name}")


def ready(stage, subject, session, attempt):
    """Seal a conversion only after the expected unit contains imaging output."""
    tree = stage / "dataset"
    # This dataset belongs exclusively to the finished conversion process.
    (tree / "heudiconv.lock").unlink(missing_ok=True)
    unit = tree / unit_dir(dict(sub_id=subject, ses_id=session))
    if not any(p.is_file() and p.stat().st_size for p in unit.rglob("*.nii*")
               if p.name.endswith((".nii", ".nii.gz"))):
        raise ValueError(f"No converted NIfTI found in {unit}")
    inputs_file = stage / "inputs.json"
    sealed = dict(attempt=attempt, execution=stage.name, files=inventory(tree))
    if inputs_file.is_file():
        sealed["inputs_digest"] = digest(inputs_file)
    put_json(stage / "ready.json", sealed)
    if inputs_file.is_file():
        inputs = json.loads(inputs_file.read_text())
        if inputs.get("state") and inputs.get("key"):
            index = Path(inputs["state"]) / "ready"
            index.mkdir(parents=True, exist_ok=True)
            put_json(index / inputs["key"], dict(stage=str(stage), attempt=attempt))


def clone(src, dst):
    """Clone a complete entry via same-filesystem hard links (zero byte copies).

    Cooperating publishers never modify canonical files in place (directories
    are swapped by rename and TSVs are unlinked before rewriting), so hard
    links isolate overlapping generations without duplicating imaging payloads.
    """
    if src.is_symlink():
        raise ValueError(f"Cannot seal symbolic link {src}")
    if src.is_dir():
        dst.mkdir()
        for child in src.iterdir():
            clone(child, dst / child.name)
    elif src.is_file():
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
            seen = set()
            for row in reader:
                key = row[key_column]
                if not key or key in seen or None in row or None in row.values():
                    raise ValueError(f"Malformed {dst.name} row in {path}")
                seen.add(key)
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
    if src.name == "participants.tsv" and src.is_file():
        merge_participants(src, dst, overwrite_keys=overwrite_participants)
    elif re.fullmatch(r"sub-[A-Za-z0-9]+_sessions\.tsv", src.name) and src.is_file():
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


def merge_unit_cache(tree, trial, root, subject, session):
    """Assemble just this participant's cache, retaining untouched sessions."""
    relative = Path(".heudiconv") / subject
    source = tree / relative
    if not source.exists():
        return
    if not source.is_dir():
        raise ValueError("Invalid HeuDiConv cache")
    target = trial / relative
    if not target.exists():
        target.parent.mkdir(exist_ok=True)
        if (root / relative).exists():
            clone(root / relative, target)
        else:
            target.mkdir()
    # Clear both aliases when a conversion changes the layout for one session.
    old_entries = ([trial / path for path in heudiconv_cache_paths(subject, session)]
                   if session else [target / p.name for p in source.iterdir()])
    for old in old_entries:
        if old.is_dir():
            shutil.rmtree(old)
        elif old.exists():
            old.unlink()
    merge_entry(source, target)


def verified_stage(row, root, overwrite):
    """Verify one exact conversion attempt before accepting any of its files."""
    unit = unit_dir(row)
    if not row.get("stage") or not row.get("successful"):
        raise ValueError("Selected conversion lacks successful attempt evidence")
    stage = Path(row["stage"])
    tree = stage / "dataset"
    if stage.stat().st_dev != root.stat().st_dev or tree.stat().st_dev != root.stat().st_dev:
        raise ValueError("Staged conversion is on a different filesystem from BIDS root")
    sealed = json.loads((stage / "ready.json").read_text())
    if not isinstance(sealed, dict):
        raise ValueError("Invalid staged manifest")
    if row.get("execution") and (stage.is_symlink() or stage.name != row["execution"]
                                 or sealed.get("execution") != row["execution"]):
        raise ValueError("Staged manifest does not match selected execution")
    if sealed["attempt"] != row["attempt"] or sealed["files"] != inventory(tree, same_device=True):
        raise ValueError("Staged manifest does not match selected attempt")
    validate_scope(tree, unit, row["sub_id"], row.get("ses_id"))
    inputs_file = stage / "inputs.json"
    if "inputs_digest" in sealed and sealed["inputs_digest"] != digest(inputs_file):
        raise ValueError("The staged overwrite baseline changed after conversion")
    if inputs_file.exists():
        inputs = json.loads(inputs_file.read_text())
        if overwrite:
            current = inventory(root / unit) if (root / unit).exists() else None
            if current != inputs["baseline"] and current != inventory(tree / unit):
                raise ValueError(f"Selected input changed before overwrite: {unit}")
    return tree


def assemble_participant(rows, root, trial, overwrite):
    """Build all selected sessions together before merging shared metadata."""
    shared = []
    markers = []
    for row in rows:
        unit = unit_dir(row)
        if row["route"] == "existing":
            if not (root / unit).is_dir():
                raise ValueError("Selected BIDS input is missing")
            continue
        tree = verified_stage(row, root, overwrite)
        participant = unit.parts[0]
        dest = trial / participant
        if not dest.exists() and (root / participant).exists():
            clone(root / participant, dest)
        if overwrite and (trial / unit).exists():
            if len(unit.parts) == 1 and any(dest.glob("ses-*")):
                raise ValueError("Sessionless replacement would discard existing sessions")
            shutil.rmtree(trial / unit)
        session = row.get("ses_id")
        keys = {"ses-" + session} if session and overwrite else None
        merge_entry(tree / participant, dest, overwrite_sessions=keys)
        merge_unit_cache(tree, trial, root, row["sub_id"], session)
        shared.extend(p for p in tree.iterdir() if p.name not in (participant, ".heudiconv"))
        markers.append(dict(path=row["marker"], attempt=row["attempt"], execution=row.get("execution")))
    return shared, markers


def detach_for_legacy_write(root, marker, subject=None):
    """Isolate in-place writes under the matching dataset or participant lock."""
    # Only pay this cost on the first legacy conversion after publication.
    # Keep the marker on failure so a retry finishes any remaining files.
    def detach(tree):
        for path in tree.iterdir():
            info = path.lstat()
            if stat.S_ISDIR(info.st_mode):
                detach(path)
            elif stat.S_ISREG(info.st_mode) and info.st_nlink > 1:
                with tempfile.NamedTemporaryFile(dir=marker.parent, delete=False) as out:
                    temp = Path(out.name)
                try:
                    shutil.copy2(path, temp)
                    os.replace(temp, path)
                finally:
                    temp.unlink(missing_ok=True)

    if subject is None:
        detach(root)
        marker.unlink()
    else:
        # Direct conversions leave top-level metadata alone. Other participants
        # can still share files with published views, so retain the marker.
        unit = unit_dir(dict(sub_id=subject))
        for relative in (unit, Path(".heudiconv") / subject, Path("sourcedata") / unit):
            tree = root / relative
            if tree.is_dir():
                detach(tree)


def reclaim_backup(backup):
    """Leave an already committed publication usable if cleanup fails."""
    try:
        if backup.exists():
            shutil.rmtree(backup)
    except OSError as exc:
        print(f"Warning: could not reclaim publication backup {backup}: {exc}", file=sys.stderr)


def finish(root, journal):
    """Replay an interrupted publication under the canonical root's exclusive lock."""
    record = json.loads(journal.read_text())
    work = Path(record["work"])
    backup = work / "backup"
    # Mark even ungated publications, which can share files with reusable stages.
    # Create this before the first swap, including on journal replay.
    (journal.parent / "linked-files").touch()
    backup.mkdir(exist_ok=True)
    for name in record["changes"]:
        replacement = work / "publish" / name
        old = backup / name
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
        put_json(path, {"generation": record["generation"], "attempt": marker["attempt"],
                        "execution": marker.get("execution"), "published_at": record.get("published_at")})
        path.with_name(path.name.removesuffix("_complete") + "_fail").unlink(missing_ok=True)
    put_json(work / "published.json", record)
    journal.unlink()
    # Reclaim replaced backup trees once the swap is durable and the journal is
    # cleared. Any earlier generation views retain their own hard links.
    reclaim_backup(backup)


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
                reclaim_backup(Path(result["work"]) / "backup")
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
            trial = Path(tempfile.mkdtemp(prefix="trial-", dir=work))
            try:
                shared, completed = assemble_participant(rows, root, trial, plan["overwrite"])
            except (ValueError, KeyError, TypeError, csv.Error, FileNotFoundError,
                    NotADirectoryError, IsADirectoryError, PermissionError) as exc:
                rejected[subject] = str(exc)
                shutil.rmtree(trial)
                continue
            if completed:
                participant = "sub-" + subject
                (trial / participant).rename(changes / participant)
                if (trial / ".heudiconv").exists():
                    # Clone the root cache once per generation, not once per subject.
                    cache = changes / ".heudiconv"
                    if not cache.exists():
                        if (root / ".heudiconv").exists():
                            clone(root / ".heudiconv", cache)
                        else:
                            cache.mkdir()
                    if (cache / subject).exists():
                        shutil.rmtree(cache / subject)
                    (trial / ".heudiconv" / subject).rename(cache / subject)
                    (trial / ".heudiconv").rmdir()
                # Combine the incoming sessions first. Overwrite may replace
                # an old value, never resolve disagreements between new rows.
                for item in shared:
                    merge_entry(item, trial / item.name)
                for item in trial.iterdir():
                    dest = changes / item.name
                    if not dest.exists() and (root / item.name).exists():
                        clone(root / item.name, dest)
                    merge_entry(item, dest, overwrite_participants={participant} if plan["overwrite"] else None)
            shutil.rmtree(trial)
            eligible.append(subject)
            markers.extend(completed)
        # A conversion-only run still needs publication but has no dataset reader.
        # Build the immutable generation view with same-filesystem hard links
        # (zero byte copies) and omit .heudiconv caches and root validation markers
        # that downstream BIDS readers never consume. External writers must
        # lock the root and replace files by rename or use a separate root.
        skip_view = {".bids_validation_complete", ".bids_validation_fail", ".heudiconv"}
        for item in root.iterdir() if plan.get("gated", True) else ():
            if item.name not in skip_view and not (changes / item.name).exists():
                clone(item, view / item.name)
        for item in changes.iterdir() if plan.get("gated", True) else ():
            if item.name not in skip_view:
                clone(item, view / item.name)
        result = dict(work=str(work), dataset=str(view), eligible=eligible, rejected=rejected,
                      published_at=datetime.now(timezone.utc).strftime("%Y-%m-%d %H:%M:%S"),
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
    elif sys.argv[1] == "detach":
        root = Path(sys.argv[2]).resolve(strict=True)
        marker = root.parent / ("." + root.name + ".braingnomes") / "linked-files"
        detach_for_legacy_write(root, marker, *sys.argv[3:])
    elif sys.argv[1] == "ready":
        ready(Path(sys.argv[2]), *sys.argv[3:])
    elif sys.argv[1] == "publish":
        plan_file = Path(sys.argv[2])
        publish(json.loads(plan_file.read_text()), plan_file.parent)
    else:
        raise SystemExit("Expected prepare, detach, ready or publish")
