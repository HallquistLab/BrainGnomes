"""Screen selected DICOM directories in the conversion image without converting.

The caller suppresses third-party logs. Only fixed issue codes, counts, heuristic
line numbers and numeric scanner series numbers may leave this helper.
"""
import json
import os
import re
import sys
import tempfile
import traceback

from heudiconv import dicoms, parser, utils
from heudiconv.cli.run import get_parser
from heudiconv.convert import conversion_info
from heudiconv.parser import find_files, get_study_sessions
from heudiconv.utils import load_heuristic


def sample_files(directory, limit=64):
    """Spread a bounded sample across the same sorted tree as --files."""
    files = sorted(find_files(".*", topdir=directory, exclude_vcs=True,
                              exclude=r"/\.datalad/"))
    if len(files) <= limit:
        return files
    return [files[i * (len(files) - 1) // (limit - 1)] for i in range(limit)]


def looks_like_t1(seq):
    """Identify likely anatomical acquisitions, including silently dropped repeats."""
    name = f"{seq.protocol_name} {seq.series_description}".lower()
    return (not seq.is_derived and not re.search(r"localizer|scout|survey", name)
            and re.search(r"(?<![a-z])t1(?:w|[^a-z]|$)|mp[_ -]?rag|bravo", name))


def screen(unit, heuristic, options, mode, outdir):
    """Evaluate one --files invocation, retaining group counts even on collision."""
    counts = {"groups": 0, "series": 0}
    candidates = {}
    identities = {}
    original = getattr(heuristic, "infotoids", None)

    def note_t1(seq):
        """Deduplicate acquisitions without exposing protocol strings or UIDs."""
        number = re.match(r"^[0-9]+", str(seq.series_id))
        candidates[seq] = number[0] if number else "?"

    def capture(seqs, outdir):
        """Observe analyzed groups before HeuDiConv asserts identity uniqueness."""
        counts["groups"] += 1
        counts["series"] += len(seqs)
        for seq in seqs:
            if looks_like_t1(seq):
                note_t1(seq)
        ids = original(seqs, outdir=outdir) if original else {}
        # One T1w in each of two resolved sessions is ordinary.
        for seq in seqs:
            identities[seq] = (options.locator or ids.get("locator"),
                               unit["ses_id"] or ids.get("session"))
        return ids

    def result(issue, line=0):
        """Return a sanitized result, keeping all sampled findings advisory."""
        by_session = {}
        for seq, number in candidates.items():
            series = by_session.setdefault(identities.get(seq), {})
            series[seq.series_uid or seq.series_id] = number
        repeated = any(len(series) > 1 for series in by_session.values())
        status = "provisional" if mode == "sample" else "ok"
        if issue or repeated:
            status = "warning"
        if issue and mode == "full":
            status = "quarantine"
        return dict(counts, issue=issue, line=line, repeated_t1w=repeated,
                    t1w_series=",".join(number for series in by_session.values()
                                        for number in series.values()), status=status)

    heuristic.infotoids = capture
    dicoms.total_files = 0
    phase = "header_or_grouping_error"
    try:
        directory = unit["input_directory"]
        files = sample_files(directory) if mode == "sample" else [directory]
        if not files or not os.path.isdir(directory):
            return result("no_readable_series")
        studies = get_study_sessions(None, files, heuristic, outdir, unit["ses_id"],
                                     [unit["sub_id"]], grouping=options.grouping)
        if not studies or not counts["series"]:
            return result("no_readable_series")
        # Partial volumes change dim3/dim4 and invalidate many mapping rules.
        if mode == "sample":
            return result("")

        targets = set()
        for (locator, session, subject), group in studies.items():
            locator = options.locator if options.locator is not None else locator
            if locator == "unknown":
                return result("unknown_locator")
            if locator and hasattr(utils, "sanitize_path"):
                locator = utils.sanitize_path(locator, "locator")
            filegroup = {seq.series_id: paths for seq, paths in group.items()}
            if len(filegroup) != len(group):
                return result("ambiguous_series_id")
            phase = "infotodict_error"
            mapping = heuristic.infotodict(list(group))
            phase = "invalid_output_mapping"
            outputs = conversion_info(subject, os.path.join(outdir, locator or ""),
                                      mapping, filegroup, unit["ses_id"] or session)
            if not outputs:
                return result("empty_mapping")
            sources = {id(paths): seq for seq, paths in group.items()}
            for path, types, paths in outputs:
                if path.endswith("_T1w"):
                    note_t1(sources[id(paths)])
                for kind in types:
                    target = (os.path.normpath(path), "nii" if kind == "nii.gz" else kind)
                    if target in targets:
                        return result("duplicate_output")
                    targets.add(target)
        return result("")
    except (Exception, SystemExit) as error:
        frames = traceback.extract_tb(error.__traceback__)
        line = next((f.lineno for f in reversed(frames)
                     if os.path.realpath(f.filename) == heuristic.filename), 0)
        if isinstance(error, AssertionError) and str(error).startswith("Existing study session"):
            phase = "duplicate_study_session"
        elif line and phase == "header_or_grouping_error":
            phase = "heuristic_grouping_error"
        return result(phase, line)
    finally:
        heuristic.infotoids = original


def main(request, output):
    """Use the image's CLI defaults and isolate mutable heuristic state per unit."""
    with open(request) as stream:
        config = json.load(stream)
    cli = get_parser()
    options = cli.parse_args(config["cli_options"].split())
    if (not __debug__ or options.subjs is not None or options.session is not None
            or options.files is not None or options.dicom_dir_template or options.command
            or options.anon_cmd or options.heuristic or options.conv_outdir
            or options.outdir != cli.get_default("outdir") or options.converter != "dcm2niix"):
        raise ValueError("Unsupported identity or input override")
    rows = []
    for unit in config["units"]:
        heuristic = load_heuristic(config["heuristic"])
        with tempfile.TemporaryDirectory() as outdir:
            rows.append(screen(unit, heuristic, options, config["mode"], outdir))
        # HeuDiConv normally releases extracted archives on process exit.
        # Keep scratch bounded by the largest unit in this batch.
        if hasattr(getattr(parser, "tempdirs", None), "cleanup"):
            parser.tempdirs.cleanup()
        sys.modules.pop(heuristic.__name__, None)
    with open(output, "w") as stream:
        json.dump(rows, stream)


if __name__ == "__main__":
    main(*sys.argv[1:])
