"""Opt-in smoke test. Run with Python in the configured HeuDiConv image."""
import json
from pathlib import Path
import sys
import tempfile

from pydicom.dataset import FileDataset, FileMetaDataset
from pydicom.uid import ExplicitVRLittleEndian, MRImageStorage, generate_uid

sys.path.insert(0, str(Path(sys.argv[1]).parent))
import dicom_preflight


def series(path, study, number, slices=2):
    """Write synthetic MR headers sharing a study and series across slices."""
    uid = generate_uid()
    for index in range(slices):
        meta = FileMetaDataset()
        meta.TransferSyntaxUID = ExplicitVRLittleEndian
        file = path / f"{number:02d}-{index:03d}.dcm"
        data = FileDataset(str(file), {}, file_meta=meta, preamble=b"\0" * 128)
        data.is_implicit_VR = False
        data.is_little_endian = True
        data.SOPClassUID = MRImageStorage
        data.SOPInstanceUID = generate_uid()
        data.StudyInstanceUID = study
        data.SeriesInstanceUID = uid
        data.PatientID = "SYNTHETIC"
        data.SeriesNumber = number
        data.InstanceNumber = index + 1
        data.ImageType = ["ORIGINAL", "PRIMARY", "M"]
        data.ProtocolName = data.SeriesDescription = "t1_mprage"
        data.Modality = "MR"
        data.Rows = data.Columns = 2
        data.ImageOrientationPatient = [1, 0, 0, 0, 1, 0]
        data.ImagePositionPatient = [0, 0, index]
        data.PixelSpacing = [1, 1]
        data.SliceThickness = 1
        data.save_as(str(file), write_like_original=False)


def check(root):
    """Exercise real grouping, heuristic errors, collisions and sampled misses."""
    units = []
    for name in ("single", "repeat", "collision", "invalid", "miss"):
        directory = root / name
        directory.mkdir()
        units.append(dict(input_directory=str(directory), sub_id="01", ses_id="a"))
        if name == "invalid":
            (directory / "invalid.dcm").write_text("SYNTHETIC")
            continue
        study = generate_uid()
        series(directory, study, 1, 100 if name == "miss" else 2)
        if name == "repeat":
            series(directory, study, 2)
        if name == "collision":
            series(directory, generate_uid(), 2)
        if name == "miss":
            series(directory, generate_uid(), 2, 1)
            (directory / "02-000.dcm").rename(directory / "01-001a.dcm")

    def run(rule, grouping="studyUID", mode="full", suffix=""):
        """Run one batch with a fresh synthetic heuristic."""
        path = root / "synthetic_heuristic.py"
        path.write_text("def infotodict(seqs):\n    " + rule + "\n" + suffix)
        config = dict(units=units, mode=mode, heuristic=str(path),
                      cli_options="--bids --grouping " + grouping)
        request, output = root / "request", root / "output"
        request.write_text(json.dumps(config))
        dicom_preflight.main(request, output)
        assert "SYNTHETIC" not in output.read_text()
        return json.loads(output.read_text())

    rule = "return {('sub-{subject}_T1w', ('nii.gz',), None): [s.series_id for s in seqs]}"
    rows = run(rule)
    print(rows)
    assert rows[0]["status"] == "ok" and rows[0]["series"] == 1
    assert rows[1]["issue"] == "duplicate_output" and rows[1]["t1w_series"] == "1,2"
    assert rows[2]["issue"] == rows[4]["issue"] == "duplicate_study_session"
    assert rows[3]["status"] == "quarantine"
    assert run(rule, mode="sample")[4]["status"] == "provisional"
    assert run(rule, "all")[2]["issue"] == "duplicate_output"
    rows = run(rule.replace(" for s in seqs", "").replace("s.series_id", "seqs[-1].series_id"))
    assert rows[1]["status"] == "warning" and rows[1]["repeated_t1w"]
    assert run(rule.replace("_T1w", "_run-{item:02d}_T1w"))[1]["status"] == "warning"
    assert run("return {}")[0]["issue"] == "empty_mapping"
    assert run(rule.replace("s.series_id", "'absent'"))[0]["issue"] == "invalid_output_mapping"
    rows = run("raise ValueError('SYNTHETIC')")
    assert rows[1]["issue"] == "infotodict_error" and rows[1]["line"] == 2
    assert rows[1]["repeated_t1w"]
    rows = run(rule, suffix="def infotoids(seqs, outdir):\n    raise ValueError('SYNTHETIC')\n")
    assert rows[0]["issue"] == "heuristic_grouping_error" and rows[0]["line"] == 4
    units[2]["ses_id"] = None
    rows = run(rule.replace("_T1w", "_{session}_T1w"), suffix=(
        "def infotoids(seqs, outdir):\n"
        "    return {'session': str(next(iter(seqs)).series_id[0])}\n"))
    assert rows[2]["groups"] == 2 and rows[2]["status"] == "ok"


with tempfile.TemporaryDirectory() as tmp:
    check(Path(tmp))
