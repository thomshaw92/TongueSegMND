"""arrange lays out a finished run (also one from an older LATS) and work.zip round-trips the working files."""
from __future__ import annotations

import csv
import fcntl
import json
import zipfile

import pytest

from lats.arrange import arrange, main, names, unpack


def _old_run(tmp_path, ses=("ses-1", "ses-2"), inputs=True, name="sub-01"):
    out = tmp_path / name
    files = {"lats_run.json": json.dumps({"autofix": True, "timepoints": [
                 {"index": i, "image": f"/raw/x{i}.nii.gz"} for i in range(len(ses))]}),
             "sst/T_template0.nii.gz": "template", "sst/sst_seg_autofix.nii.gz": "final", "sst/sst_seg.nii.gz": "network",
             "qc/flags.json": json.dumps({"flags": ["tongue_change_tp01"]}),
             "stats/volumes.csv": "timepoint,subject_id,label_id\n" + "".join(f"{i},tp{i:02d},0\n" for i in range(len(ses))),
             "stats/longitudinal.csv": "timepoint,label_id,jac_pct_change\n" + "".join(f"{i},0,{i}.0\n" for i in range(len(ses))),
             "stats/sessions.csv": "timepoint,cnr\n" + "".join(f"{i},9\n" for i in range(len(ses)))}
    for i in range(len(ses)):
        files |= {f"labels/tp{i:02d}.nii.gz": f"labels {i}", f"qc/tp{i:02d}.png": f"png {i}",
                  f"intermediate/reg/tp{i:02d}_1Warp.nii.gz": f"warp {i}",
                  f"intermediate/enhance_crop/tp{i:02d}_cropEnhanced.nii.gz": f"crop {i}"}
    for rel, text in files.items():
        (out / rel).parent.mkdir(parents=True, exist_ok=True)
        (out / rel).write_text(text)
    if inputs:
        (out / "inputs.txt").write_text("".join(f"/bids/sub-01/{s}/anat/sub-01_{s}_T1w.nii.gz\n" for s in ses))
    return out


def test_an_older_run_is_laid_out_and_its_working_files_zipped(tmp_path):
    out = _old_run(tmp_path)
    arrange(out)
    top = sorted(p.name for p in out.iterdir())
    assert top == ["details", "inputs.txt", "qc", "sub-01_change.csv", "sub-01_flags.json", "sub-01_ses-1_labels.nii.gz",
                   "sub-01_ses-2_labels.nii.gz", "sub-01_sessions.csv", "sub-01_template.nii.gz",
                   "sub-01_template_labels.nii.gz", "sub-01_volumes.csv", "work.zip"]
    assert (out / "sub-01_template_labels.nii.gz").read_text() == "final"
    assert (out / "sub-01_ses-2_labels.nii.gz").read_text() == "labels 1" and (out / "qc/sub-01_ses-2.png").read_text() == "png 1"
    rows = list(csv.DictReader(open(out / "sub-01_volumes.csv")))
    assert [(r["timepoint"], r["session"]) for r in rows] == [("0", "ses-1"), ("1", "ses-2")]
    flags = json.loads((out / "sub-01_flags.json").read_text())
    assert flags["flags"] == ["tongue_change_tp01"] and flags["session_names"] == {"tp00": "ses-1", "tp01": "ses-2"}
    with zipfile.ZipFile(out / "work.zip") as z:
        assert sorted(z.namelist()) == ["intermediate/reg/tp00_1Warp.nii.gz", "intermediate/reg/tp01_1Warp.nii.gz"]
    assert sorted(p.name for p in (out / "details/intermediate").rglob("*") if p.is_file()) == [
        "tp00_cropEnhanced.nii.gz", "tp01_cropEnhanced.nii.gz"], "the cropped tongues stay out of the zip"
    unpack(out)
    assert (out / "details/intermediate/reg/tp01_1Warp.nii.gz").read_text() == "warp 1" and not (out / "work.zip").exists()
    arrange(out)
    assert (out / "work.zip").is_file() and sorted(p.name for p in out.iterdir()) == top


def test_names_fall_back_to_session_order_and_the_folder(tmp_path):
    out = _old_run(tmp_path, inputs=False, name="anything")
    arrange(out)
    assert names(out) == ("anything", ["tp00", "tp01"], "anything")
    assert (out / "anything_tp01_labels.nii.gz").is_file()
    one = _old_run(tmp_path, ses=("ses-3",), name="sub-01_ses-3")
    arrange(one)
    assert (one / "sub-01_ses-3_volumes.csv").is_file() and not (one / "sub-01_ses-3_change.csv").exists()
    assert (one / "sub-01_ses-3_labels.nii.gz").read_text() == "labels 0"


def test_unfinished_and_busy_runs_are_skipped(tmp_path, capsys):
    out = _old_run(tmp_path)
    (out / "qc/flags.json").unlink()
    with pytest.raises(ValueError, match="unfinished run from an older LATS"):
        arrange(out)
    busy = _old_run(tmp_path, name="sub-02")
    with open(busy / ".lats.lock", "w") as held:
        fcntl.flock(held, fcntl.LOCK_EX)
        assert main([str(out), str(busy)]) == 1
    assert not (busy / "details").exists() and "a LATS task is running in it" in capsys.readouterr().err
    assert main([str(busy)]) == 0 and (busy / "sub-01_flags.json").is_file()


def test_lats_lays_out_an_older_finished_run_and_restarts_an_unfinished_one(tmp_path, monkeypatch):
    from lats.cli import main as lats
    out = _old_run(tmp_path)
    assert lats(["-o", str(out), "-R", "docker", str(tmp_path / "a.nii.gz")]) == 0
    assert (out / "sub-01_flags.json").is_file() and (out / "details/lats_run.json").is_file()
    old = _old_run(tmp_path, name="sub-03")
    (old / "qc/flags.json").unlink()

    class Failing:
        def run(self, **kw):
            raise RuntimeError("stops the test run after the clear-out")
    monkeypatch.setattr("lats.cli.check_dependencies", lambda config: [])
    monkeypatch.setattr("lats.utils.checks.preflight", lambda images: [])
    monkeypatch.setattr("lats.cli.build_workflow", lambda config: Failing())
    assert lats(["-o", str(old), "-R", "docker", str(tmp_path / "a.nii.gz")]) == 1
    assert sorted(p.name for p in old.iterdir()) == ["details", "inputs.txt"]
    assert [p.name for p in (old / "details").iterdir()] == ["lats_run.json"]
