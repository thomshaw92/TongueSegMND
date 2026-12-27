"""Re-apply checks the QA record and its template, and recomputes the run's band profiles."""
from __future__ import annotations

import dataclasses
import hashlib
import shutil

import pytest
from test_bands import _fake_run
from test_workflow import _finished_run, _qa_labels

from lats.reapply import prepare_reapply, reuse_files, write_applied

INCLUDE = {"status": "done", "decision": "include"}


def test_labels_without_a_record_are_refused(tmp_path):
    cfg = _finished_run(tmp_path)
    qa = _qa_labels(tmp_path, INCLUDE)
    qa.with_suffix("").with_suffix(".json").unlink()
    with pytest.raises(ValueError, match="no QA record"):
        prepare_reapply(dataclasses.replace(cfg, qa_labels=qa))


def test_template_hash_from_the_qa_app_is_checked(tmp_path, capsys):
    cfg = _finished_run(tmp_path)
    sha = hashlib.sha256((cfg.output_prefix / "details/sst/T_template0.nii.gz").read_bytes()).hexdigest()
    with pytest.raises(ValueError, match="different template"):
        prepare_reapply(dataclasses.replace(cfg, qa_labels=_qa_labels(tmp_path, {**INCLUDE, "template_sha256": "0" * 64})))
    prepare_reapply(dataclasses.replace(cfg, qa_labels=_qa_labels(tmp_path, {**INCLUDE, "template_sha256": sha})))
    assert "template_sha256" not in capsys.readouterr().err
    prepare_reapply(dataclasses.replace(cfg, qa_labels=_qa_labels(tmp_path, INCLUDE)))
    assert "no template_sha256" in capsys.readouterr().err, "an older record is applied with a note"


def _reapplied(out, bands_run):
    """What a finished re-apply leaves for lats.bands: the new labels, Jacobians, stats and manifest."""
    for rel in ("sst/sst_seg_lateralised.nii.gz", "lats_run.json", "jacobian"):
        (shutil.copytree if rel == "jacobian" else shutil.copy)(bands_run / "details" / rel, out / "details" / rel)
    (out / "details/stats").mkdir()
    (out / "details/stats/volumes.csv").write_text("x")


def test_band_profiles_are_recomputed_after_a_reapply(tmp_path):
    cfg = _finished_run(tmp_path)
    cfg = dataclasses.replace(cfg, qa_labels=_qa_labels(tmp_path, INCLUDE))
    out, src = cfg.output_prefix, _fake_run(tmp_path, name="bands_src")
    (out / "details/stats/bands_ap10.csv").write_text("from before the QA")
    rows = lambda name: (out / "details/stats" / name).read_text().count("\n")
    read = prepare_reapply(cfg)
    _reapplied(out, src)
    write_applied(cfg, read)
    assert rows("bands_ap10.csv") > 1 and (out / "details/pre_qa/stats/bands_ap10.csv").read_text() == "from before the QA"
    (out / "details/stats/bands_si4.csv").write_text("made after the first re-apply")
    read = prepare_reapply(cfg)
    _reapplied(out, src)
    write_applied(cfg, read)
    assert sorted(p.name for p in (out / "details/stats").glob("bands_*")) == ["bands_ap10.csv", "bands_si4.csv"]
    assert rows("bands_si4.csv") > 1


def test_a_failed_band_profile_leaves_the_run_unmarked(tmp_path):
    cfg = _finished_run(tmp_path)
    cfg = dataclasses.replace(cfg, qa_labels=_qa_labels(tmp_path, INCLUDE))
    out = cfg.output_prefix
    (out / "details/stats/bands_ap10.csv").write_text("from before the QA")
    read = prepare_reapply(cfg)
    (out / "details/stats").mkdir()
    (out / "details/stats/volumes.csv").write_text("x")
    with pytest.raises(ValueError, match="not marked as re-applied"):
        write_applied(cfg, read)
    assert not (out / "details/qa_applied.json").exists(), "the HPC task would skip this run as done"


def test_linear_registrations_have_no_warps(tmp_path):
    cfg = _finished_run(tmp_path)
    assert all(reuse_files(dataclasses.replace(cfg, reg_transform=t))["warp"] == ["", ""] for t in "tra")
    assert reuse_files(cfg)["warp"][0].name == "tp00_1Warp.nii.gz"


def test_a_reapply_clears_the_top_level_and_keeps_the_qa_labels(tmp_path, monkeypatch):
    from lats.arrange import arrange, unpack
    from lats.cli import main
    cfg = _finished_run(tmp_path)
    out = cfg.output_prefix
    arrange(out)
    wrong = tmp_path / "wrong_grid.nii.gz"
    shutil.copy(cfg.output_prefix / "details/sst/T_template0.nii.gz", wrong)
    monkeypatch.setattr("lats.cli.check_dependencies", lambda config: [])
    monkeypatch.setattr("lats.utils.checks.preflight", lambda images: [])
    argv = ["-o", str(out), "-R", "docker", "--qa-labels", str(wrong), *(str(tp.image) for tp in cfg.timepoints)]
    assert main(argv) == 1 and (out / "work.zip").is_file() and not (out / "details/intermediate/reg").exists(), \
        "a refused re-apply zips the working files again"
    unpack(out)
    cfg = dataclasses.replace(cfg, qa_labels=_qa_labels(tmp_path, INCLUDE))
    read = prepare_reapply(cfg)
    assert not (out / "out_flags.json").exists(), "a re-apply under way is not a finished run"
    _reapplied(out, _fake_run(tmp_path, name="bands_src"))
    write_applied(cfg, read)
    assert (out / "details/sst/qa_labels.nii.gz").read_bytes() == cfg.qa_labels.read_bytes()


def test_refix_reruns_the_template_fixes_without_a_qa_record(tmp_path, monkeypatch):
    import json

    import nibabel as nib
    import numpy as np
    cfg = _finished_run(tmp_path)
    out, sd = cfg.output_prefix, cfg.output_prefix / "details/sst"
    calls = []

    def fake_autofix(labels, image, output_dir, *settings):
        calls.append((labels, image, output_dir, settings))
        nib.save(nib.Nifti1Image(np.full((4, 4, 4), 2, np.uint8), np.eye(4)), sd / "sst_seg_autofix.nii.gz")

    monkeypatch.setattr("lats.nodes.autofix._autofix", fake_autofix)
    nib.save(nib.Nifti1Image(np.ones((4, 4, 4), np.uint8), np.eye(4)), sd / "sst_seg_autofix.nii.gz")
    refix = dataclasses.replace(cfg, qa_labels=sd / "sst_seg_autofix.nii.gz")
    run = json.loads((out / "details/lats_run.json").read_text())
    (out / "details/lats_run.json").write_text(json.dumps({**run, "prob_cut": 0.5}))
    with pytest.raises(ValueError, match="prob_cut"):
        prepare_reapply(refix, refix=True)
    assert not calls, "nothing is refixed when the settings differ from the run's"
    (out / "details/lats_run.json").write_text(json.dumps(run))
    assert prepare_reapply(refix, refix=True)["bands"] == []
    labels, image, output_dir, settings = calls[0]
    assert labels.endswith("sst/sst_seg.nii.gz") and image.endswith("sst/T_template0.nii.gz") and output_dir == str(sd)
    assert settings[3].endswith("sst/sst_seg_tongue_prob.nii.gz"), "without the probability maps, the saved tongue probability"
    assert (out / "details/pre_qa/stats/volumes.csv").is_file() and not (out / "details/qa_applied.json").exists()
    assert (np.asanyarray(nib.load(sd / "sst_seg_autofix.nii.gz").dataobj) == 2).all()


def test_refix_may_change_the_dark_cut_and_says_so(tmp_path, monkeypatch, capsys):
    import json

    import nibabel as nib
    import numpy as np
    cfg = _finished_run(tmp_path)
    out, sd = cfg.output_prefix, cfg.output_prefix / "details/sst"
    calls = []

    def fake_autofix(labels, image, output_dir, *settings):
        calls.append(settings)
        nib.save(nib.Nifti1Image(np.full((4, 4, 4), 2, np.uint8), np.eye(4)), sd / "sst_seg_autofix.nii.gz")

    monkeypatch.setattr("lats.nodes.autofix._autofix", fake_autofix)
    nib.save(nib.Nifti1Image(np.ones((4, 4, 4), np.uint8), np.eye(4)), sd / "sst_seg_autofix.nii.gz")
    run = json.loads((out / "details/lats_run.json").read_text())
    (out / "details/lats_run.json").write_text(json.dumps({**run, "dark_sd": 3.0, "dark_on": "n4"}))
    refix = dataclasses.replace(cfg, qa_labels=sd / "sst_seg_autofix.nii.gz", dark_sd=2.0, dark_on="template")
    prepare_reapply(refix, refix=True)
    assert calls and calls[0][-3:] == (2.0, cfg.side_shave, "template")
    assert "from --dark-sd 3.0 --dark-on n4 to --dark-sd 2.0 --dark-on template" in capsys.readouterr().err
    (sd / "autofix.json").write_text(json.dumps({"settings": {"dark_sd": 2.0, "dark_on": "template"}}))
    prepare_reapply(refix, refix=True)
    assert "dark cut" not in capsys.readouterr().err
    prepare_reapply(dataclasses.replace(refix, dark_sd=3.0, dark_on="n4"), refix=True)
    assert "from --dark-sd 2.0 --dark-on template to --dark-sd 3.0 --dark-on n4" in capsys.readouterr().err
