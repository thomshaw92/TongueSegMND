"""Band profiles reproduce a known front-half Jacobian and refuse labels that do not match LATS's figures."""
from __future__ import annotations

import json
import math

import nibabel as nib
import numpy as np
import pytest

from lats.bands import band_rows, main


def _fake_run(tmp_path, front_jac=0.9, misreport=False, stray=False, name="run"):
    out = tmp_path / name
    det = out / "details"
    for d in ("sst", "jacobian", "stats"):
        (det / d).mkdir(parents=True)
    lat = np.zeros((12, 20, 8), int)
    lat[2:6, 5:15, 2:6], lat[6:10, 5:15, 2:6] = 201, 101
    lat[2:10, 5:15, 6] = np.where(np.arange(2, 10) < 6, 202, 102)[:, None]
    if stray:
        lat[6, 18, 4] = 101
    nib.save(nib.Nifti1Image(lat.astype(np.int16), np.eye(4)), str(det / "sst" / "sst_seg_lateralised.nii.gz"))
    tongue = lat > 0
    for i, j in enumerate((1.0, front_jac)):
        jac = np.ones(lat.shape)
        jac[:, 10:, :] = j
        nib.save(nib.Nifti1Image(jac, np.eye(4)), str(det / "jacobian" / f"tp{i:02d}_jacobian.nii.gz"))
        nib.save(nib.Nifti1Image(np.log(jac), np.eye(4)), str(det / "jacobian" / f"tp{i:02d}_logjacobian.nii.gz"))
        lines = []
        for k, name in ((1, "vertical"), (2, "superior longitudinal"), (0, "whole tongue")):
            m = tongue if k == 0 else tongue & (lat % 100 == k)
            vol = jac[m].sum() * (1.1 if misreport and k == 1 else 1.0)
            lines.append(f"{k}\t{name}\t{vol:.4f}\t{np.log(jac[m]).mean():.6f}")
        (det / "jacobian" / f"tp{i:02d}_jacobian_volumes.txt").write_text("\n".join(lines) + "\n")
    (det / "lats_run.json").write_text(json.dumps({"timepoints": [
        {"index": 0, "image": "/x/sub-01_ses-01_T1w.nii.gz"}, {"index": 1, "image": "/x/sub-01_ses-02_T1w.nii.gz"}]}))
    return out


@pytest.mark.parametrize("stray", [False, True])
def test_front_half_change_lands_in_front_bands(tmp_path, stray):
    rows = band_rows(_fake_run(tmp_path, stray=stray), n=10)
    whole = {r["band"]: r["mean_logjac"] for r in rows if r["timepoint"] == 1 and r["label_id"] == 0 and r["side"] == "both"}
    assert [whole[b] for b in range(1, 11)] == pytest.approx([math.log(0.9)] * 5 + [0.0] * 5, abs=2e-6)
    for t in (0, 1):
        for k in (0, 1, 2):
            sel = [r for r in rows if r["timepoint"] == t and r["label_id"] == k]
            both = sum(r["jac_volume_mm3"] for r in sel if r["side"] == "both")
            sides = sum(r["jac_volume_mm3"] for r in sel if r["side"] != "both")
            assert both == pytest.approx(sides)
    assert {r["input"] for r in rows} == {"sub-01_ses-01_T1w.nii.gz", "sub-01_ses-02_T1w.nii.gz"}


def test_refuses_labels_that_do_not_reproduce_lats(tmp_path):
    with pytest.raises(ValueError, match="do not reproduce"):
        band_rows(_fake_run(tmp_path, misreport=True), n=10)


def test_one_bad_run_does_not_stop_the_others(tmp_path, capsys):
    good, bad = _fake_run(tmp_path, name="good"), _fake_run(tmp_path, misreport=True, name="bad")
    for out in (good, bad):
        (out / "details" / "stats" / "volumes.csv").write_text("")
    (tmp_path / "sub-01_nipype").mkdir()
    assert main([str(bad), str(tmp_path / "sub-01_nipype"), str(good)]) == 1
    assert (good / "details" / "stats" / "bands_ap10.csv").is_file() and not (bad / "details" / "stats" / "bands_ap10.csv").exists()
    err = capsys.readouterr().err
    assert "do not reproduce" in err and "skipping" in err
