"""Session metrics recover known registrations and rank synthetic images by noise and blur."""
from __future__ import annotations

import csv
import json

import nibabel as nib
import numpy as np
import pytest
import scipy.io as sio
from scipy import ndimage as ndi

from lats.arrange import arrange
from lats.metrics import image_quality, position_flags, session_metrics, write_session_metrics


def _mat(path, linear, shift):
    path.parent.mkdir(parents=True, exist_ok=True)
    sio.savemat(str(path), {"AffineTransform_double_3_3": np.r_[np.ravel(linear), shift][:, None], "fixed": np.zeros((3, 1))})


def _phantom(noise, blur, seed=0):
    g = np.indices((40, 40, 40)) - 19.5
    ball = (g ** 2).sum(0) <= 10 ** 2
    lab = np.where(ball, 1 + (g[2] > -5) + (g[2] > 0) + (g[2] > 5), 0).astype(np.int16)
    img = ndi.gaussian_filter(np.where(ball, 100.0, 200.0), blur) if blur else np.where(ball, 100.0, 200.0)
    return img + np.random.default_rng(seed).normal(0, noise, img.shape), lab


def _iq(tmp_path, noise, blur):
    img, lab = _phantom(noise, blur)
    nib.save(nib.Nifti1Image(img.astype(np.float32), np.eye(4)), str(tmp_path / "i.nii.gz"))
    nib.save(nib.Nifti1Image(lab, np.eye(4)), str(tmp_path / "l.nii.gz"))
    return image_quality(tmp_path / "i.nii.gz", tmp_path / "l.nii.gz")


def test_image_quality_follows_noise_and_blur(tmp_path):
    quiet, noisy = _iq(tmp_path, 2, 0.5), _iq(tmp_path, 8, 0.5)
    assert quiet["cnr"] == pytest.approx(50, rel=0.2) and noisy["cnr"] == pytest.approx(12.5, rel=0.2)
    assert noisy["cv_vertical"] == pytest.approx(0.08, rel=0.25) and quiet["cv_genioglossus"] == pytest.approx(0.02, rel=0.25)
    sharp, blurred = _iq(tmp_path, 1, 0.5)["edge_sharpness"], _iq(tmp_path, 1, 2.0)["edge_sharpness"]
    assert sharp > 2 * blurred


def _run(tmp_path):
    out = tmp_path / "sub-01"
    d = out / "details"
    tongue = np.zeros((30, 30, 30), np.int16)
    tongue[10:20, 10:20, 10:20] = 1
    (d / "sst").mkdir(parents=True)
    nib.save(nib.Nifti1Image(tongue, np.eye(4)), str(d / "sst/sst_seg_autofix.nii.gz"))
    nib.save(nib.Nifti1Image(tongue.astype(np.float32), np.eye(4)), str(d / "sst/T_template0.nii.gz"))
    theta = np.radians(10)
    rot = np.array([[np.cos(theta), -np.sin(theta), 0], [np.sin(theta), np.cos(theta), 0], [0, 0, 1]])
    for i, (head, reg, shift) in enumerate(((np.eye(3), np.eye(3), 0.0), (1.05 * np.eye(3), 1.02 * rot, 1.0))):
        _mat(d / f"intermediate/prep_crop/tp{i:02d}/native2template_0GenericAffine.mat", head, [0, 0, 4 * i])
        _mat(d / f"intermediate/reg/tp{i:02d}_0GenericAffine.mat", reg, [0, 0, 0])
        field = np.zeros((30, 30, 30, 1, 3), np.float32)
        field[..., 0, :] = [shift, 2 * shift, 2 * shift]
        nib.save(nib.Nifti1Image(field, np.eye(4)), str(d / f"intermediate/reg/tp{i:02d}_1Warp.nii.gz"))
        (d / "jacobian").mkdir(exist_ok=True)
        nib.save(nib.Nifti1Image(np.full((30, 30, 30), 1.1 * np.linalg.det(reg), np.float32), np.eye(4)),
                 str(d / f"jacobian/tp{i:02d}_jacobian.nii.gz"))
    (d / "qc").mkdir()
    (d / "qc/flags.json").write_text(json.dumps({"flags": [], "values": {"tongue_in_scan_tp01": 0.98}}))
    (d / "lats_run.json").write_text(json.dumps({"timepoints": [{"index": i, "image": f"/x/sub-01_ses-{i + 1}_T1w.nii.gz"}
                                                                for i in range(2)]}))
    return out


def test_registrations_are_measured_against_the_mean(tmp_path):
    out = _run(tmp_path)
    a, b = session_metrics(out)
    assert (a["head_scale"], b["head_scale"]) == pytest.approx((1.05 ** -1.5, 1.05 ** 1.5))
    centre = np.array([14.5, 14.5, 14.5])
    assert a["head_shift_mm"] == pytest.approx(np.linalg.norm(0.05 * centre + [0, 0, 4]) / 2)
    assert (a["head_rotation_deg"], b["tongue_rotation_deg"]) == pytest.approx((0, 10), abs=1e-6)
    assert (a["tongue_scale"], b["tongue_scale"]) == pytest.approx((1, 1.02 ** 3))
    assert b["tongue_shift_mm"] == pytest.approx(np.linalg.norm(1.02 * rot_z(10) @ centre - centre))
    assert [b[f"tongue_shift_{k}_mm"] for k in ("right", "front", "up")] == pytest.approx(1.02 * rot_z(10) @ centre - centre)
    assert (b["tongue_turn_left_deg"], b["tongue_tilt_up_deg"], b["tongue_tilt_right_deg"]) == pytest.approx((10, 0, 0), abs=1e-6)
    assert (a["warp_mean_mm"], b["warp_mean_mm"], b["warp_p95_mm"]) == pytest.approx((0, 3, 3))
    assert b["warp_volume_ratio"] == pytest.approx(1.1, rel=1e-5) and b["tongue_in_scan"] == 0.98
    assert "cnr" not in a, "no image quality without the session's image"


def rot_z(deg):
    t = np.radians(deg)
    return np.array([[np.cos(t), -np.sin(t), 0], [np.sin(t), np.cos(t), 0], [0, 0, 1]])


def test_a_failed_measurement_leaves_no_session_table(tmp_path, monkeypatch):
    def fail(out):
        raise OSError("an image could not be read")

    monkeypatch.setattr("lats.metrics.session_metrics", fail)
    with pytest.raises(OSError):
        write_session_metrics(tmp_path)
    assert not (tmp_path / "details/stats/sessions.csv").exists(), "arrange would take a table with no rows as measured"


def test_arrange_writes_the_session_metrics_once(tmp_path):
    out = _run(tmp_path)
    arrange(out)
    rows = list(csv.DictReader(open(out / "sub-01_sessions.csv")))
    assert [(r["timepoint"], r["session"]) for r in rows] == [("0", "ses-1"), ("1", "ses-2")]
    assert float(rows[1]["tongue_rotation_deg"]) == pytest.approx(10, abs=1e-3) and rows[0]["cnr"] == ""
    (out / "details/stats/sessions.csv").write_text("timepoint,kept\n0,yes\n1,yes\n")
    arrange(out)
    assert list(csv.DictReader(open(out / "sub-01_sessions.csv")))[0]["kept"] == "yes", "measured once, then kept"


def test_sessions_far_from_the_mean_are_flagged(tmp_path):
    rows = [{"timepoint": "0", "tongue_shift_mm": "1.0", "tongue_rotation_deg": "1.0", "warp_mean_mm": "1.0", "head_scale": "0.9"},
            {"timepoint": "1", "tongue_shift_mm": "6.0", "tongue_rotation_deg": "", "warp_mean_mm": ""},
            {"timepoint": "2", "tongue_shift_mm": "1.0", "tongue_rotation_deg": "2.4", "warp_mean_mm": "1.0"},
            {"timepoint": "3", "tongue_shift_mm": "1.0", "tongue_rotation_deg": "1.0", "warp_mean_mm": "2.3"}]
    assert position_flags(rows) == ["position_tp01", "position_tp02", "position_tp03"]
    assert position_flags(rows[1:2]) == [], "a single session has nothing to differ from"
    out = _run(tmp_path)
    arrange(out)
    flags = json.loads((out / "sub-01_flags.json").read_text())
    assert flags["flags"] == ["position_tp01"] and flags["limits"]["tongue_rotation_deg"] == 2.25
    assert json.loads((out / "details/qc/flags.json").read_text())["flags"] == flags["flags"]
    arrange(out)
    assert json.loads((out / "sub-01_flags.json").read_text())["flags"] == flags["flags"], "not added twice"


def test_tilts_follow_the_anatomical_axes(tmp_path):
    out = _run(tmp_path)
    t = np.radians(4)
    up = np.array([[1, 0, 0], [0, np.cos(t), -np.sin(t)], [0, np.sin(t), np.cos(t)]])
    right = np.array([[np.cos(t), 0, np.sin(t)], [0, 1, 0], [-np.sin(t), 0, np.cos(t)]])
    lps = np.diag([-1, -1, 1])
    for rot, key in ((up, "tongue_tilt_up_deg"), (right, "tongue_tilt_right_deg")):
        _mat(out / "details/intermediate/reg/tp01_0GenericAffine.mat", lps @ rot @ lps, [0, 0, 0])
        b = session_metrics(out)[1]
        assert b[key] == pytest.approx(4, abs=1e-6) and b["tongue_rotation_deg"] == pytest.approx(4, abs=1e-6)
        assert (up @ [0, 1, 0])[2] > 0 and (right @ [0, 0, 1])[0] > 0, "front goes up; top goes right"
