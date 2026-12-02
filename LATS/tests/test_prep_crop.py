"""prep_crop's world affine and spacing check with the segmenter replaced by a stand-in; the tongue-in-scan flag."""
from __future__ import annotations

import json
import os
import sys
from pathlib import Path

import nibabel as nib
import numpy as np
import pytest
import scipy.io as sio

import lats.nodes.segment as segment
from lats.config import LatsConfig, Timepoint
from lats.flags import write_flags

def _template_affine():
    c, s = np.cos(np.radians(30)), np.sin(np.radians(30))
    aff = np.eye(4)
    aff[:3, :3] = [[c, 0, s], [0, 1, 0], [-s, 0, c]]
    aff[:3, 3] = [-10, 5, -20]
    return aff


def _fake_segmenter(monkeypatch, crop_has_origin):
    """--prep-only on an oblique template with one marked voxel; crop box starts at z 3, x 5, y 7."""
    tmpl = _template_affine()
    warped = np.zeros((30, 32, 34), np.float32)
    warped[10, 12, 14] = 1.0

    def run(cmd, runtime, label):
        od = Path(cmd[cmd.index("--output") + 1])
        (od / "work").mkdir(parents=True, exist_ok=True)
        nib.save(nib.Nifti1Image(warped, tmpl), str(od / "reg_Warped.nii.gz"))
        crop_aff = tmpl.copy()
        if crop_has_origin:
            crop_aff[:3, 3] = (tmpl @ [3, 5, 7, 1])[:3]
        nib.save(nib.Nifti1Image(warped[3:13, 5:20, 7:25], crop_aff), str(od / "image_cropped.nii.gz"))
        sio.savemat(str(od / "work" / "reg_0GenericAffine.mat"),
                    {"AffineTransform_float_3_3": np.r_[np.eye(3).ravel(), 0, 0, 4][:, None], "fixed": np.zeros((3, 1))})
        (od / "work" / "crop.json").write_text(json.dumps(
            {"z_min": 3, "z_max": 13, "x_min": 5, "x_max": 20, "y_min": 7, "y_max": 25}))

    monkeypatch.setattr(segment, "_run", run)


def _prep(tmp_path, iso_mm=1.0):
    return segment._prep_crop_one(str(tmp_path / "native.nii.gz"), 0, "native", "", "seg.py", "T1w", "", "", 1,
                                  str(tmp_path / "prep_crop"), iso_mm)


def test_crop_world_affine_comes_from_the_template_whatever_the_crop_says(tmp_path, monkeypatch):
    for crop_has_origin in (False, True):
        _fake_segmenter(monkeypatch, crop_has_origin)
        fixed = nib.load(_prep(tmp_path)[0])
        marker = np.argwhere(np.asarray(fixed.dataobj) == 1)[0]
        assert np.allclose(nib.affines.apply_affine(fixed.affine, marker),
                           nib.affines.apply_affine(_template_affine(), [10, 12, 14]), atol=1e-4)


def _mat(path, linear, shift):
    sio.savemat(str(path), {"AffineTransform_double_3_3": np.r_[np.ravel(linear), shift][:, None],
                            "fixed": np.zeros((3, 1))})


def test_tongue_outside_the_scan_is_flagged(tmp_path):
    """Tongue at SST z 0 to 9 mm; SST to crop is 1.2x, template to native +4 mm in z, so native z = 1.2 z + 4."""
    lab = np.zeros((4, 4, 10), np.int16)
    lab[1:3, 1:3, :] = 1
    det = tmp_path / "details"
    (det / "sst").mkdir(parents=True)
    nib.save(nib.Nifti1Image(lab, np.eye(4)), str(det / "sst" / "sst_seg_autofix.nii.gz"))
    (det / "intermediate" / "reg").mkdir(parents=True)
    _mat(det / "intermediate" / "reg" / "tp00_0GenericAffine.mat", 1.2 * np.eye(3), [0, 0, 0])
    (det / "intermediate" / "prep_crop" / "tp00").mkdir(parents=True)
    _mat(det / "intermediate" / "prep_crop" / "tp00" / "native2template_0GenericAffine.mat", np.eye(3), [0, 0, 4])
    for n_slices, fraction in ((30, 1.0), (12, 0.7)):
        image = tmp_path / f"native{n_slices}.nii.gz"
        nib.save(nib.Nifti1Image(np.zeros((8, 8, n_slices), np.float32), np.eye(4)), str(image))
        result = write_flags(LatsConfig(output_prefix=tmp_path, timepoints=[Timepoint(0, image)]))
        assert result["values"]["tongue_in_scan_tp00"] == fraction
        assert ("tongue_outside_scan_tp00" in result["flags"]) == (fraction < 0.99)


def test_isotropic_mm_must_match_the_template_spacing(tmp_path, monkeypatch):
    _fake_segmenter(monkeypatch, False)
    with pytest.raises(ValueError, match="isotropic-mm 0.8 differs"):
        _prep(tmp_path, iso_mm=0.8)


def test_docker_runs_as_the_user_on_linux_only(monkeypatch):
    cmd = lambda runtime: segment._segmenter_cmd(runtime, "img", "", "", "", "/a/in.nii.gz", "/b", [])
    monkeypatch.setattr(sys, "platform", "linux")
    assert cmd("docker")[3:5] == ["--user", f"{os.getuid()}:{os.getgid()}"]
    assert "--user" not in cmd("apptainer")
    monkeypatch.setattr(sys, "platform", "darwin")
    assert "--user" not in cmd("docker")
