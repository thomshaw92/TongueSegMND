"""Jacobian volumes end to end with ANTs, and left and right in world space."""
from __future__ import annotations

import csv
import json

import nibabel as nib
import numpy as np
import pytest
import scipy.io as sio

from lats.nodes.jacobian import _jacobian_for_timepoint
from lats.nodes.lateralise import _lateralise_sst
from lats.nodes.stats import _aggregate, _stats_for_timepoint


def test_jacobian_volume_is_template_box_times_both_scales(tmp_path, ants):
    """An 8 mm box; the session is 0.9x the SST (|det| 0.729) and 1.05x the segmenter template (1.157625)."""
    lab = np.zeros((16, 16, 16), np.uint8)
    lab[4:12, 4:12, 4:12] = 1
    seg, sst, labels = str(tmp_path / "sst_seg.nii.gz"), str(tmp_path / "sst.nii.gz"), tmp_path / "labels.txt"
    nib.save(nib.Nifti1Image(lab, np.eye(4)), seg)
    nib.save(nib.Nifti1Image(np.zeros(lab.shape, np.float32), np.eye(4)), sst)
    labels.write_text("1 vertical\n")
    stats, jacs = [], []
    for tp, scale in enumerate((1.0, 0.9)):
        affine = tmp_path / f"sst2tp{tp}.txt"
        affine.write_text("#Insight Transform File V1.0\n#Transform 0\nTransform: AffineTransform_double_3_3\n"
                          f"Parameters: {scale} 0 0 0 {scale} 0 0 0 {scale} 0 0 0\nFixedParameters: 0 0 0\n")
        native = str(tmp_path / f"native{tp}.mat")
        sio.savemat(native, {"AffineTransform_double_3_3": np.r_[1.05 * np.eye(3).ravel(), 0, 0, 0][:, None]})
        jacs.append(_jacobian_for_timepoint(tp, sst, str(affine), "", seg, str(labels), native,
                                            str(tmp_path / "jacobian"), False)[2])
        stats.append(_stats_for_timepoint(tp, seg, str(labels), str(tmp_path / "per_tp")))
    label_id, _, jac_volume, _ = open(jacs[1]).readline().split("\t")
    assert label_id == "1" and float(jac_volume) == pytest.approx(512 * 0.729 * 1.157625, rel=1e-5)

    _, long_path = _aggregate(stats, jacs, seg, str(labels), ["a.nii.gz", "b.nii.gz"], str(tmp_path / "stats"))
    rows = {(r["timepoint"], r["label_id"]): r for r in csv.DictReader(open(long_path))}
    assert "logjac_pct_change" not in rows["0", "1"]
    assert float(rows["0", "1"]["logjac_pct_vs_template"]) == pytest.approx(15.7625, abs=1e-3)
    assert float(rows["1", "1"]["jac_pct_change"]) == pytest.approx(-27.1, abs=1e-3)
    assert float(rows["1", "1"]["logjac_pct_vs_template"]) == pytest.approx(100 * (0.729 * 1.157625 - 1), abs=1e-3)


def test_left_and_right_are_world_sides_on_las_storage_and_through_midline_json(tmp_path):
    aff = np.diag([-1.0, 1.0, 1.0, 1.0])
    aff[0, 3] = 10.0
    x = 10.0 - np.arange(21)
    lab = np.zeros((21, 6, 6), np.int16)
    lab[:, 2:4, 2:4] = 1
    lab[9:12, 0:2, 0:2] = 4
    nib.save(nib.Nifti1Image(lab, aff), str(tmp_path / "sst_seg.nii.gz"))

    def sides(midline_json=""):
        out, plane = _lateralise_sst(str(tmp_path / "sst_seg.nii.gz"), 4, "centroid", str(tmp_path / "sst"),
                                     midline_json=midline_json)
        return np.asarray(nib.load(out).dataobj)[:, 2, 2] // 100, json.loads(open(plane).read())

    side, plane = sides()
    assert np.array_equal(side, np.where(x > 0, 2, 1))
    qa = tmp_path / "qa.json"
    for shift in (0.0, 3.0):
        qa.write_text(json.dumps({"midline": {"point_mm": [plane["point_mm"][0] + shift, 0, 0],
                                              "normal": plane["normal"]}}))
        assert np.array_equal(sides(str(qa))[0], np.where(x > shift, 2, 1))


def test_mirror_midline_is_found_in_world_space_on_las_storage(tmp_path, ants):
    aff = np.diag([-1.0, 1.0, 1.0, 1.0])
    aff[:3, 3] = [16.0, -12.0, -12.0]
    i, j, k = np.indices((33, 25, 25))
    x, y, z = 16.0 - i, j - 12.0, k - 12.0
    img = 100 * np.exp(-((x - 2) / 6) ** 2 - (y / 8) ** 2 - (z / 5) ** 2) \
        + 30 * np.exp(-((abs(x - 2) - 4) / 2) ** 2 - ((y - 3) / 3) ** 2 - (z / 3) ** 2)
    nib.save(nib.Nifti1Image(img.astype(np.float32), aff), str(tmp_path / "sst.nii.gz"))
    nib.save(nib.Nifti1Image((img > 40).astype(np.int16), aff), str(tmp_path / "sst_seg.nii.gz"))
    out, plane = _lateralise_sst(str(tmp_path / "sst_seg.nii.gz"), 4, "mirror", str(tmp_path / "sst"),
                                 sst_image=str(tmp_path / "sst.nii.gz"))
    plane = json.loads(open(plane).read())
    assert plane["point_mm"][0] == pytest.approx(2.0, abs=0.2) and plane["normal"][0] > 0.999
    side = np.asarray(nib.load(out).dataobj) // 100
    assert (side[(img > 40) & (x > 2.5)] == 2).all() and (side[(img > 40) & (x < 1.5)] == 1).all()
