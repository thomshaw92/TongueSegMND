from __future__ import annotations

import nibabel as nib
import numpy as np

from lats.nodes.register import _warp_labels_to_timepoint


def _itk(path, params):
    path.write_text(
        "#Insight Transform File V1.0\n#Transform 0\nTransform: AffineTransform_double_3_3\n"
        f"Parameters: {' '.join(map(str, params))}\nFixedParameters: 0 0 0\n"
    )
    return str(path)


def test_native_labels_land_at_native_affine_of_sst_affine(tmp_path, ants):
    lab = np.zeros((20, 20, 20), np.uint8)
    lab[11:16, 10:15, 8:13] = 1
    sst = np.eye(4)
    sst[:3, 3] = -10
    nib.save(nib.Nifti1Image(lab, sst), tmp_path / "sst.nii.gz")
    ref = np.eye(4)
    ref[:3, 3] = [-10, -10, -5]
    nib.save(nib.Nifti1Image(np.zeros((24, 24, 24), np.float32), ref), tmp_path / "tp.nii.gz")
    r = _itk(tmp_path / "r.txt", [1.2, 0, 0, 0, 1.2, 0, 0, 0, 1.2, 0, 0, 0])
    a = _itk(tmp_path / "a.txt", [1, 0, 0, 0, 1, 0, 0, 0, 1, 0, 0, 10])
    out = _warp_labels_to_timepoint(str(tmp_path / "sst.nii.gz"), str(tmp_path / "tp.nii.gz"), 0,
                                    r, "", a, str(tmp_path / "out"))
    img = nib.load(out)
    ijk = np.argwhere(np.asarray(img.dataobj) == 1).mean(axis=0)
    got = img.affine[:3, :3] @ ijk + img.affine[:3, 3]
    assert np.allclose(got, [3.6, 2.4, 10.0], atol=0.5)


def test_stale_warp_is_not_returned_for_affine_only(tmp_path, monkeypatch):
    import subprocess
    from types import SimpleNamespace

    from lats.nodes.register import _register_timepoint

    (tmp_path / "tp00_1Warp.nii.gz").write_text("old")
    (tmp_path / "tp00_1InverseWarp.nii.gz").write_text("old")

    def fake_run(cmd, **kw):
        (tmp_path / "tp00_0GenericAffine.mat").write_text("new")
        return SimpleNamespace(returncode=0, stderr="")

    monkeypatch.setattr(subprocess, "run", fake_run)
    affine, warp, inv, _ = _register_timepoint("sst", "tp", 0, "a", 1, str(tmp_path))
    assert affine.endswith("tp00_0GenericAffine.mat") and warp == "" and inv == ""
