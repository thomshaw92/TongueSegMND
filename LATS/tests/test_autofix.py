import json
import sys
from pathlib import Path

import nibabel as nib
import numpy as np
import pytest

from lats.config import LatsConfig, Timepoint
from lats.flags import shape, template_labels, write_flags
from lats.nodes.autofix import INFLONG, VERTICAL, _autofix, _fix_session, autofix, clip_suplong, dark_cut, dark_share, drop_pieces, genio_rules, shave_side, largest_piece, order_inflong, sl_cap, sl_layer, smooth, smooth_muscles, genio_gap, unhook, one_piece, GENIO, SUPLONG


def tongue():
    lab = np.zeros((24, 24, 22), np.int16)
    lab[4:20, 4:20, 4:16] = 1
    lab[4:20, 4:20, 14:16] = 2
    lab[10:14, 6:14, 5:12] = 4
    lab[5:8, 6:12, 5:9] = 3
    lab[16:19, 6:12, 5:9] = 3
    return lab


def test_pieces_go_to_what_surrounds_them():
    lab = tongue()
    lab[11:13, 9:11, 16:19] = 4
    lab[15, 15, 10] = 4
    out = drop_pieces(lab, (1, 1, 1))
    assert not out[11:13, 9:11, 16:19].any(), "blob outside the tongue removed"
    assert out[15, 15, 10] == 1, "an unconnected component inside the tongue joins its neighbour"
    thin = tongue()
    thin[16:19, 6:14, 5:9] = 1
    thin[17:19, 6:14, 5:9] = 3
    assert (drop_pieces(thin, (1, 1, 1)) == thin).all(), "thin side kept"


def test_one_tongue_and_clip():
    lab = tongue()
    lab[1:3, 1:3, 1:3] = 1
    assert not largest_piece(lab)[1:3, 1:3, 1:3].any()
    lab = tongue()
    lab[8:12, 8:12, 3] = 2
    out = clip_suplong(lab)
    assert not (out[:, :, :4] == 2).any() and (out[8:12, 8:12, 3] > 0).all()
    lab = tongue()
    lab[20, 10:12, 1:16] = 2
    out = clip_suplong(lab)
    assert not out[20, 10:12, 1:4].any(), "superior longitudinal below vertical touching no other muscle is removed"
    assert (out[20, 10:12, 4:16] == 2).all()


def test_cap_covers_the_dorsum_out_to_its_edges():
    lab = np.zeros((22, 26, 20), np.int16)
    lab[3:19, 4:22, 4:17] = 1
    lab[4:19, 4:22, 14:17] = 2
    lab[4:19, 11:13, 14:17] = 1
    lab[8:10, 16:18, 14:17] = 1
    out = sl_cap(lab)
    assert (out[4:19, 11:13, 14:17] == 2).all() and (out[8:10, 16:18, 14:17] == 2).all()
    assert (out[3, 4:22, 14:17] == 2).all() and (out[3, 4:22, 13] == 1).all(), "the edge is capped, at the cap's thickness"
    assert (out[:, :, :14] == lab[:, :, :14]).all(), "only the cap's thickness changes"


def test_trim_removes_dark_surface_and_keeps_the_layers():
    lab = tongue()
    lab[4:20, 4:20, 10:16] = 2
    img = np.where(lab > 0, 100.0, 0.0)
    img[:, :, 15] = 10.0
    out, changed = autofix(lab, img, (1, 1, 1))
    assert not out[:, :, 15].any() and changed["trim"] > 0 and changed["smooth"] >= 0
    assert (out[8:16, 8:16, 14] == 2).all(), "superior longitudinal still caps the dorsum"


def test_inferior_longitudinal_trim_uses_its_own_band():
    lab = tongue()
    lab[4:9, 6:14, 5:10] = 3
    img = np.where(lab == 3, 60.0, np.where(lab > 0, 100.0, 0.0))
    img[4, 6:14, 5:10] = 30.0
    out, changed = autofix(lab, img, (1, 1, 1))
    assert not (out[4, 6:14, 5:10] == 3).any(), "dark outer surface trimmed"
    assert (out[6, 8:12, 6:9] == 3).all(), "inferior longitudinal itself kept, though darker than the core"
    assert changed["trim_il"] > 0


def test_node_works_in_any_voxel_order(tmp_path, monkeypatch):
    monkeypatch.setattr("lats.nodes.autofix._tongue_n4", lambda path, labels, d: np.asanyarray(nib.load(path).dataobj).astype(np.float32))
    lab = tongue()
    lab[11:13, 9:11, 16:19] = 4
    img = np.where(lab > 0, 100.0, 0.0)
    img[:, :, 15] = 10.0
    ras = np.diag([1.0, 1.0, 1.0, 1.0])
    sir = np.array([[0, 1.0, 0, 0], [0, 0, 1, 0], [1, 0, 0, 0], [0, 0, 0, 1]])
    outs = []
    for name, aff, flip, back in (("ras", ras, lambda a: a, lambda a: a),
                                  ("sir", sir, lambda a: a.transpose(2, 0, 1), lambda a: a.transpose(1, 2, 0))):
        d = tmp_path / name
        d.mkdir()
        nib.save(nib.Nifti1Image(flip(lab).astype(np.uint8), aff), str(d / "l.nii.gz"))
        nib.save(nib.Nifti1Image(flip(img).astype(np.float32), aff), str(d / "i.nii.gz"))
        outs.append(back(np.asanyarray(nib.load(_autofix(str(d / "l.nii.gz"), str(d / "i.nii.gz"), str(d))).dataobj)))
        r = json.loads((d / "autofix.json").read_text())
        assert r["changed"]["cap"] > 0 and r["settings"]["smooth"] == "outline only", "genioglossus on top is capped"
    assert (outs[0] == outs[1]).all()


def test_flags(tmp_path):
    cfg = LatsConfig(output_prefix=tmp_path / "out", timepoints=[Timepoint(index=0, image=tmp_path / "a.nii.gz")], prior_refine=True)
    sst, stats = cfg.output_prefix / "details" / "sst", cfg.output_prefix / "details" / "stats"
    sst.mkdir(parents=True)
    stats.mkdir()
    (sst / "prior_refine.json").write_text(json.dumps({"atlases_kept": 23}))
    lab = tongue()
    lab[5:8, 6:12, 5:9] = 1
    nib.save(nib.Nifti1Image(lab.astype(np.uint8), np.eye(4)), str(sst / "sst_seg_autofix.nii.gz"))
    net = lab.copy()
    net[20:22, 4:20, 4:16], net[4:6, 4:20, 14:16] = 1, 0
    (sst / "network").mkdir()
    nib.save(nib.Nifti1Image(net.astype(np.uint8), np.eye(4)), str(sst / "network" / "sst_seg_autofix.nii.gz"))
    (stats / "volumes.csv").write_text("timepoint,label_id,seg_jac_pct_diff\n0,0,6.0\n1,0,1.5\n")
    (stats / "longitudinal.csv").write_text("timepoint,label_id,jac_pct_change\n0,0,0.0\n1,0,12.0\n")
    r = write_flags(cfg)
    assert r["flags"] == ["il_sides", "seg_jac_tp00", "tongue_change_tp01"]
    assert (r["values"]["atlas_removed_cm3"], r["values"]["atlas_added_cm3"], r["values"]["atlases_kept"]) == (0.38, 0.06, 23)
    assert r["values"]["cap_coverage_pct"] == 100.0 and r["values"]["crop_edge_voxels"] == 0
    low = np.zeros((20, 20, 20), int)
    low[2:18, 2:18, 2:18] = 1
    low[3:5, 4:12, 3:5], low[14:16, 4:12, 9:11] = 3, 3
    assert shape(low, np.eye(4))["il_height_mm"] == 6.0
    assert json.loads((cfg.output_prefix / "details/qc/flags.json").read_text())["flags"] == r["flags"]
    qa = LatsConfig(output_prefix=cfg.output_prefix, timepoints=cfg.timepoints, prior_refine=True, qa_labels=sst / "sst_seg_autofix.nii.gz")
    (cfg.output_prefix / "details/pre_qa").mkdir()
    for used in (False, True):
        (cfg.output_prefix / "details/pre_qa/lats_run.json").write_text(json.dumps({"prior_refine": used}))
        assert ("atlas_removed_cm3" in write_flags(qa)["values"]) is used, "a re-apply follows the original run's --prior-refine"


def test_asymmetric_flag(tmp_path):
    cfg = LatsConfig(output_prefix=tmp_path / "out", timepoints=[Timepoint(index=0, image=tmp_path / "a.nii.gz")])
    sst = cfg.output_prefix / "details" / "sst"
    sst.mkdir(parents=True)
    (sst / "midline.json").write_text(json.dumps({"point_mm": [15.5, 0, 0], "normal": [1, 0, 0]}))
    lab = np.pad(tongue(), 4)
    for extra, flagged in ((False, False), (True, True)):
        if extra:
            lab[24:28, 10:22, 8:20] = 1
        nib.save(nib.Nifti1Image(lab.astype(np.uint8), np.eye(4)), str(sst / "sst_seg_autofix.nii.gz"))
        r = write_flags(cfg)
        assert ("asymmetric" in r["flags"]) is flagged
    assert r["values"]["unpaired_pct"] == round(100 * 144 / (lab > 0).sum(), 2)


def test_smoothing_only_removes_and_never_relabels():
    g = np.indices((32, 32, 32)) - 15.5
    ball = (g ** 2).sum(0) <= 12 ** 2
    rng = np.random.default_rng(0)
    rough = np.where(ball, rng.integers(1, 5, ball.shape), 0).astype(np.int16)
    top = ball & ~np.roll(ball, -1, axis=2)
    i = np.indices(ball.shape)
    rough[top & (g[2] > 8) & (i[0] % 3 == 0) & (i[1] % 3 == 0)] = 0
    rough[16, 16, 28] = 2
    out = smooth(rough, (1, 1, 1))
    assert not ((out > 0) & (rough == 0)).any(), "no tissue added: pits stay open"
    assert (out[out > 0] == rough[out > 0]).all(), "every kept voxel keeps its label"
    assert out[16, 16, 28] == 0, "a spike off the outline goes"


def test_thin_inferior_longitudinal_survives_smoothing():
    lab = np.zeros((20, 64, 20), np.int16)
    lab[2:18, 2:62, 2:18] = VERTICAL
    lab[9:11, 7:57, 5:7] = INFLONG
    out = smooth(lab, (1, 1, 1))
    assert (out == INFLONG).sum() >= 0.9 * (lab == INFLONG).sum(), "a 2 x 2 x 50 mm rod keeps most of its voxels"


def test_session_fix_keeps_left_right_and_muscles_consistent(tmp_path):
    lab = tongue()
    lat = np.where(lab > 0, np.where(np.arange(24)[:, None, None] < 12, 100, 200) + lab, 0)
    rng = np.random.default_rng(1)
    edge = (lab == 2) & (rng.random(lab.shape) < 0.3)
    lat[edge] -= 1
    faces = lambda a: sum(int((np.diff(a, axis=k) != 0).sum()) for k in range(3))
    for name, arr in (("l", lat % 100), ("lat", lat)):
        nib.save(nib.Nifti1Image(arr.astype(np.uint8), np.eye(4)), str(tmp_path / f"{name}.nii.gz"))
    main, side = _fix_session(str(tmp_path / "lat.nii.gz"), True, 1, str(tmp_path / "labels"), str(tmp_path / "lateral"))
    m, s = (np.asanyarray(nib.load(p).dataobj).astype(int) for p in (main, side))
    assert main.endswith("labels/tp01.nii.gz") and side.endswith("lateral/tp01.nii.gz")
    assert (m == s % 100).all(), "muscle labels follow the left-right labels"
    assert faces(s) < faces(lat) and ((s > 0) == (lat > 0)).all(), "unconnected components join their neighbours; the outline is not smoothed"


def test_no_inferior_longitudinal_above_superior_longitudinal():
    lab = tongue()
    lab[5:8, 14:18, 15] = 3
    out = order_inflong(lab)
    assert (out[5:8, 14:18, 15] == 2).all() and (out[5:8, 6:12, 5:9] == 3).all()


def test_no_inferior_longitudinal_in_the_top_quarter_of_its_coronal_slice():
    lab = tongue()
    lab[16:19, 6:9, 14:16] = 1      # no superior longitudinal over these columns
    lab[16:19, 6:9, 13:16] = 3      # inferior longitudinal climbing to the top (tongue z 4 to 15, top quarter above 12.25)
    out = order_inflong(lab)
    assert not (out[16:19, 6:9, 13:16] == 3).any() and (out[16:19, 6:12, 5:9] == 3).all()
    assert ((out > 0) == (lab > 0)).all()


def test_confidence_cut_drops_only_unsure_tongue(tmp_path, monkeypatch):
    lab = tongue()
    lab[8:16, 8:16, 16:19] = 2
    img = np.where(lab > 0, 100.0, 0.0)
    tp = np.where(lab > 0, 1.0, 0.0)
    tp[8:16, 8:16, 16:19] = 0.5
    kept, _ = autofix(lab, img, (1, 1, 1), tongue_prob=tp)
    cut, changed = autofix(lab, img, (1, 1, 1), tongue_prob=tp, prob_cut=0.99)
    assert kept[10:14, 10:14, 17].all() and not cut[8:16, 8:16, 17:].any(), "lump kept without the cut (2 mm smoothing rounds its top), gone with it"
    assert changed["prob_cut"] > 0 and ((cut[:, :, :15] > 0) == (kept[:, :, :15] > 0)).all(), \
        "confident tongue kept (the layer under the lump is rounded again by the 2 mm smoothing once the lump is gone)"
    monkeypatch.setattr("lats.nodes.autofix._tongue_n4", lambda path, labels, d: np.asanyarray(nib.load(path).dataobj).astype(np.float32))
    nib.save(nib.Nifti1Image(lab.astype(np.uint8), np.eye(4)), str(tmp_path / "l.nii.gz"))
    nib.save(nib.Nifti1Image(img.astype(np.float32), np.eye(4)), str(tmp_path / "i.nii.gz"))
    with pytest.raises(ValueError, match="probabilities"):
        _autofix(str(tmp_path / "l.nii.gz"), str(tmp_path / "i.nii.gz"), str(tmp_path), prob_cut=0.99)
    p4 = np.stack([1 - tp, tp], -1).astype(np.float32)
    nib.save(nib.Nifti1Image(p4, np.eye(4)), str(tmp_path / "p4.nii.gz"))
    nib.save(nib.Nifti1Image(tp.astype(np.float32), np.eye(4)), str(tmp_path / "p3.nii.gz"))
    runs = []
    for p in ("p4", "p3"):
        d = tmp_path / p
        _autofix(str(tmp_path / "l.nii.gz"), str(tmp_path / "i.nii.gz"), str(d), probs=str(tmp_path / f"{p}.nii.gz"), prob_cut=0.99)
        runs.append(np.asanyarray(nib.load(d / "sst_seg_autofix.nii.gz").dataobj))
    assert (runs[0] == runs[1]).all(), "the saved tongue probability gives the same labels as the probability maps"
    names = ("sst_seg_autofix.nii.gz", "sst_seg_tongue_prob.nii.gz", "autofix.json")
    for n in names:
        (tmp_path / n).hardlink_to(d / n)
    _autofix(str(tmp_path / "l.nii.gz"), str(tmp_path / "i.nii.gz"), str(d), probs=str(tmp_path / "p3.nii.gz"), prob_cut=0.5)
    assert not any((tmp_path / n).samefile(d / n) for n in names), "a rerun puts new files in the place of the old ones"


def test_genioglossus_rules_remove_it_from_the_side_and_top_only():
    lab = tongue()
    good = genio_rules(lab, (1, 1, 1))
    assert (good == lab).all(), "genioglossus in its place is untouched"
    lab[1:4, 8:12, 5:12] = 4
    lab[11:13, 9:11, 14] = 4
    lab[6:8, 9:11, 16:18] = 4
    out = genio_rules(lab, (1, 1, 1))
    assert not out[1:4, 8:12, 5:12].any() and not out[6:8, 9:11, 16:18].any(), "side column and lump on top removed"
    assert (out[11:13, 9:11, 14] == 2).all(), "enclosed voxels go to their neighbours"
    assert (out[10:14, 6:14, 5:12] == 4).all(), "genioglossus core kept"
    lab = np.zeros((24, 30, 22), np.int16)
    lab[4:20, 4:13, 4:16] = 1
    lab[4:20, 13:22, 4:16] = 2
    lab[10:14, 6:20, 6:12] = 4
    out = genio_rules(lab, (1, 1, 1))
    assert (out[10:14, 17:20, 6:12] == 2).all(), "removed genioglossus is not given back to genioglossus"
    assert (out[10:14, 6:17, 6:12] == 4).all()


def test_dark_cut_removes_only_thick_dark_tongue_joined_to_the_outside():
    g = np.indices((40, 40, 40))
    lab = np.where(((g - 20) ** 2).sum(0) <= 14 ** 2, 1, 0).astype(np.int16)
    rng = np.random.default_rng(0)
    img = np.where(lab > 0, 100.0, 5.0) + rng.normal(0, 5, lab.shape)
    lab[20:28, 14:26, 30:38] = 2
    img[20:28, 14:26, 31:38] = 20.0
    img[(lab == 1) & (((g - 20) ** 2).sum(0) > 13 ** 2)] = 40.0
    img[18:22, 18:22, 18:22] = 20.0
    out = dark_cut(lab, img)
    assert (out[21:27, 15:25, 32:37] > 0).mean() < 0.05, "thick dark lump removed (the opening leaves a few corners)"
    assert (out[18:22, 18:22, 18:22] == 1).all(), "enclosed dark spot kept"
    assert (out[lab == 1] == 1).mean() > 0.99, "thin dark surface layer kept"


def test_dark_cut_keeps_the_dark_base_of_the_tongue():
    lab = np.zeros((30, 30, 40), np.int16)
    lab[5:25, 5:25, 5:35] = 1
    img = np.where(lab > 0, 100.0, 5.0) + np.random.default_rng(0).normal(0, 3, lab.shape)
    img[5:25, 5:25, 5:11] = img[5:25, 18:25, 22:32] = 20.0
    out = dark_cut(lab, img)
    assert (out[5:25, 5:25, 5:11] == 1).all(), "dark base kept"
    assert (out[7:23, 20:25, 24:30] == 0).all(), "dark front above it removed"
    assert not dark_cut(lab, img, floor=0.0)[7:23, 7:23, 5:9].any()


def test_side_shave_takes_the_outer_side_of_vertical_and_superior_longitudinal_only():
    lab = tongue()
    lab[4, 6:12, 5:9] = 3
    out = shave_side(lab)
    assert not out[4, 14:20, 10:16].any() and not out[19, 14:20, 10:16].any(), "outer side of vertical and SL removed"
    assert (out[4, 6:12, 5:9] == 3).all(), "inferior longitudinal on the side kept"
    assert (out[5:19, 4:20, 15] == 2).all(), "top of superior longitudinal kept"
    assert (out[5:19] == lab[5:19]).all(), "nothing inside the side layer changes"


def test_autofix_equals_the_qa_app_reference():
    """LATS autofix and the QA app's Python twin give the same labels at the default settings."""
    ref = Path(__file__).resolve().parents[1] / "postproc-qa" / "reference"
    sys.path.insert(0, str(ref))
    import postproc_ref as R
    steps = {"sl_cap": True, "thin": True, "keep_frac": 0.9, "inferior_clip": True, "sl_trim": 2, "il_trim": 3, "trim_sd": 2.0, "follow_dorsum": True,
             "order": True, "dark_sd": 3.0, "prob_cut": 0.99, "smooth": True, "sigma": 2.0, "genio": True,
             "shave": True, "clean": True, "sl_layer": True, "muscle_smooth": True, "muscle_sigma": 1.0, "genio_gap": True, "unhook": True, "one_piece": True}
    zooms, rng = (1.0, 0.8, 1.2), np.random.default_rng(0)
    for lab in (tongue(), tongue()[:, :, 3:]):
        img = 0.3 + 0.7 * (lab > 0) + 0.05 * rng.standard_normal(lab.shape)
        prob = np.where(lab > 0, 0.999, 0.1)
        prob[4:9, 4:9, :] = 0.5
        mine, _ = autofix(lab, img, zooms, tongue_prob=prob, prob_cut=0.99)
        theirs = R.run_pipeline(lab.astype(np.int32), img, zooms, steps, tongue_prob=prob)
        assert int((mine != theirs).sum()) == 0


def test_empty_muscle_is_flagged(tmp_path):
    cfg = LatsConfig(output_prefix=tmp_path / "out", timepoints=[Timepoint(index=0, image=tmp_path / "a.nii.gz")])
    sst = cfg.output_prefix / "details" / "sst"
    sst.mkdir(parents=True)
    lab = np.pad(tongue(), 4)
    lab[lab == 4] = 1
    nib.save(nib.Nifti1Image(lab.astype(np.uint8), np.eye(4)), str(sst / "sst_seg_autofix.nii.gz"))
    assert [f for f in write_flags(cfg)["flags"] if f.startswith("label_missing")] == ["label_missing_4"]


def test_tongue_of_probability_zero_goes_after_the_dark_cut():
    lab = tongue()
    lab[6:18, 6:18, 16:19] = 2
    img = np.where(lab > 0, 100.0, 0.0) + np.random.default_rng(0).normal(0, 5, lab.shape)
    img[7:17, 7:17, 8:16] = 20.0
    prob = np.zeros(lab.shape)
    prob[..., :16] = lab[..., :16] > 0
    out, _ = autofix(lab, img, (1, 1, 1), tongue_prob=prob, prob_cut=0.99)
    assert not out[..., 16:].any() and out[8:16, 8:16, 8:15].all(), "the dark tongue under it never meets the outside, so it stays"


def test_flags_read_the_labels_this_run_made(tmp_path):
    out = tmp_path / "out"
    (out / "details" / "sst").mkdir(parents=True)
    for n in ("sst_seg", "sst_seg_autofix"):
        (out / "details" / "sst" / f"{n}.nii.gz").write_bytes(b"x")
    cfg = LatsConfig(output_prefix=out, timepoints=[Timepoint(index=0, image=tmp_path / "a.nii.gz")])
    import dataclasses
    assert template_labels(cfg).name == "sst_seg_autofix.nii.gz"
    assert template_labels(dataclasses.replace(cfg, autofix=False)).name == "sst_seg.nii.gz", "not a stale autofix file"


def test_the_cap_is_restored_after_the_probability_cut_as_in_the_qa_app():
    sys.path.insert(0, str(Path(__file__).resolve().parents[1] / "postproc-qa" / "reference"))
    import postproc_ref as R
    lab = tongue()
    img = 0.3 + 0.7 * (lab > 0)
    prob = np.where(lab > 0, 0.999, 0.1)
    prob[10:13, 10:13, 14:16] = 0.5
    out, changed = autofix(lab, img, (1, 1, 1), tongue_prob=prob, prob_cut=0.99)
    patch = out[10:13, 10:13]
    top = np.take_along_axis(patch, (patch.shape[2] - 1 - np.argmax(patch[..., ::-1] > 0, 2))[..., None], 2)
    assert changed["prob_cut"] > 0 and changed["cap_after_cut"] > 0 and (top == 2).all(), "superior longitudinal back on top"
    steps = {"sl_cap": True, "thin": True, "keep_frac": 0.9, "inferior_clip": True, "sl_trim": 2, "il_trim": 3, "trim_sd": 2.0, "follow_dorsum": True,
             "order": True, "dark_sd": 3.0, "prob_cut": 0.99, "smooth": True, "sigma": 2.0, "genio": True,
             "shave": True, "clean": True, "sl_layer": True, "muscle_smooth": True, "genio_gap": True, "unhook": True, "one_piece": True}
    assert (R.run_pipeline(lab.astype(np.int32), img, (1, 1, 1), steps, tongue_prob=prob) == out).all()


def test_cap_never_reaches_below_the_lowest_vertical_voxel():
    lab = np.zeros((20, 10, 20), np.int16)
    lab[2:12, 2:8, 10:16] = 1          # vertical, lowest voxel at z 10
    lab[2:12, 2:8, 16:18] = 2          # a superior longitudinal cap 2 voxels thick
    lab[12:16, 2:8, 2:7] = 4           # genioglossus topping its columns at z 6, below all vertical
    lab[2:7, 2:8, 17] = 1              # vertical on top in half the columns, so the cap has work to do
    out = sl_cap(lab)
    assert not ((out == 2) & (np.arange(20) < 10)).any(), "no superior longitudinal below the lowest vertical voxel"
    assert (out[12:16, 2:8, 2:7] == 4).all(), "low genioglossus left alone"
    assert (out[2:7, 2:8, 17] == 2).all(), "vertical-topped columns still capped"


def test_cap_leaves_steep_back_and_sides_alone():
    lab = np.zeros((14, 30, 24), np.int16)
    lab[2:12, 2:18, 4:16] = 1                       # vertical body, flat top at z 15
    lab[2:12, 2:10, 16:18] = 2                      # cap over the front half
    lab[2:12, 10:18, 16:18] = 4                     # genioglossus on the flat dorsum behind it
    for y in range(18, 26):                         # a steep back: each column 2 voxels lower (63 degrees)
        lab[2:12, y, 4:max(4, 17 - 2 * (y - 17))] = 4
    out = sl_cap(lab, (1.0, 1.0, 1.0))
    assert (out[2:12, 10:17, 17] == 2).all(), "genioglossus on the flat dorsum is capped"
    back = out[2:12, 19:25]
    assert not (back == 2).any(), "the steep back is not capped"
    assert (sl_cap(lab, (1.0, 2.5, 1.0))[2:12, 19:25] == 2).any(), "with wider columns the same steps are under 60 degrees and capped"


def test_even_layer_fills_vertical_teeth_and_keeps_the_superior_longitudinal_volume():
    lab = np.zeros((24, 24, 20), np.int16)
    lab[2:22, 2:22, 2:14] = 1
    lab[2:22, 2:22, 10:14] = 2                      # a 4-voxel superior longitudinal layer on a flat dorsum
    lab[7:9, 2:22, 10:13] = 1                       # a vertical tooth up into it, 2 voxels wide
    lab[12:15, 2:22, 8:10] = 2                      # and superior longitudinal hanging 2 voxels deeper elsewhere
    out = sl_layer(lab, (1.0, 1.0, 1.0))
    assert ((out > 0) == (lab > 0)).all(), "never adds or removes tongue"
    assert abs(int((out == 2).sum()) / int((lab == 2).sum()) - 1) < 0.03, "keeps the volume (up to ties at the depth)"
    depth = [np.count_nonzero(out[x, y, 2:14] == 2) for x in range(7, 17) for y in range(7, 17)]
    assert min(depth) == max(depth) == 4, "one even depth under the flat dorsum: no tooth, no hanging patch"


def test_muscle_smoothing_keeps_the_outline_and_absorbs_unconnected_components():
    lab = tongue()
    lab[11, 9, 8] = 1                               # an unconnected component of vertical inside genioglossus
    out = smooth_muscles(lab, (1.0, 1.0, 1.0))
    assert ((out > 0) == (lab > 0)).all(), "the outline stays"
    assert out[11, 9, 8] == 4 and set(np.unique(out[lab > 0])) == {1, 2, 3, 4}, "the unconnected component goes, every muscle stays"


def test_genioglossus_only_under_vertical():
    lab = np.zeros((12, 12, 20), np.int16)
    lab[2:10, 2:10, 2:18] = 1
    lab[2:10, 2:10, 15:18] = 2                      # superior longitudinal on top
    lab[4:8, 4:8, 3:15] = 4                         # genioglossus reaching up to touch it
    out = genio_gap(lab, (1.0, 1.0, 1.0))
    assert (out[4:8, 4:8, 11:15] == 1).all(), "genioglossus within 4 mm of superior longitudinal becomes vertical"
    assert (out[4:8, 4:8, 3:11] == 4).all() and ((out > 0) == (lab > 0)).all(), "the rest stays, the outline stays"


def test_vertical_hooking_under_genioglossus_becomes_genioglossus():
    lab = np.zeros((12, 20, 24), np.int16)
    lab[2:10, 2:18, 2:22] = 1
    lab[2:10, 2:18, 19:22] = 2                      # superior longitudinal on top
    lab[2:10, 2:9, 8:14] = 4                        # genioglossus in front; vertical above, below and behind it
    out = unhook(lab, (1.0, 1.0, 1.0))
    assert (out[2:10, 2, 7] == 4).all() and (out[2:10, 3, 5] == 4).all(), "vertical tucked under the front of genioglossus joins it"
    assert (out[2:10, 8, 2] == 1).all() and (out[2:10, 7, 3] == 1).all(), "vertical nearer the vertical behind stays: the edge curves"
    assert (out[2:10, 9:18, :] == lab[2:10, 9:18, :]).all(), "vertical behind genioglossus, in columns with none, stays"
    assert (out[2:10, 2:9, 14:19] == 1).all() and ((out > 0) == (lab > 0)).all(), "vertical above stays, the outline stays"


def test_each_muscle_ends_in_one_piece():
    lab = tongue()
    lab[12, 15, 10] = 2                             # an unconnected component of superior longitudinal inside vertical
    lab[6, 16, 12] = 4                              # an unconnected component of genioglossus
    lab[12, 17, 6] = 3                              # an unconnected component of inferior longitudinal; its two sides are 72 mm3 each
    out = one_piece(lab, (1, 1, 1))
    assert out[12, 15, 10] == 1 and out[6, 16, 12] == 1 and out[12, 17, 6] == 1, "unconnected components join the muscle around them"
    assert (out[lab == 3] == 3).sum() == 144, "both sides of inferior longitudinal stay"
    assert ((out > 0) == (lab > 0)).all() and (out[lab == 2] == 2).sum() == (lab == 2).sum() - 1


def dark_front(lab, img, value):
    """img with the front of the tongue (y 14 to 19 of tongue()) set to value."""
    out = img.copy()
    out[(lab > 0) & (np.indices(lab.shape)[1] >= 14)] = value
    return out


def test_dark_cut_on_the_template_equals_the_qa_app_reference():
    """With the dark cut measured on a second image, LATS autofix, its dark share and the QA app's twin agree."""
    sys.path.insert(0, str(Path(__file__).resolve().parents[1] / "postproc-qa" / "reference"))
    import postproc_ref as R
    steps = {"sl_cap": True, "thin": True, "keep_frac": 0.9, "inferior_clip": True, "sl_trim": 2, "il_trim": 3, "trim_sd": 2.0, "follow_dorsum": True,
             "order": True, "dark_sd": 2.0, "dark_on_template": True, "prob_cut": 0.99, "smooth": True, "sigma": 2.0, "genio": True,
             "shave": True, "clean": True, "sl_layer": True, "muscle_smooth": True, "muscle_sigma": 1.0, "genio_gap": True, "unhook": True, "one_piece": True}
    lab, zooms, rng = tongue(), (1.0, 0.8, 1.2), np.random.default_rng(1)
    img = 0.3 + 0.7 * (lab > 0) + 0.05 * rng.standard_normal(lab.shape)
    tpl = dark_front(lab, img, 0.35)
    prob = np.where(lab > 0, 0.999, 0.1)
    mine, changed = autofix(lab, img, zooms, tongue_prob=prob, prob_cut=0.99, dark_sd=2.0, dark_image=tpl)
    theirs = R.run_pipeline(lab.astype(np.int32), img, zooms, steps, tongue_prob=prob, dark_image=tpl)
    assert int((mine != theirs).sum()) == 0
    assert changed["dark"] > 0 and not (mine[:, 15:, :] > 0).any(), "the dark front is gone"
    assert dark_share(lab, tpl) == R.dark_share(lab.astype(np.int32), tpl) > 20
    assert dark_share(lab, img) == 0.0


def test_autofix_node_measures_the_dark_cut_on_the_template_only_when_asked(tmp_path, monkeypatch):
    lab = tongue()
    img = np.where(lab > 0, 100.0, 0.0)
    monkeypatch.setattr("lats.nodes.autofix._tongue_n4", lambda path, labels, d: img.astype(np.float32))
    nib.save(nib.Nifti1Image(lab.astype(np.uint8), np.eye(4)), str(tmp_path / "l.nii.gz"))
    nib.save(nib.Nifti1Image(dark_front(lab, img, 20.0).astype(np.float32), np.eye(4)), str(tmp_path / "t.nii.gz"))
    for on, cut in (("n4", False), ("template", True)):
        _autofix(str(tmp_path / "l.nii.gz"), str(tmp_path / "t.nii.gz"), str(tmp_path), dark_on=on)
        r = json.loads((tmp_path / "autofix.json").read_text())
        assert r["settings"]["dark_on"] == on and (r["changed"]["dark"] > 0) is cut


def test_dark_tongue_flag(tmp_path):
    cfg = LatsConfig(output_prefix=tmp_path / "out", timepoints=[Timepoint(index=0, image=tmp_path / "a.nii.gz")])
    sst = cfg.output_prefix / "details" / "sst"
    sst.mkdir(parents=True)
    lab = tongue()
    nib.save(nib.Nifti1Image(lab.astype(np.uint8), np.eye(4)), str(sst / "sst_seg_autofix.nii.gz"))
    img = np.where(lab > 0, 100.0, 5.0) + np.random.default_rng(0).normal(0, 3, lab.shape)
    for tpl, flagged in ((img, False), (dark_front(lab, img, 30.0), True)):
        nib.save(nib.Nifti1Image(tpl.astype(np.float32), np.eye(4)), str(sst / "T_template0.nii.gz"))
        r = write_flags(cfg)
        assert ("dark_tongue" in r["flags"]) is flagged and (r["values"]["dark_tongue_pct"] > 5) is flagged
