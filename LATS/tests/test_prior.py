"""Atlas step: tempered Bayes, and re-registering atlases that miss the network tongue, and leaving out those that still miss."""
from __future__ import annotations

import json
import sys

import nibabel as nib
import numpy as np
import pytest

from lats.nodes.prior import rename_turned
from lats.utils.prior import atlas_muscles, degrees_apart, tempered_bayes


def test_tempered_bayes_follows_the_network_without_votes_and_the_atlases_with_them():
    rng = np.random.default_rng(0)
    probs = rng.dirichlet(np.ones(5), (6, 6, 6)).astype(np.float32)
    labels, q = tempered_bayes(probs, np.zeros(probs.shape, np.uint8))
    assert (labels == probs.argmax(-1)).all() and np.allclose(q.sum(-1), 1)
    probs = np.array([[0.4, 0.6, 0, 0, 0], [0.6, 0.4, 0, 0, 0], [0.05, 0.9, 0.05, 0, 0], [0.2, 0.8, 0, 0, 0]], np.float32)
    votes = np.array([[23, 0, 0, 0, 0], [0, 23, 0, 0, 0], [12, 11, 0, 0, 0], [17, 6, 0, 0, 0]], np.uint8)
    assert tempered_bayes(probs, votes)[0].tolist() == [0, 1, 1, 0], "removes tongue, adds tongue, a split vote follows the network"
    assert tempered_bayes(probs[3:], votes[3:], temperature=1)[0].tolist() == [1], "the last voxel turns on the temperature"


def _turned():
    """A tongue as 23 atlases have it, their votes (2 of them reach up into the palate), and a network with that tongue
    upside down and the palate called genioglossus."""
    lab = np.zeros((20, 20, 24), np.uint8)
    lab[4:16, 3:17, 4:16] = 1
    lab[4:16, 3:17, 13:16] = 2
    lab[4:7, 5:15, 5:9] = lab[13:16, 5:15, 5:9] = 3
    lab[7:13, 8:17, 4:9] = 4
    net = lab.copy()
    net[:, :, 4:16] = lab[:, :, 15:3:-1]
    votes = 23 * (lab[..., None] == np.arange(5)).astype(np.uint8)
    palate = (slice(6, 14), slice(6, 14), slice(16, 19))
    net[palate], votes[palate] = 4, [21, 0, 2, 0, 0]
    return lab, net, votes, np.where(net > 0, 0.999, 0.001).astype(np.float32)


def test_a_turned_network_gets_its_muscles_from_the_atlases():
    lab, net, votes, prob = _turned()
    assert degrees_apart(net, votes, np.eye(4)) > 90 and degrees_apart(lab, votes, np.eye(4)) == 0
    assert np.isnan(degrees_apart(np.where(net == 4, 1, net), votes, np.eye(4))), "no genioglossus, no angle"
    labels, q = atlas_muscles(net, prob, votes, np.eye(4))
    assert ((labels == lab) | (net > 0) & (lab == 0)).all(), "the atlases' muscles in the network's tongue"
    assert np.allclose(q.sum(-1), 1) and ((1 - q[..., 0] > 0.5) == (lab > 0)).all(), "the palate has a label but no probability"
    down = [a[:, :, ::-1] for a in (net, prob, votes)]
    assert np.allclose(atlas_muscles(*down, np.diag([1, 1, -1, 1]))[1][:, :, ::-1], q), "stored top to bottom"
    prob[4, 3:17, 4:16] = 0.3
    votes[4, 3:17, 4:16] = [20, 3, 0, 0, 0]
    net[4] = 0
    assert not atlas_muscles(net, prob, votes, np.eye(4))[0][4].any(), "where neither is sure of tongue, background"


def test_a_finished_run_with_a_turned_network_is_renamed(tmp_path):
    lab, net, votes, prob = _turned()
    sd, keep = tmp_path / "details/sst", tmp_path / "details/pre_qa"
    save = lambda a, name: nib.save(nib.Nifti1Image(a, np.eye(4)), str(sd / name))
    read = lambda name: np.asanyarray(nib.load(sd / name).dataobj)
    rename_turned(tmp_path)
    assert not list(tmp_path.iterdir()), "a run without votes is left alone"
    (sd / "network").mkdir(parents=True)
    for raw, turned in ((lab, False), (net, True)):
        for a, name in ((raw, "sst_seg"), (net, "sst_seg_refined"), (prob, "sst_seg_tongue_prob"), (prob, "network/sst_seg_tongue_prob"), (votes, "atlas_votes")):
            save(a, f"{name}.nii.gz")
        (sd / "prior_refine.json").write_text(json.dumps({"temperature": 1.5, "atlas_failed": False}))
        for _ in range(2):
            rename_turned(tmp_path)
            assert (read("sst_seg_refined.nii.gz")[lab > 0] == (lab if turned else net)[lab > 0]).all()
            assert ((read("sst_seg_tongue_prob.nii.gz") >= 0.99) == ((lab if turned else net) > 0)).all()
            r = json.loads((sd / "prior_refine.json").read_text())
            assert r["muscles_from_atlases"] is turned and (r["network_turned_degrees"] > 25) is turned
            assert keep.exists() is turned
        assert not (sd / "sst_seg_atlas_probs.nii.gz").exists()
    assert sorted(p.name for p in keep.iterdir()) == ["sst_seg_refined.nii.gz", "sst_seg_tongue_prob.nii.gz"]
    assert (read(keep / "sst_seg_refined.nii.gz") == net).all() and (read(keep / "sst_seg_tongue_prob.nii.gz") == prob).all(), "as they were the first time"


STUB_REG = """#!{py}
import re, sys
a = sys.argv
if not re.fullmatch(r".*/fov\\.nii\\.gz,.*/mask\\.nii\\.gz", a[a.index("-x") + 1]):
    sys.exit("masks: " + a[a.index("-x") + 1])
if a[a.index("-m") + 1].split("/")[-1].startswith("broken"):
    sys.exit("registration failed")
pre = a[a.index("-o") + 1]
open(pre + "0GenericAffine.mat", "w").write(a[a.index("-i") + 1] + " " + a[a.index("-m") + 1].split("/")[-1])
open(pre + "1Warp.nii.gz", "w").write("")
"""
STUB_APPLY = """#!{py}
import re, sys, numpy as np, nibabel as nib
a = sys.argv
lab = nib.load(a[a.index("-i") + 1])
how = open(next(x for x in a if x.endswith("0GenericAffine.mat"))).read()
name = how.split()[-1]
from_net = re.match(r"\\[[^,]*/net_tongue\\.nii\\.gz,[^,]*/tongue\\.nii\\.gz,1\\] ", how)
lands = name.startswith("good") or (name.startswith("late") and bool(from_net))
nib.save(nib.Nifti1Image(np.roll(np.asanyarray(lab.dataobj), 0 if lands else 8, 0), lab.affine), a[a.index("-o") + 1])
"""


def test_atlases_that_miss_are_retried_from_the_network_tongue_and_dropped_if_they_still_miss(tmp_path, monkeypatch):
    from lats.nodes.prior import _atlas_step
    bin_dir, adir, out = tmp_path / "bin", tmp_path / "atlases", tmp_path / "sst"
    for d in (bin_dir, adir, out):
        d.mkdir()
    for name, text in (("antsRegistrationSyN.sh", STUB_REG), ("antsApplyTransforms", STUB_APPLY)):
        (bin_dir / name).write_text(text.format(py=sys.executable))
        (bin_dir / name).chmod(0o755)
    monkeypatch.setenv("PATH", f"{bin_dir}:{__import__('os').environ['PATH']}")
    lab = np.zeros((20, 20, 20), np.uint8)
    lab[5:15, 5:15, 5:15] = np.random.default_rng(1).integers(1, 5, (10, 10, 10))
    probs = np.full(lab.shape + (5,), 0.06, np.float32)
    np.put_along_axis(probs, lab[..., None].astype(int), 0.76, -1)
    probs[5:8, 5:8, 5:8] = 0.2
    assert (probs.argmax(-1) != lab).any(), "where the network is unsure, only the votes give the labels"
    save = lambda a, p: nib.save(nib.Nifti1Image(a, np.eye(4)), str(p))
    save(lab, tmp_path / "net.nii.gz")
    save(probs, tmp_path / "probs.nii.gz")
    save(np.random.default_rng(2).uniform(1, 2, lab.shape).astype(np.float32), tmp_path / "sst.nii.gz")
    for s in ("good", "late", "lost", "broken"):
        save(np.ones(lab.shape, np.float32), adir / f"{s}_T1w.nii.gz")
        save(lab, adir / f"{s}_labels.nii.gz")
    raw = lab.copy()
    raw[0:2, 0:2, 0:2] = 3
    save(raw, tmp_path / "raw.nii.gz")
    args = (str(tmp_path / "sst.nii.gz"), str(tmp_path / "raw.nii.gz"), str(tmp_path / "net.nii.gz"))
    with pytest.raises(ValueError, match="probabilities"):
        _atlas_step(*args, "", str(adir), str(out))
    save(np.zeros_like(lab), tmp_path / "none.nii.gz")
    with pytest.raises(ValueError, match="no tongue"):
        _atlas_step(*args[:2], str(tmp_path / "none.nii.gz"), str(tmp_path / "probs.nii.gz"), str(adir), str(out))
    seg, q, report = _atlas_step(*args, str(tmp_path / "probs.nii.gz"), str(adir), str(out))
    r = json.loads(open(report).read())
    assert r["atlases_kept"] == 2 and r["atlases_retried"] == ["broken", "late", "lost"] and r["atlases_dropped"] == ["broken", "lost"]
    assert r["atlas_failed"] is False
    by = {a["id"]: a for a in r["atlases"]}
    assert by["good"]["dice_first"] == 1.0 and "dice_retry" not in by["good"]
    assert by["late"]["dice_first"] < 0.5 <= by["late"]["dice_retry"] == 1.0 and by["lost"]["dice_retry"] < 0.5
    assert "error_first" in by["broken"] and "error_retry" in by["broken"] and not by["broken"]["kept"], "a failed registration leaves the atlas out"
    votes = np.asanyarray(nib.load(str(out / "atlas_votes.nii.gz")).dataobj)
    assert (votes.sum(-1) == 2).all() and (np.take_along_axis(votes, lab[..., None].astype(int), -1)[..., 0] == 2).all()
    assert (np.asanyarray(nib.load(seg).dataobj) == lab).all() and np.allclose(nib.load(q).get_fdata().sum(-1), 1, atol=1e-5)
    assert not list(out.glob("atlas_work_*")), "registration files removed"
    for s in ("late", "good"):
        (adir / f"{s}_T1w.nii.gz").rename(adir / f"lost{s}_T1w.nii.gz")
        (adir / f"{s}_labels.nii.gz").rename(adir / f"lost{s}_labels.nii.gz")
    save(np.ones(lab.shape, np.float32), adir / "good_T1w.nii.gz")
    save(lab, adir / "good_labels.nii.gz")
    seg, q, report = _atlas_step(*args, str(tmp_path / "probs.nii.gz"), str(adir), str(out))
    r = json.loads(open(report).read())
    assert r["atlases_kept"] == 1 and len(r["atlases"]) == 5 and r["atlas_failed"] is True and not r["muscles_from_atlases"]
    assert (np.asanyarray(nib.load(seg).dataobj) == raw).all(), "too few atlases: the network's own labels pass through"
    assert np.allclose(nib.load(q).get_fdata(), probs / probs.sum(-1, keepdims=True), atol=1e-6)


def test_the_atlas_step_names_the_muscles_of_a_turned_network(tmp_path, monkeypatch):
    from lats.nodes.prior import _atlas_step
    lab, net, _, _ = _turned()
    net = np.where(lab > 0, net, 0).astype(np.uint8)
    bin_dir, adir, out = tmp_path / "bin", tmp_path / "atlases", tmp_path / "sst"
    for d in (bin_dir, adir, out):
        d.mkdir()
    for name, text in (("antsRegistrationSyN.sh", STUB_REG), ("antsApplyTransforms", STUB_APPLY)):
        (bin_dir / name).write_text(text.format(py=sys.executable))
        (bin_dir / name).chmod(0o755)
    monkeypatch.setenv("PATH", f"{bin_dir}:{__import__('os').environ['PATH']}")
    save = lambda a, p: nib.save(nib.Nifti1Image(a, np.eye(4)), str(p))
    save(net, tmp_path / "net.nii.gz")
    save(np.where(net[..., None] == np.arange(5), 0.996, 0.001).astype(np.float32), tmp_path / "probs.nii.gz")
    save(np.random.default_rng(2).uniform(1, 2, lab.shape).astype(np.float32), tmp_path / "sst.nii.gz")
    save(np.ones(lab.shape, np.float32), adir / "good_T1w.nii.gz")
    save(lab, adir / "good_labels.nii.gz")
    seg, q, report = _atlas_step(str(tmp_path / "sst.nii.gz"), str(tmp_path / "net.nii.gz"), str(tmp_path / "net.nii.gz"),
                                 str(tmp_path / "probs.nii.gz"), str(adir), str(out))
    r = json.loads(open(report).read())
    assert r["muscles_from_atlases"] is True and r["network_turned_degrees"] > 90
    assert (np.asanyarray(nib.load(seg).dataobj) == lab).all() and np.allclose(nib.load(q).get_fdata().sum(-1), 1, atol=1e-5)


def test_retried_and_dropped_atlases_are_flagged(tmp_path):
    from lats.config import LatsConfig, Timepoint
    from lats.flags import write_flags
    cfg = LatsConfig(output_prefix=tmp_path / "out", prior_refine=True, timepoints=[Timepoint(index=0, image=tmp_path / "a.nii.gz")])
    (cfg.output_prefix / "details" / "sst").mkdir(parents=True)
    (cfg.output_prefix / "details" / "sst" / "prior_refine.json").write_text(json.dumps(
        {"atlas_failed": True, "atlases_kept": 11,
         "atlases_retried": ["a", "b"], "atlases_dropped": ["b"], "muscles_from_atlases": True}))
    assert {"atlas_failed", "atlas_retried", "atlas_dropped", "network_turned"} <= set(write_flags(cfg)["flags"])
    (cfg.output_prefix / "details" / "sst" / "prior_refine.json").write_text(json.dumps(
        {"atlases_kept": 23, "atlases_retried": [], "atlases_dropped": []}))
    assert not {"atlas_failed", "atlas_retried", "atlas_dropped", "network_turned"} & set(write_flags(cfg)["flags"])


def test_the_atlas_step_checks(tmp_path):
    from lats.config import LatsConfig
    from lats.deps import check_dependencies
    (tmp_path / "old").mkdir()
    (tmp_path / "old" / "atlas_prob_1.nii.gz").write_bytes(b"x")
    (tmp_path / "old" / "._x_T1w.nii.gz").write_bytes(b"x")
    (tmp_path / "old" / "._x_labels.nii.gz").write_bytes(b"x")
    cfg = lambda **k: LatsConfig(output_prefix=tmp_path / "out", timepoints=[], runtime="native", pipeline=tmp_path / "p.py", prior_refine=True, **k)
    problems = check_dependencies(cfg(modality="T2w", atlas_dir=tmp_path / "old"))
    assert any("needs T1w" in p for p in problems) and any("no atlases" in p for p in problems)
    assert any("needs --atlas-dir" in p for p in check_dependencies(cfg()))


def test_a_real_registration_puts_the_atlas_labels_on_the_template(tmp_path, ants, monkeypatch):
    from scipy import ndimage

    from lats.nodes.prior import _atlas_step
    monkeypatch.setenv("LATS_ATLAS_THREADS", "1")
    x, y, z = np.mgrid[:28, :28, :28]
    lab = np.zeros((28, 28, 28), np.uint8)
    lab[((x - 14) / 7.0) ** 2 + ((y - 13) / 9.0) ** 2 + ((z - 14) / 6.0) ** 2 < 1] = 1
    lab[(lab == 1) & (z > 16)] = 2
    img = ndimage.gaussian_filter(np.where(lab == 1, 3.0, np.where(lab == 2, 2.0, 0.5)) + (x % 7 == 0) * 0.3, 1).astype(np.float32) + 0.1
    sst_aff = np.diag([1.0, 1.0, 1.0, 1.0])
    atlas_aff = sst_aff.copy()
    atlas_aff[:3, 3] = [-4.0, 3.0, -2.0]
    shift = (4, -3, 2)
    save = lambda a, aff, p: nib.save(nib.Nifti1Image(a, aff), str(p))
    (tmp_path / "atlases").mkdir()
    save(img, sst_aff, tmp_path / "sst.nii.gz")
    save(lab, sst_aff, tmp_path / "net.nii.gz")
    save(np.roll(img, shift, (0, 1, 2)), atlas_aff, tmp_path / "atlases" / "a_T1w.nii.gz")
    save(np.roll(lab, shift, (0, 1, 2)), atlas_aff, tmp_path / "atlases" / "a_labels.nii.gz")
    probs = np.stack([lab == k for k in range(5)], -1).astype(np.float32) * 0.9 + 0.02
    save(probs, sst_aff, tmp_path / "probs.nii.gz")
    (tmp_path / "sst").mkdir()
    seg, _, report = _atlas_step(str(tmp_path / "sst.nii.gz"), str(tmp_path / "net.nii.gz"), str(tmp_path / "net.nii.gz"),
                                 str(tmp_path / "probs.nii.gz"), str(tmp_path / "atlases"), str(tmp_path / "sst"))
    r = json.loads(open(report).read())
    votes = np.asanyarray(nib.load(str(tmp_path / "sst" / "atlas_votes.nii.gz")).dataobj)
    assert r["atlases"][0]["dice_first"] > 0.9, r
    assert votes.shape == lab.shape + (5,) and (votes[..., 1:].argmax(-1)[lab > 0] + 1 == lab[lab > 0]).mean() > 0.9
