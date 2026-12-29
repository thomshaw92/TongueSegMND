"""Atlas step: the OSF manual tongues registered to the SST and combined with the network (``lats.utils.prior``)."""
from __future__ import annotations

from pathlib import Path

from nipype.interfaces.utility import Function
from nipype.pipeline import engine as pe

from ..config import LatsConfig
from ..utils.paths import pre_qa_dir, replace_file, replace_text, sst_dir


def atlas_ids(atlas_dir) -> list[str]:
    return sorted(p.name[:-len("_T1w.nii.gz")] for p in Path(atlas_dir).glob("*_T1w.nii.gz")
                  if not p.name.startswith("._") and (p.parent / p.name.replace("_T1w.", "_labels.")).is_file())


def rename_turned(out: Path) -> None:
    """The atlas step's rule for a network with the muscles turned round, on a finished run: rewrites the step's labels,
    probabilities and report from the atlas votes and the network tongue probability the run keeps. The first time, the
    labels and probabilities it replaces are copied to pre_qa/."""
    import json
    import shutil
    import sys

    import nibabel as nib
    import numpy as np

    from ..utils.prior import TURNED, atlas_muscles, degrees_apart

    sd, keep = sst_dir(out), pre_qa_dir(out)
    report, saved, prob = sd / "prior_refine.json", sd / "atlas_votes.nii.gz", sd / "network" / "sst_seg_tongue_prob.nii.gz"
    missing = [p.name for p in (report, saved, prob) if not p.is_file()]
    if missing:
        print(f"note: {', '.join(missing)} not in {sd}; the network's muscles are not checked against the atlases", file=sys.stderr)
        return
    info, seg = json.loads(report.read_text()), nib.load(sd / "sst_seg.nii.gz")
    raw, votes = np.asanyarray(seg.dataobj), np.asanyarray(nib.load(saved).dataobj)
    apart = degrees_apart(np.rint(raw), votes, seg.affine)
    turned = not info.get("atlas_failed") and apart > TURNED
    if turned:
        labels, q = atlas_muscles(raw, np.asanyarray(nib.load(prob).dataobj), votes, seg.affine, info["temperature"])
        for name, data in (("sst_seg_refined", labels.astype(np.uint8)), ("sst_seg_tongue_prob", 1 - q[..., 0]), ("sst_seg_atlas_probs", q)):
            if (path := sd / f"{name}.nii.gz").is_file():
                if not (keep / path.name).is_file():
                    keep.mkdir(exist_ok=True)
                    replace_file(keep / path.name, lambda tmp: shutil.copyfile(path, tmp))
                replace_file(path, lambda tmp: nib.save(nib.Nifti1Image(data, seg.affine), tmp))
    replace_text(report, json.dumps({**info, "network_turned_degrees": None if np.isnan(apart) else round(apart, 1),
                                     "muscles_from_atlases": turned}, indent=2) + "\n")


def _atlas_step(sst: str, dl_seg: str, net_seg: str, dl_probs: str, atlas_dir: str, output_dir: str,
                temperature: float = 1.5, min_dice: float = 0.5) -> tuple[str, str, str]:
    """Registers every atlas to the SST from an identity start. An atlas whose tongue overlaps the network tongue
    (net_seg) at Dice below min_dice is registered again from the network tongue's centre, and left out if still below.
    The kept atlases' labels are votes for tempered Bayes; where the network has the muscles turned round, the atlases
    alone name the muscles (atlas_muscles). If fewer than half the atlases are kept, the network's own labels and
    probabilities (dl_seg, dl_probs) pass through and the run is marked atlas_failed.
    Returns (refined_seg, refined_probs, report_json)."""
    import json
    import os
    import shutil
    import subprocess
    import tempfile
    from concurrent.futures import ThreadPoolExecutor
    from pathlib import Path as _P

    import nibabel as nib
    import numpy as np
    from scipy import ndimage

    from lats.nodes.prior import atlas_ids
    from lats.utils.prior import TURNED, atlas_muscles, degrees_apart, tempered_bayes

    if not dl_probs:
        raise ValueError("--prior-refine needs the segmenter's probabilities (sst_seg_probs.nii.gz)")
    od, adir = _P(output_dir), _P(atlas_dir)
    ref, seg = nib.load(sst), nib.load(net_seg)
    img = np.asanyarray(ref.dataobj).astype(np.float32)
    net = np.rint(np.asanyarray(seg.dataobj)) > 0
    if not net.any():
        raise ValueError(f"atlas step: no tongue in {net_seg}, so there is nothing to check the atlases against")
    probs = np.asanyarray(nib.load(dl_probs).dataobj).astype(np.float32)
    if probs.shape != net.shape + (5,) or img.shape != net.shape:
        raise ValueError(f"atlas step: probabilities {probs.shape}, labels {net.shape} and template {img.shape} do not match")
    ids = atlas_ids(adir)
    if not ids:
        raise ValueError(f"atlas step: no <id>_T1w.nii.gz with <id>_labels.nii.gz in {adir}")
    env = {**os.environ, "ANTS_RANDOM_SEED": "1", "ITK_GLOBAL_DEFAULT_NUMBER_OF_THREADS": "1"}

    def run(cmd):
        cmd = [str(c) for c in cmd]
        p = subprocess.run(cmd, capture_output=True, text=True, env=env)
        if p.returncode:
            tail = "\n".join((p.stderr or "").splitlines()[-30:]) or "<empty>"
            raise RuntimeError(f"{cmd[0]} failed (exit {p.returncode})\n  cmd={' '.join(cmd)}\n--- stderr ---\n{tail}")

    def save(arr, path, like):
        nib.save(nib.Nifti1Image(arr.astype(np.uint8), like.affine), str(path))

    def dice(a, b):
        return float(2 * (a & b).sum() / max(a.sum() + b.sum(), 1))

    for stale in od.glob("atlas_work_*"):
        shutil.rmtree(stale, ignore_errors=True)
    with tempfile.TemporaryDirectory(dir=od, prefix="atlas_work_") as tmp:
        t = _P(tmp)
        fov = ndimage.binary_erosion(ndimage.binary_fill_holes(img > np.percentile(img[img > 0], 1)), iterations=3)
        save(fov, t / "fov.nii.gz", ref)
        save(net, t / "net_tongue.nii.gz", ref)
        (t / "identity.txt").write_text("#Insight Transform File V1.0\n#Transform 0\nTransform: TranslationTransform_double_3_3\n"
                                        "Parameters: 0 0 0\nFixedParameters:\n")

        def one(s):
            w = t / s
            w.mkdir()
            a_img, a_lab = nib.load(adir / f"{s}_T1w.nii.gz"), nib.load(adir / f"{s}_labels.nii.gz")
            save(ndimage.binary_erosion(np.asanyarray(a_img.dataobj) > 0, iterations=2), w / "mask.nii.gz", a_img)
            save(np.rint(np.asanyarray(a_lab.dataobj)) > 0, w / "tongue.nii.gz", a_lab)
            rec, lab, d = {"id": s}, None, 0.0
            for attempt, init in (("first", t / "identity.txt"), ("retry", f"[{t / 'net_tongue.nii.gz'},{w / 'tongue.nii.gz'},1]")):
                try:
                    run(["antsRegistrationSyN.sh", "-d", "3", "-f", sst, "-m", adir / f"{s}_T1w.nii.gz", "-o", w / f"{attempt}_",
                         "-t", "s", "-i", init, "-x", f"{t / 'fov.nii.gz'},{w / 'mask.nii.gz'}", "-n", "1"])
                    run(["antsApplyTransforms", "-d", "3", "-i", adir / f"{s}_labels.nii.gz", "-r", sst, "-o", w / f"{attempt}.nii.gz",
                         "-n", "GenericLabel", "-t", w / f"{attempt}_1Warp.nii.gz", "-t", w / f"{attempt}_0GenericAffine.mat"])
                except RuntimeError as e:
                    rec[f"error_{attempt}"], d = str(e).splitlines()[0], 0.0
                    continue
                lab = np.rint(np.asanyarray(nib.load(w / f"{attempt}.nii.gz").dataobj)).astype(np.uint8)
                d = dice(lab > 0, net)
                rec[f"dice_{attempt}"] = round(d, 4)
                if d >= min_dice:
                    break
            rec["kept"] = d >= min_dice
            shutil.rmtree(w)
            return rec, lab if rec["kept"] else None

        cpus = len(os.sched_getaffinity(0)) if hasattr(os, "sched_getaffinity") else os.cpu_count() or 1
        cap = os.environ.get("LATS_ATLAS_THREADS", "")
        cpus = min(cpus, int(cap)) if cap.isdigit() and int(cap) > 0 else cpus
        ex = ThreadPoolExecutor(min(len(ids), cpus))
        try:
            results = list(ex.map(one, ids))
        finally:
            ex.shutdown(cancel_futures=True)

    votes = np.zeros(net.shape + (5,), np.uint8)
    for _, lab in results:
        if lab is not None:
            votes += lab[..., None] == np.arange(5, dtype=np.uint8)
    kept = sum(lab is not None for _, lab in results)
    failed = kept < (len(ids) + 1) // 2
    labels = np.rint(np.asanyarray(nib.load(dl_seg).dataobj)).astype(np.uint8)
    q = np.clip(probs, 0, None) / np.maximum(np.clip(probs, 0, None).sum(-1, keepdims=True), 1e-9)
    apart = degrees_apart(labels, votes, ref.affine)
    turned = not failed and apart > TURNED
    if turned:
        labels, q = atlas_muscles(labels, 1 - q[..., 0], votes, ref.affine, temperature)
    elif not failed:
        labels, q = tempered_bayes(probs, votes, temperature)
    hdr = seg.header.copy()
    hdr.set_data_dtype(np.uint8)
    out, out_probs, report = od / "sst_seg_refined.nii.gz", od / "sst_seg_atlas_probs.nii.gz", od / "prior_refine.json"
    nib.save(nib.Nifti1Image(labels.astype(np.uint8), seg.affine, hdr), str(out))
    nib.save(nib.Nifti1Image(q.astype(np.float32), ref.affine), str(out_probs))
    nib.save(nib.Nifti1Image(votes, ref.affine), str(od / "atlas_votes.nii.gz"))
    recs = [r for r, _ in results]
    info = {"method": "tempered Bayes", "temperature": temperature, "min_dice": min_dice,
            "atlas_failed": failed, "atlases_kept": kept,
            "network_turned_degrees": None if np.isnan(apart) else round(apart, 1), "muscles_from_atlases": turned,
            "atlases_retried": [r["id"] for r in recs if "dice_retry" in r or "error_retry" in r],
            "atlases_dropped": [r["id"] for r in recs if not r["kept"]],
            "atlases": recs}
    report.write_text(json.dumps(info, indent=2) + "\n")
    return str(out), str(out_probs), str(report)


def build_atlas_step(config: LatsConfig) -> pe.Node:
    node = pe.Node(Function(input_names=["sst", "dl_seg", "net_seg", "dl_probs", "atlas_dir", "output_dir"],
                            output_names=["refined_seg", "refined_probs", "report_json"], function=_atlas_step),
                   name="atlas_step", n_procs=config.n_procs)
    node.inputs.atlas_dir = str(config.atlas_dir)
    node.inputs.output_dir = str(sst_dir(config.output_prefix))
    return node
