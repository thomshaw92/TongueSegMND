"""Per-session position and image quality of a finished run, written to details/stats/sessions.csv.

head_*: the session's head-level registration (native to the segmenter's template) against the mean of the person's
sessions. tongue_*: the template-to-session affine, and warp_*: the template-to-session warp inside the template
tongue; the template is the mean of the sessions. tongue_scale and warp_* are part of the measured volume change.
Image quality is measured in the session's own image around its final labels."""
from __future__ import annotations

import csv
import json
from pathlib import Path

import nibabel as nib
import numpy as np
from scipy import ndimage as ndi

from .utils.geometry import ants_affine_ras
from .utils.labels import TONGUE_LABELS
from .utils.paths import (flags_path, intermediate_dir, jacobian_dir, labels_dir, manifest_path, qa_applied_path, reg_dir,
                          replace_file, sst_dir, stats_dir, work_zip)

FIELDS = (["timepoint", "head_scale", "head_rotation_deg", "head_shift_mm", "tongue_scale", "tongue_rotation_deg",
           "tongue_tilt_up_deg", "tongue_tilt_right_deg", "tongue_turn_left_deg", "tongue_shift_mm",
           "tongue_shift_right_mm", "tongue_shift_front_mm", "tongue_shift_up_mm", "warp_mean_mm", "warp_p95_mm",
           "warp_volume_ratio", "cnr", "edge_sharpness"]
          + [f"cv_{n.replace(' ', '_')}" for n in TONGUE_LABELS.values()] + ["tongue_in_scan"])


POSITION_LIMITS = {"tongue_shift_mm": 5.0, "tongue_rotation_deg": 2.25, "warp_mean_mm": 2.0}


def position_flags(rows: list[dict]) -> list[str]:
    """position_tpNN for each session of a multi-session run beyond any position limit."""
    over = lambda r: any(r.get(k) not in (None, "") and float(r[k]) > v for k, v in POSITION_LIMITS.items())
    return [f"position_tp{int(r['timepoint']):02d}" for r in rows if over(r)] if len(rows) > 1 else []


def final_labels(out: Path) -> Path:
    """The run's final template labels: after a re-apply the QA labels it kept, otherwise the last step that ran."""
    kept = sst_dir(out) / "qa_labels.nii.gz"
    qa = json.loads(qa_applied_path(out).read_text()).get("qa_labels") if qa_applied_path(out).is_file() else None
    if qa:
        return kept if kept.is_file() else Path(qa)
    run = json.loads(manifest_path(out).read_text())
    name = "sst_seg_autofix" if run.get("autofix", True) else "sst_seg_refined" if run.get("prior_refine") else "sst_seg"
    return sst_dir(out) / f"{name}.nii.gz"


def _rotation(m):
    u, _, vt = np.linalg.svd(m[:3, :3])
    return u @ vt


def _angle(r):
    return float(np.degrees(np.arccos(np.clip((np.trace(r) - 1) / 2, -1, 1))))


def _robust(v):
    med = float(np.median(v))
    return med, 1.4826 * float(np.median(np.abs(v - med)))


def image_quality(image, labels) -> dict:
    """cnr: median absolute difference between the tissue 1.5 to 4 mm around the tongue, smoothed by 1 mm, and the
    tongue's median intensity, over the tongue interior's robust SD. edge_sharpness (1/mm): median intensity gradient
    on the tongue boundary over that difference. cv_<muscle>: robust coefficient of variation inside each muscle."""
    img, lab_img = nib.load(str(image)), nib.load(str(labels))
    lab = np.rint(np.asanyarray(lab_img.dataobj)).astype(np.int16)
    if img.shape[:3] != lab.shape or not lab.any():
        return {}
    zooms = np.array(img.header.get_zooms()[:3], float)
    lo = np.maximum(np.argwhere(lab > 0).min(0) - np.ceil(6 / zooms).astype(int), 0)
    hi = np.argwhere(lab > 0).max(0) + np.ceil(6 / zooms).astype(int) + 1
    box = tuple(slice(a, b) for a, b in zip(lo, hi))
    data = np.asanyarray(img.dataobj)[(*box, *([0] * (img.ndim - 3)))].astype(np.float32)
    lab = lab[box]
    tongue = lab > 0
    inside, outside = ndi.distance_transform_edt(tongue, zooms), ndi.distance_transform_edt(~tongue, zooms)
    med_in, sd_in = _robust(data[inside >= 2])
    smooth = ndi.gaussian_filter(data, 1 / zooms)
    step = float(np.median(np.abs(smooth[(outside >= 1.5) & (outside <= 4)] - med_in)))
    grad = np.sqrt(sum(g ** 2 for g in np.gradient(data, *zooms)))
    edge = (tongue & ndi.binary_dilation(~tongue)) | (~tongue & ndi.binary_dilation(tongue))
    out = {"cnr": step / sd_in if sd_in else None,
           "edge_sharpness": float(np.median(grad[edge])) / step if step else None}
    for k, name in TONGUE_LABELS.items():
        core = ndi.binary_erosion(lab == k)
        med, sd = _robust(data[core]) if core.any() else (0.0, 0.0)
        out[f"cv_{name.replace(' ', '_')}"] = sd / med if med else None
    return out


def session_metrics(out: Path) -> list[dict]:
    out = Path(out)
    if work_zip(out).is_file() and not reg_dir(out).is_dir():
        raise ValueError(f"{out}: the registrations are in work.zip; unzip it into details/ first")
    tps = json.loads(manifest_path(out).read_text())["timepoints"]
    heads = [ants_affine_ras(str(intermediate_dir(out) / "prep_crop" / f"tp{i:02d}" / "native2template_0GenericAffine.mat"))
             for i in range(len(tps))]
    sst = nib.load(str(final_labels(out)))
    tongue = np.rint(np.asanyarray(sst.dataobj)) > 0
    centre = np.append(sst.affine[:3, :3] @ np.argwhere(tongue).mean(0) + sst.affine[:3, 3], 1)
    mean_head = np.mean(heads, axis=0)
    native = np.array([h @ centre for h in heads])[:, :3]
    dets = np.array([abs(np.linalg.det(h[:3, :3])) for h in heads])
    flags = json.loads(flags_path(out).read_text()).get("values", {}) if flags_path(out).is_file() else {}
    rows = []
    for i, tp in enumerate(tps):
        tag = f"tp{i:02d}"
        r = {"timepoint": i, "head_scale": dets[i] / np.exp(np.log(dets).mean()),
             "head_rotation_deg": _angle(_rotation(heads[i]) @ _rotation(mean_head).T),
             "head_shift_mm": float(np.linalg.norm(native[i] - native.mean(0))),
             "tongue_in_scan": flags.get(f"tongue_in_scan_{tag}")}
        affine = reg_dir(out) / f"{tag}_0GenericAffine.mat"
        if affine.is_file():
            a = ants_affine_ras(str(affine))
            rot, shift = _rotation(a), (a @ centre)[:3] - centre[:3]
            r |= {"tongue_scale": abs(np.linalg.det(a[:3, :3])), "tongue_rotation_deg": _angle(rot),
                  "tongue_tilt_up_deg": float(np.degrees(np.arctan2(rot[2, 1], rot[2, 2]))),
                  "tongue_tilt_right_deg": float(np.degrees(-np.arcsin(np.clip(rot[2, 0], -1, 1)))),
                  "tongue_turn_left_deg": float(np.degrees(np.arctan2(rot[1, 0], rot[0, 0]))),
                  "tongue_shift_mm": float(np.linalg.norm(shift)), "tongue_shift_right_mm": float(shift[0]),
                  "tongue_shift_front_mm": float(shift[1]), "tongue_shift_up_mm": float(shift[2])}
            warp = reg_dir(out) / f"{tag}_1Warp.nii.gz"
            if warp.is_file():
                field = np.asanyarray(nib.load(str(warp)).dataobj)
                if field.shape[:3] != tongue.shape:
                    raise ValueError(f"{warp} is not on the template grid")
                u = np.linalg.norm(field.reshape(*tongue.shape, 3)[tongue], axis=1)
                r |= {"warp_mean_mm": float(u.mean()), "warp_p95_mm": float(np.percentile(u, 95))}
            jac = jacobian_dir(out) / f"{tag}_jacobian.nii.gz"
            if jac.is_file():
                r["warp_volume_ratio"] = float(np.asanyarray(nib.load(str(jac)).dataobj)[tongue].mean()) / r["tongue_scale"]
        if Path(tp["image"]).is_file() and (labels_dir(out) / f"{tag}.nii.gz").is_file():
            r |= image_quality(tp["image"], labels_dir(out) / f"{tag}.nii.gz")
        rows.append(r)
    return rows


def write_session_metrics(out: Path) -> Path:
    path, rows = stats_dir(Path(out)) / "sessions.csv", session_metrics(out)   # measured first: the table is whole or not there
    path.parent.mkdir(parents=True, exist_ok=True)

    def write(tmp):
        with open(tmp, "w", newline="") as f:
            w = csv.DictWriter(f, fieldnames=FIELDS)
            w.writeheader()
            for r in rows:
                w.writerow({k: ("" if r.get(k) is None else round(r[k], 4) if isinstance(r[k], float) else r[k]) for k in FIELDS})

    replace_file(path, write)
    return path
