"""Re-apply corrected template labels to a finished LATS run, reusing its template and registrations."""
from __future__ import annotations

import hashlib
import json
import re
import shutil
import sys
from pathlib import Path

import nibabel as nib
import numpy as np
from nipype.interfaces.utility import IdentityInterface
from nipype.pipeline import engine as pe

from .config import LatsConfig
from .utils.paths import (intermediate_dir, jacobian_dir, labels_dir, lateral_labels_dir, manifest_path, nipype_base_dir,
                          pre_qa_dir, qa_applied_path, qc_dir, reg_dir, replace_file, replace_text, shape_dir, sst_dir, stats_dir)

DERIVED = (stats_dir, labels_dir, lateral_labels_dir, jacobian_dir, shape_dir, qc_dir,
           lambda out: sst_dir(out) / "midline.json", lambda out: sst_dir(out) / "sst_seg_lateralised.nii.gz",
           lambda out: intermediate_dir(out) / "labels_mapped", lambda out: intermediate_dir(out) / "labels_lateral_mapped",
           manifest_path)                      # last: pre_qa/lats_run.json marks the original outputs as fully moved
BANDS = re.compile(r"bands_(ap|si)(\d+)\.csv")


def reuse_files(config: LatsConfig) -> dict:
    out, n, reg = config.output_prefix, config.n_timepoints, reg_dir(config.output_prefix)
    nonlinear = config.reg_transform not in ("t", "r", "a")
    return {
        "template": sst_dir(out) / "T_template0.nii.gz",
        "affine": [reg / f"tp{i:02d}_0GenericAffine.mat" for i in range(n)],
        "warp": [reg / f"tp{i:02d}_1Warp.nii.gz" if nonlinear else "" for i in range(n)],
        "inverse_warp": [reg / f"tp{i:02d}_1InverseWarp.nii.gz" if nonlinear else "" for i in range(n)],
        "native_affine": [intermediate_dir(out) / "prep_crop" / f"tp{i:02d}" / "native2template_0GenericAffine.mat"
                          for i in range(n)],
    }


def qa_sidecar(config: LatsConfig) -> Path:
    return config.qa_labels.with_name(config.qa_labels.name.replace(".nii.gz", "").replace(".nii", "") + ".json")


def qa_midline(config: LatsConfig) -> str:
    side = qa_sidecar(config)
    if not side.is_file():
        return ""
    m = json.loads(side.read_text()).get("midline") or {}
    return str(side) if m.get("point_mm") and m.get("normal") else ""


def _sha256(p: Path) -> str:
    return hashlib.sha256(p.read_bytes()).hexdigest()


def qa_hashes(config: LatsConfig) -> dict:
    side = qa_sidecar(config)
    return {"sha256": _sha256(config.qa_labels), "sidecar_sha256": _sha256(side) if side.is_file() else None}


def refix_template(config: LatsConfig) -> None:
    """Runs the template's automatic fixes again with this LATS, from the run's unfixed template labels; where the network
    had the muscles turned round, those come again from the atlas votes."""
    from .nodes.autofix import _autofix
    from .nodes.prior import rename_turned
    sd = sst_dir(config.output_prefix)
    if config.prior_refine:
        rename_turned(config.output_prefix)
    labels, probs = (("sst_seg_refined.nii.gz", "sst_seg_atlas_probs.nii.gz") if config.prior_refine
                     else ("sst_seg.nii.gz", "sst_seg_probs.nii.gz"))
    if not (sd / probs).is_file():
        probs = "sst_seg_tongue_prob.nii.gz"   # what the first run's fixes derived from the probabilities
    _autofix(str(sd / labels), str(sd / "T_template0.nii.gz"), str(sd), config.sl_trim_layers, config.il_trim_layers,
             config.trim_sd, str(sd / probs) if config.prob_cut else "", config.prob_cut, config.dark_sd, config.side_shave,
             config.dark_on)


def check_qa_record(config: LatsConfig, template: Path) -> None:
    side = qa_sidecar(config)
    if not side.is_file():
        raise ValueError(f"{config.qa_labels.name} has no QA record ({side.name}); include it in the QA app first")
    r = json.loads(side.read_text())
    if (r.get("status"), r.get("decision")) != ("done", "include"):
        raise ValueError(f"{side.name} is not a finished include (status {r.get('status')}, decision {r.get('decision')})")
    if not r.get("template_sha256"):
        print(f"note: {side.name} has no template_sha256 (an older QA app); the template is not checked", file=sys.stderr)
    elif r["template_sha256"] != _sha256(template):
        raise ValueError(f"{config.qa_labels.name} was drawn on a different template: {template} changed since "
                         "the QA; open the QA app to check this template again")


def prepare_reapply(config: LatsConfig, refix: bool = False) -> dict:
    """Checks the run and the QA labels (with ``refix``, the labels refix_template wrote), moves the original outputs to
    pre_qa/ and returns the QA hashes."""
    hashes = {} if refix else qa_hashes(config)
    files = reuse_files(config)
    paths = [p for v in files.values() for p in (v if isinstance(v, list) else [v]) if p != ""]
    missing = [str(p) for p in paths if not Path(p).is_file()]
    if missing:
        raise FileNotFoundError("--qa-labels needs the finished LATS run in -o; missing: " + ", ".join(missing[:4]))
    tpl, qa = nib.load(files["template"]), nib.load(config.qa_labels)
    if tpl.shape[:3] != qa.shape[:3] or not np.allclose(tpl.affine, qa.affine, atol=1e-3):
        raise ValueError(f"{config.qa_labels.name} is not on this run's template grid")
    if not refix:
        check_qa_record(config, files["template"])
    out = config.output_prefix
    pre = pre_qa_dir(out)
    run = pre / "lats_run.json" if (pre / "lats_run.json").is_file() else manifest_path(out)
    if not run.is_file():
        raise FileNotFoundError(f"--qa-labels needs the run's {run.name} in -o")
    rec = json.loads(run.read_text())
    keys = ("reg_transform", "autofix", "shape") + (("prior_refine", "sl_trim_layers", "il_trim_layers", "trim_sd",
                                                     "prob_cut", "side_shave") if refix else ())
    differ = [f"{k} {rec[k]} vs {getattr(config, k)}" for k in keys if k in rec and rec[k] != getattr(config, k)]
    if differ:
        raise ValueError("re-apply with the original run's settings; these differ: " + ", ".join(differ))
    before = [str(Path(t["image"]).resolve()) for t in rec["timepoints"]]
    now = [str(Path(tp.image).resolve()) for tp in config.timepoints]
    if before != now:
        raise ValueError(f"the sessions differ from the original run: {before} vs {now}")
    if refix:
        made = sst_dir(out) / "autofix.json"
        s = json.loads(made.read_text())["settings"] if made.is_file() else {}
        was, now = (s.get("dark_sd", 3.0), s.get("dark_on", "n4")), (config.dark_sd, config.dark_on)
        if was != now:
            print("note: the dark cut changes from --dark-sd %s --dark-on %s to --dark-sd %s --dark-on %s" % (*was, *now), file=sys.stderr)
        refix_template(config)
    from .arrange import clear
    clear(out)
    qa_applied_path(out).unlink(missing_ok=True)
    shutil.rmtree(nipype_base_dir(out), ignore_errors=True)
    bands = sorted({m.groups() for d in (stats_dir(out), pre / "stats") for p in d.glob("bands_*.csv")
                    if (m := BANDS.fullmatch(p.name))})
    first = not (pre / "lats_run.json").is_file()
    pre.mkdir(exist_ok=True)
    for p in (f(out) for f in DERIVED):
        if not p.exists():
            continue
        if first and not (pre / p.name).exists():
            shutil.move(str(p), str(pre / p.name))
        else:
            shutil.rmtree(p) if p.is_dir() else p.unlink()
    return {**hashes, "bands": bands}


def write_applied(config: LatsConfig, read: dict) -> None:
    """Recomputes the band profiles the run had, with the settings in their file names, then marks the run as
    re-applied with the QA labels it read (fails if they or their record changed during the run)."""
    hashes = qa_hashes(config)
    if hashes != {k: read[k] for k in hashes}:
        raise ValueError(f"{config.qa_labels.name} or its record changed during the run; run --qa-labels again")
    out = config.output_prefix
    from .bands import main as bands
    failed = [f"bands_{a}{n}.csv" for a, n in read.get("bands", []) if bands([str(out), "--axis", a, "-n", n])]
    if failed:
        raise ValueError(f"{', '.join(failed)} could not be recomputed (error above), so the run is not marked as "
                         "re-applied; fix the cause, then run --qa-labels again")
    replace_file(sst_dir(out) / "qa_labels.nii.gz", lambda tmp: shutil.copyfile(config.qa_labels, tmp))
    replace_text(qa_applied_path(out), json.dumps({
        "qa_labels": str(config.qa_labels), **hashes, "midline_from": qa_midline(config) or None,
    }, indent=2) + "\n")


def build_reuse(config: LatsConfig) -> pe.Node:
    node = pe.Node(IdentityInterface(fields=["template", "affine", "warp", "inverse_warp", "native_affine",
                                             "sst_labels"]), name="reuse")
    for k, v in reuse_files(config).items():
        setattr(node.inputs, k, [str(p) for p in v] if isinstance(v, list) else str(v))
    node.inputs.sst_labels = str(config.qa_labels)
    return node
