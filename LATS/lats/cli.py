"""LATS command line."""
from __future__ import annotations

import argparse
import dataclasses
import json
import logging
import os
import shutil
import sys
from pathlib import Path

from .config import MODALITIES, RUNTIMES, LatsConfig, Timepoint
from .deps import check_dependencies
from .utils.paths import (OLD_LAYOUT, details_dir, flags_path, manifest_path, nipype_base_dir, pre_qa_dir,
                          qa_applied_path, sst_dir, sst_work_dir, work_zip)
from .workflow import build_workflow

LOG = logging.getLogger("lats")


def _build_parser() -> argparse.ArgumentParser:
    p = argparse.ArgumentParser(
        prog="lats",
        description="Segment the tongue muscles in all MRI sessions of one person, "
                    "through a single-subject template.",
        formatter_class=argparse.ArgumentDefaultsHelpFormatter,
    )
    p.add_argument("images", nargs="*", type=Path,
                   help="one image per session, in order of acquisition")
    p.add_argument("-o", "--output-prefix", type=Path, required=False,
                   help="output folder")

    seg = p.add_argument_group("segmenter")
    seg.add_argument("-M", "--modality", default="T1w", choices=MODALITIES,
                     help="contrast of the images")
    seg.add_argument("-R", "--runtime", default="auto", choices=RUNTIMES,
                     help="how to run the tongue segmenter")
    seg.add_argument("--container", default=None,
                     help="docker image or apptainer .sif")
    seg.add_argument("--pipeline", type=Path,
                     default=(Path(os.environ["LATS_PIPELINE"])
                              if os.environ.get("LATS_PIPELINE") else None),
                     help="path to run_tongue_pipeline.py, for --runtime native "
                          "(or set $LATS_PIPELINE)")
    seg.add_argument("--assets", type=Path, default=None,
                     help="other folder with the segmenter's assets")
    seg.add_argument("--container-args", default="",
                     help="extra arguments for docker or apptainer, "
                          "e.g. '--platform linux/amd64'")
    seg.add_argument("--no-postproc", action="store_true",
                     help="skip the segmenter's own clean-up of the labels")

    tmpl = p.add_argument_group("template")
    tmpl.add_argument("-i", "--template-iterations", type=int, default=2,
                      help="antsMultivariateTemplateConstruction2 -i")
    tmpl.add_argument("--template-metric", default="CC", help="AMTC2 -m")
    tmpl.add_argument("--template-transform", default="SyN", help="AMTC2 -t")
    tmpl.add_argument("--template-gradient-step", type=float, default=0.25,
                      help="AMTC2 -g")
    tmpl.add_argument("--template-pairwise-iters", default="100x70x30x3",
                      help="AMTC2 -q")
    pre = p.add_argument_group("preprocessing")
    pre.add_argument("-n", "--n4", action="store_true",
                     help="N4 bias correction of each session")
    pre.add_argument("--denoise", action="store_true",
                     help="DenoiseImage (Rician) on each session, after N4. "
                          "The segmenter was trained without denoising")
    pre.add_argument("--no-crop-n4", action="store_true",
                     help="skip the second N4, on the tongue crop")
    pre.add_argument("--crop-denoise", action="store_true",
                     help="denoise the tongue crop and the QC image")
    pre.add_argument("--isotropic-mm", type=float, default=1.0,
                     help="voxel size (mm) of the tongue crop and the QC image. Must be the same as in the "
                          "segmenter's template (0: no resampling)")
    pre.add_argument("--no-qc-preproc", action="store_true",
                     help="use the original image for QC, without N4 and resampling")

    reg = p.add_argument_group("registration")
    reg.add_argument("--reg-transform", default="s",
                     help="antsRegistrationSyN.sh -t, template to session")

    pri = p.add_argument_group("template labels")
    pri.add_argument("--prior-refine", action="store_true",
                     help="atlas step (T1w only): combine the network's probabilities with the labels of the "
                          "hand-labelled atlases. Needs a segmenter with --save-probs")
    pri.add_argument("--no-autofix", dest="autofix", action="store_false",
                     help="skip the automatic label fixes")
    pri.add_argument("--sl-trim-layers", type=int, default=2,
                     help="depth of the intensity trim of superior longitudinal, in voxels (0: off)")
    pri.add_argument("--il-trim-layers", type=int, default=3,
                     help="depth of the intensity trim of inferior longitudinal, in voxels (0: off)")
    pri.add_argument("--trim-sd", type=float, default=2.0,
                     help="the trims keep voxels within this many robust SDs of the muscle's interior")
    pri.add_argument("--prob-cut", type=float, default=0.99,
                     help="remove template tongue below this tongue probability (0: off). "
                          "Needs a segmenter with --save-probs")
    pri.add_argument("--dark-sd", type=float, default=3.0,
                     help="remove thick dark regions at the edge of the tongue, this many robust SDs below its "
                          "median (0: off)")
    pri.add_argument("--dark-on", choices=("n4", "template"), default="n4",
                     help="image for the dark cut: the template after N4 within the tongue (n4), or the template "
                          "itself (template)")
    pri.add_argument("--no-side-shave", dest="side_shave", action="store_false",
                     help="keep the outermost side voxels of vertical and superior longitudinal")
    pri.add_argument("--atlas-dir", type=Path,
                     default=(Path(os.environ["LATS_ATLAS_DIR"])
                              if os.environ.get("LATS_ATLAS_DIR") else None),
                     help="folder with the atlases, <id>_T1w.nii.gz and <id>_labels.nii.gz "
                          "(or set $LATS_ATLAS_DIR)")

    qa = p.add_argument_group("QA")
    qa.add_argument("--qa-labels", type=Path, default=None,
                    help="template labels from the QA app (derivatives/lats-qa), applied to all sessions of the "
                         "finished run in -o without new registrations. The original outputs are kept in "
                         "details/pre_qa/")
    qa.add_argument("--refix", action="store_true",
                    help="repeat the label fixes on the finished run in -o without new registrations, for runs from "
                         "an older LATS. The original outputs are kept in details/pre_qa/. Use the settings of the "
                         "original run, except --dark-sd and --dark-on")
    lat = p.add_argument_group("lateralisation")
    lat.add_argument("--midline-label", type=int, default=4,
                     help="label for the centroid of the midline (4: genioglossus)")
    lat.add_argument("--midline-mode", default="mirror",
                     choices=("mirror", "centroid", "pca"),
                     help="mirror: plane halfway between the template and its left-right mirror image. "
                          "centroid: sagittal plane through the centroid of --midline-label. "
                          "pca: plane at right angles to the shortest axis of the tongue")

    exe = p.add_argument_group("execution")
    exe.add_argument("-c", "--plugin", default="Linear",
                     help="nipype plugin (Linear, MultiProc, SLURM, SGE, PBS)")
    exe.add_argument("-j", "--n-procs", type=int, default=2,
                     help="threads for ANTs and the segmenter")
    exe.add_argument("-b", "--keep-tmp", action="store_true",
                     help="keep the nipype working folder")
    exe.add_argument("--overwrite", action="store_true",
                     help="delete the outputs of an earlier run in -o first")
    exe.add_argument("--no-jacobian", action="store_true",
                     help="skip the log-Jacobian volumes")
    exe.add_argument("--no-shape", action="store_true",
                     help="skip shape measures and lateralisation")
    exe.add_argument("--no-meshes", action="store_true",
                     help="skip the STL meshes")
    exe.add_argument("--no-qc", action="store_true",
                     help="skip the QC montages")
    exe.add_argument("--check-deps", action="store_true",
                     help="list missing dependencies and exit")
    exe.add_argument("--dry-run", action="store_true",
                     help="print the steps of the workflow and exit")
    exe.add_argument("-v", "--verbose", action="store_true", help="INFO log level")
    exe.add_argument("-z", "--debug", action="store_true", help="DEBUG log level")
    return p


def _config_from_args(args) -> LatsConfig:
    timepoints = [Timepoint(index=i, image=img.resolve())
                  for i, img in enumerate(args.images)]
    return LatsConfig(
        output_prefix=(args.output_prefix.resolve() if args.output_prefix else Path.cwd()),
        timepoints=timepoints,
        modality=args.modality,
        runtime=args.runtime,
        container=(str(Path(args.container).resolve())
                   if args.container and Path(args.container).is_file() else args.container),
        pipeline=args.pipeline.resolve() if args.pipeline else None,
        assets=args.assets.resolve() if args.assets else None,
        qa_labels=(args.qa_labels.resolve() if args.qa_labels else
                   sst_dir(args.output_prefix.resolve()) / "sst_seg_autofix.nii.gz" if args.refix and args.output_prefix else None),
        container_args=args.container_args,
        postproc=not args.no_postproc,
        template_iterations=args.template_iterations,
        template_metric=args.template_metric,
        template_transform=args.template_transform,
        template_gradient_step=args.template_gradient_step,
        template_pairwise_iters=args.template_pairwise_iters,
        n4=args.n4,
        denoise=args.denoise,
        crop_n4=not args.no_crop_n4,
        crop_denoise=args.crop_denoise,
        isotropic_mm=args.isotropic_mm,
        qc_preproc=not args.no_qc_preproc,
        reg_transform=args.reg_transform,
        plugin=args.plugin,
        n_procs=args.n_procs,
        keep_tmp=args.keep_tmp,
        jacobian=not args.no_jacobian,
        qc=not args.no_qc,
        shape=not args.no_shape,
        meshes=not args.no_meshes,
        midline_label=args.midline_label,
        midline_mode=args.midline_mode,
        prior_refine=args.prior_refine,
        autofix=args.autofix,
        sl_trim_layers=args.sl_trim_layers,
        il_trim_layers=args.il_trim_layers,
        trim_sd=args.trim_sd,
        prob_cut=args.prob_cut,
        dark_sd=args.dark_sd,
        dark_on=args.dark_on,
        side_shave=args.side_shave,
        # absolute, because nipype runs each step in its own folder
        atlas_dir=args.atlas_dir.resolve() if args.atlas_dir else None,
    )


def _write_manifest(config: LatsConfig) -> None:
    payload = {
        **dataclasses.asdict(config),
        "runtime": "reuse" if config.qa_labels else config.resolved_runtime(),
        "timepoints": [
            {"index": tp.index, "subject_id": tp.subject_id, "image": str(tp.image)}
            for tp in config.timepoints
        ],
    }
    manifest_path(config.output_prefix).parent.mkdir(parents=True, exist_ok=True)
    manifest_path(config.output_prefix).write_text(
        json.dumps(payload, indent=2, default=str) + "\n")


def _print_recent_crashes(config: LatsConfig, limit: int = 3) -> None:
    """Print the newest nipype crash files."""
    base = nipype_base_dir(config.output_prefix)
    crashes = sorted(base.glob("crash-*.txt"), key=lambda p: p.stat().st_mtime,
                     reverse=True)[:limit]
    if not crashes:
        return
    print("\n--- most recent nipype crash files ---", file=sys.stderr)
    for c in crashes:
        print(f"\n=== {c} ===", file=sys.stderr)
        tail = c.read_text().splitlines()[-40:]
        print("\n".join(tail), file=sys.stderr)


def main(argv: list[str] | None = None) -> int:
    args = _build_parser().parse_args(argv)

    logging.basicConfig(
        level=logging.DEBUG if args.debug else (logging.INFO if args.verbose else logging.WARNING),
        format="%(levelname)s %(name)s: %(message)s",
    )

    if not args.output_prefix and not args.check_deps:
        print("error: -o/--output-prefix is required", file=sys.stderr)
        return 2
    if not args.images and not args.check_deps:
        print("error: at least one input image is required", file=sys.stderr)
        return 2
    if args.refix and (args.qa_labels or not args.autofix):
        print("error: --refix cannot be used with --qa-labels or --no-autofix", file=sys.stderr)
        return 2

    config = _config_from_args(args)
    out = config.output_prefix
    legacy = False
    if not (args.check_deps or args.dry_run):
        from .arrange import arrange, arranged, convert, finished, old_layout
        legacy = old_layout(out)
        run = out / "lats_run.json" if legacy else manifest_path(out)
        same = lambda: run.is_file() and [t["image"] for t in json.loads(run.read_text())["timepoints"]] == [
            str(tp.image) for tp in config.timepoints]
        try:
            if legacy and not args.overwrite and same() and ((out / "qc" / "flags.json").is_file() or (out / "pre_qa").is_dir()):
                convert(out)
                legacy = False
            run = manifest_path(out)
            if not (args.overwrite or config.qa_labels) and finished(out) and not arranged(out) and same():
                arrange(out, zip_work=not config.keep_tmp)
                print(f"Arranged the finished run in {out}")
                return 0
        except Exception as exc:
            print(f"error: {exc}", file=sys.stderr)
            return 1
        if legacy and not config.qa_labels and any((out / n).exists() for n in ("pre_qa", "qa_applied.json")):
            print(f"error: {out} has been through QA (pre_qa/ or qa_applied.json). Use a new -o for a full run",
                  file=sys.stderr)
            return 1
        if legacy and not args.overwrite and (out / "qc" / "flags.json").is_file():
            print(f"error: {out} already holds a finished LATS run for other images. Use a new -o, or --overwrite to "
                  "delete the old outputs", file=sys.stderr)
            return 1
    if not (args.check_deps or config.qa_labels) and (qa_applied_path(out).exists() or pre_qa_dir(out).exists()):
        print(f"error: {out} has been through QA (details/qa_applied.json or details/pre_qa/). "
              "Use a new -o for a full run", file=sys.stderr)
        return 1
    if not (args.check_deps or config.qa_labels or args.overwrite) and flags_path(out).is_file():
        print(f"error: {out} already holds a finished LATS run. Use a new -o, or --overwrite to "
              "delete the old outputs", file=sys.stderr)
        return 1

    problems = check_dependencies(config)
    if problems:
        print("error: missing dependencies:", file=sys.stderr)
        for p in problems:
            print(f"  - {p}", file=sys.stderr)
        return 1
    if args.check_deps:
        print("No missing dependencies.")
        return 0

    from .utils.checks import CheckError, preflight
    try:
        warnings = preflight([tp.image for tp in config.timepoints])
    except CheckError as exc:
        print(f"error: input check failed: {exc}", file=sys.stderr)
        return 1
    for w in warnings:
        print(f"warning: {w}", file=sys.stderr)

    if args.dry_run:
        wf = build_workflow(config)
        print(f"LATS workflow: {len(wf.list_node_names())} nodes")
        for name in sorted(wf.list_node_names()):
            print(f"  {name}")
        print(f"\n{config.n_timepoints} timepoints, runtime={'reuse' if config.qa_labels else config.resolved_runtime()}")
        print(f"template: AMTC2 -k 1 -i {config.template_iterations} "
              f"-t {config.template_transform} -m {config.template_metric}")
        return 0

    if config.qa_labels:
        from .arrange import pack, unpack
        from .reapply import prepare_reapply
        try:
            unpack(out)
            qa_read = prepare_reapply(config, refix=args.refix)
        except (OSError, ValueError, RuntimeError) as exc:
            if flags_path(out).is_file():
                pack(out)
            print(f"error: {exc}", file=sys.stderr)
            return 1
    elif args.overwrite or legacy:
        from .arrange import clear
        if legacy and not args.overwrite:
            print(f"note: deleting the unfinished run from an older LATS in {out}, then starting again", file=sys.stderr)
        if out.is_dir():
            clear(out)
        old = [out / n for n in OLD_LAYOUT] + [out.parent / f"{out.name}_nipype"] if legacy else []
        for p in old + [details_dir(out), work_zip(out)]:
            shutil.rmtree(p) if p.is_dir() else p.unlink(missing_ok=True)
    if not config.qa_labels:
        sd = sst_dir(out)
        if not config.prior_refine:
            for n in ("sst_seg_refined.nii.gz", "sst_seg_atlas_probs.nii.gz", "atlas_votes.nii.gz", "prior_refine.json"):
                (sd / n).unlink(missing_ok=True)
        if not (config.prior_refine and config.autofix):
            shutil.rmtree(sd / "network", ignore_errors=True)
    wf = build_workflow(config)
    _write_manifest(config)

    plugin_args = {"n_procs": config.n_procs} if config.plugin == "MultiProc" else None
    os.environ.setdefault("ANTS_RANDOM_SEED", "1")
    os.environ["ITK_GLOBAL_DEFAULT_NUMBER_OF_THREADS"] = str(config.n_procs)

    try:
        wf.run(plugin=config.plugin, plugin_args=plugin_args)
    except Exception as exc:
        LOG.error("workflow failed: %s", exc)
        _print_recent_crashes(config)
        return 1
    from .flags import write_flags
    write_flags(config)
    if config.qa_labels and not args.refix:
        from .reapply import write_applied
        try:
            write_applied(config, qa_read)
        except ValueError as exc:
            print(f"error: {exc}", file=sys.stderr)
            return 1

    if not config.keep_tmp:
        shutil.rmtree(nipype_base_dir(out), ignore_errors=True)
        shutil.rmtree(sst_work_dir(out), ignore_errors=True)
    from .arrange import names
    try:
        arrange(out, zip_work=not config.keep_tmp)
    except (OSError, ValueError, RuntimeError) as exc:
        print(f"error: the run finished, but its files could not be arranged: {exc}", file=sys.stderr)
        return 1

    prefix = names(out)[2]
    print(f"Done. Outputs in {out}")
    print(f"  volumes: {out / f'{prefix}_volumes.csv'}")
    return 0
