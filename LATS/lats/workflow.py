"""Top-level Nipype workflow."""
from __future__ import annotations

from nipype.pipeline import engine as pe

from .config import LatsConfig
from .nodes.enhance import build_enhance_crop, build_native_qc
from .nodes.autofix import build_autofix, build_session_fix
from .nodes.jacobian import build_jacobian
from .nodes.lateralise import build_lateralise
from .nodes.preprocess import build_preprocess
from .nodes.prior import build_atlas_step
from .nodes.qc import build_qc
from .nodes.register import build_register, build_warp_labels
from .nodes.segment import build_prep_crop, build_segment
from .nodes.shape import build_aggregate_shape, build_shape, build_sst_meshes
from .nodes.sst import build_publish_sst, build_single_session_sst, build_sst
from .nodes.stats import build_aggregate, build_stats
from .reapply import build_reuse, qa_midline
from .utils.labels import write_labels_file
from .utils.paths import intermediate_dir, labels_path, lateral_labels_dir, nipype_base_dir, sst_dir


def build_workflow(config: LatsConfig) -> pe.Workflow:
    n_tp = config.n_timepoints
    longitudinal = n_tp > 1

    wf = pe.Workflow(name="lats", base_dir=str(nipype_base_dir(config.output_prefix)))
    wf.config["execution"]["crashfile_format"] = "txt"
    wf.config["execution"]["crashdump_dir"] = str(nipype_base_dir(config.output_prefix))

    labels_file = str(write_labels_file(labels_path(config.output_prefix)))

    if config.qa_labels:
        reuse = build_reuse(config)
        template, affine, warp = (reuse, "template"), (reuse, "affine"), (reuse, "warp")
        inverse_warp, native_affine = (reuse, "inverse_warp"), (reuse, "native_affine")
        sst_labels_source = (reuse, "sst_labels")
    else:
        # preprocess (N4 -> denoise)
        preprocess = build_preprocess(config)

        # register each session to the template + crop
        prep_crop = build_prep_crop(config)
        wf.connect(preprocess, "preprocessed", prep_crop, "image")

        # tongue-local N4 + denoise + isotropic on the crop
        enhance = build_enhance_crop(config)
        wf.connect(prep_crop, "cropped", enhance, "cropped")

        # single-subject template from the enhanced crops
        if longitudinal:
            sst = build_sst(config)
            wf.connect(enhance, "enhanced", sst, "images")
        else:
            sst = build_single_session_sst(config)
            wf.connect(enhance, "enhanced", sst, "images")
        publish = build_publish_sst(config)
        wf.connect(sst, "template0", publish, "template")
        wf.connect(enhance, "enhanced", publish, "crop_reference")

        # segment the cropped SST once
        segment = build_segment(config)
        wf.connect(publish, "template", segment, "template")

        sst_labels_source, probs_source = (segment, "sst_segmentation"), (segment, "sst_probs")
        if config.prior_refine:
            atlas = build_atlas_step(config)
            if config.autofix:
                network_fix = build_autofix(config, "autofix_network", sst_dir(config.output_prefix) / "network")
                wf.connect(segment, "sst_segmentation", network_fix, "sst_labels")
                wf.connect(publish, "template", network_fix, "sst_image")
                if config.prob_cut:
                    wf.connect(segment, "sst_probs", network_fix, "probs")
                wf.connect(network_fix, "fixed_seg", atlas, "net_seg")
            else:
                wf.connect(segment, "sst_segmentation", atlas, "net_seg")
            wf.connect(publish, "template", atlas, "sst")
            wf.connect(segment, "sst_segmentation", atlas, "dl_seg")
            wf.connect(segment, "sst_probs", atlas, "dl_probs")
            sst_labels_source, probs_source = (atlas, "refined_seg"), (atlas, "refined_probs")
        if config.autofix:
            autofix = build_autofix(config)
            wf.connect(*sst_labels_source, autofix, "sst_labels")
            wf.connect(publish, "template", autofix, "sst_image")
            if config.prob_cut:
                wf.connect(*probs_source, autofix, "probs")
            sst_labels_source = (autofix, "fixed_seg")

        # SST -> each cropped session
        register = build_register(config)
        wf.connect(publish, "template", register, "sst")
        wf.connect(enhance, "enhanced", register, "timepoint_image")
        template, affine, warp = (publish, "template"), (register, "affine"), (register, "warp")
        inverse_warp, native_affine = (register, "inverse_warp"), (prep_crop, "affine_mat")

    # propagate SST labels to native
    mapped = (lambda name: str(intermediate_dir(config.output_prefix) / name)) if config.autofix else (lambda name: None)
    warp_labels = build_warp_labels(config, output_dir=mapped("labels_mapped"))
    wf.connect(sst_labels_source[0], sst_labels_source[1], warp_labels, "sst_labels")
    wf.connect(*affine, warp_labels, "affine")
    wf.connect(*inverse_warp, warp_labels, "inverse_warp")
    wf.connect(*native_affine, warp_labels, "native_affine")
    labels_src = (warp_labels, "warped_labels")

    if config.shape:
        lateralise = build_lateralise(config)
        wf.connect(sst_labels_source[0], sst_labels_source[1], lateralise, "sst_labels")
        wf.connect(*template, lateralise, "sst_image")
        if config.qa_labels:
            lateralise.inputs.midline_json = qa_midline(config)
        warp_lateral = build_warp_labels(
            config, name="warp_lateral_labels",
            output_dir=mapped("labels_lateral_mapped") or str(lateral_labels_dir(config.output_prefix)),
        )
        wf.connect(lateralise, "lateral_labels", warp_lateral, "sst_labels")
        wf.connect(*affine, warp_lateral, "affine")
        wf.connect(*inverse_warp, warp_lateral, "inverse_warp")
        wf.connect(*native_affine, warp_lateral, "native_affine")
        lateral_src = (warp_lateral, "warped_labels")

    if config.autofix:
        session_fix = build_session_fix(config, lateral=config.shape)
        wf.connect(*(lateral_src if config.shape else labels_src), session_fix, "labels")
        if config.shape:
            lateral_src = (session_fix, "fixed_lateral")
        labels_src = (session_fix, "fixed_labels")

    # log-Jacobian volumes (multi-session only)
    jacobian = None
    if config.jacobian and longitudinal:
        jacobian = build_jacobian(config)
        jacobian.inputs.labels_file = labels_file
        wf.connect(*template, jacobian, "sst")
        wf.connect(*affine, jacobian, "affine")
        wf.connect(*warp, jacobian, "warp")
        wf.connect(sst_labels_source[0], sst_labels_source[1], jacobian, "sst_labels")
        wf.connect(*native_affine, jacobian, "native_affine")

    # stats
    stats = build_stats(config)
    stats.inputs.labels_file = labels_file
    wf.connect(*labels_src, stats, "warped_labels")

    aggregate = build_aggregate(config)
    aggregate.inputs.labels_file = labels_file
    wf.connect(stats, "stats_file", aggregate, "stats_files")
    wf.connect(sst_labels_source[0], sst_labels_source[1], aggregate, "sst_labels")
    if jacobian is not None:
        wf.connect(jacobian, "volumes_file", aggregate, "jacobian_files")

    if config.shape:
        shape = build_shape(config)
        shape.inputs.labels_file = labels_file
        wf.connect(*labels_src, shape, "warped_labels")
        wf.connect(*lateral_src, shape, "warped_lateral_labels")

        aggregate_shape = build_aggregate_shape(config)
        wf.connect(shape, "descriptors_tsv", aggregate_shape, "shape_files")

        if config.meshes:
            meshes = build_sst_meshes(config)
            meshes.inputs.labels_file = labels_file
            wf.connect(sst_labels_source[0], sst_labels_source[1], meshes, "sst_labels")

    # QC
    if config.qc:
        qc = build_qc(config)
        if config.qc_preproc:
            # QC on the re-preprocessed native image and its resampled labels.
            native_qc = build_native_qc(config)
            wf.connect(*labels_src, native_qc, "warped_labels")
            wf.connect(native_qc, "qc_image", qc, "image")
            wf.connect(native_qc, "qc_labels", qc, "warped_labels")
        else:
            wf.connect(*labels_src, qc, "warped_labels")

    return wf
