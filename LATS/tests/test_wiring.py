"""Each transform and label map reaches the right input of the nodes that carry the spatial invariants."""
from __future__ import annotations

from lats.config import LatsConfig, Timepoint
from lats.workflow import build_workflow


def test_transforms_and_labels_are_wired_to_the_right_inputs(tmp_path):
    config = LatsConfig(output_prefix=tmp_path / "out", runtime="docker", container="seg", prior_refine=True,
                        atlas_dir=tmp_path, timepoints=[Timepoint(i, tmp_path / f"ses{i}.nii.gz") for i in range(2)])
    wf = build_workflow(config)

    def into(node):
        edges = wf._graph.in_edges(wf.get_node(node), data=True)
        return {(src.name, out, inp) for src, _, data in edges for out, inp in data["connect"]}

    to_native = {("register", "affine", "affine"), ("register", "inverse_warp", "inverse_warp"),
                 ("prep_crop", "affine_mat", "native_affine")}
    assert into("prep_crop") == {("preprocess", "preprocessed", "image")}
    assert into("enhance_crop") == {("prep_crop", "cropped", "cropped")}
    assert into("sst") == {("enhance_crop", "enhanced", "images")}
    assert into("segment_sst") == {("publish_sst", "template", "template")}
    assert into("autofix_network") == {("segment_sst", "sst_segmentation", "sst_labels"), ("segment_sst", "sst_probs", "probs"),
                                       ("publish_sst", "template", "sst_image")}
    assert into("atlas_step") == {("publish_sst", "template", "sst"), ("autofix_network", "fixed_seg", "net_seg"),
                                  ("segment_sst", "sst_segmentation", "dl_seg"), ("segment_sst", "sst_probs", "dl_probs")}
    assert into("autofix") == {("atlas_step", "refined_seg", "sst_labels"), ("atlas_step", "refined_probs", "probs"),
                               ("publish_sst", "template", "sst_image")}
    assert into("register") == {("publish_sst", "template", "sst"), ("enhance_crop", "enhanced", "timepoint_image")}
    assert into("warp_labels") == to_native | {("autofix", "fixed_seg", "sst_labels")}
    assert into("lateralise") == {("autofix", "fixed_seg", "sst_labels"), ("publish_sst", "template", "sst_image")}
    assert into("warp_lateral_labels") == to_native | {("lateralise", "lateral_labels", "sst_labels")}
    assert into("jacobian") == {("publish_sst", "template", "sst"), ("register", "affine", "affine"),
                                ("register", "warp", "warp"), ("autofix", "fixed_seg", "sst_labels"),
                                ("prep_crop", "affine_mat", "native_affine")}
    assert into("aggregate") == {("stats", "stats_file", "stats_files"), ("jacobian", "volumes_file", "jacobian_files"),
                                 ("autofix", "fixed_seg", "sst_labels")}


def test_without_the_fixes_the_atlas_step_checks_against_the_network_itself(tmp_path):
    config = LatsConfig(output_prefix=tmp_path / "out", runtime="docker", container="seg", prior_refine=True, autofix=False,
                        atlas_dir=tmp_path, timepoints=[Timepoint(i, tmp_path / f"ses{i}.nii.gz") for i in range(2)])
    wf = build_workflow(config)
    edges = {(s.name, o, i) for s, _, d in wf._graph.in_edges(wf.get_node("atlas_step"), data=True) for o, i in d["connect"]}
    assert ("segment_sst", "sst_segmentation", "net_seg") in edges and "autofix_network" not in wf.list_node_names()
    assert ("atlas_step", "refined_seg", "sst_labels") in {(s.name, o, i) for s, _, d in wf._graph.in_edges(wf.get_node("warp_labels"), data=True) for o, i in d["connect"]}
