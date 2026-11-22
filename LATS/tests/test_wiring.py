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
    assert ("refine_seg", "refined_seg", "sst_labels") in into("autofix")
    assert into("register") == {("publish_sst", "template", "sst"), ("enhance_crop", "enhanced", "timepoint_image")}
    assert into("warp_labels") == to_native | {("autofix", "fixed_seg", "sst_labels")}
    assert into("lateralise") == {("autofix", "fixed_seg", "sst_labels"), ("publish_sst", "template", "sst_image")}
    assert into("warp_lateral_labels") == to_native | {("lateralise", "lateral_labels", "sst_labels")}
    assert into("jacobian") == {("publish_sst", "template", "sst"), ("register", "affine", "affine"),
                                ("register", "warp", "warp"), ("autofix", "fixed_seg", "sst_labels"),
                                ("prep_crop", "affine_mat", "native_affine")}
    assert into("aggregate") == {("stats", "stats_file", "stats_files"), ("jacobian", "volumes_file", "jacobian_files"),
                                 ("autofix", "fixed_seg", "sst_labels")}
