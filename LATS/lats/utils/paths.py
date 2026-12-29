"""Output-directory layout for a LATS run."""
from __future__ import annotations

from pathlib import Path

OLD_LAYOUT = ("lats_run.json", "labels.txt", "sst", "labels", "labels_lateral", "jacobian", "stats", "qc", "shape",
              "intermediate", "pre_qa", "qa_applied.json")


def replace_file(path: Path, write) -> None:
    path = Path(path)
    tmp = path.with_name(".tmp-" + path.name)
    write(tmp)
    tmp.replace(path)


def replace_text(path: Path, text: str) -> None:
    replace_file(path, lambda tmp: tmp.write_text(text))


def details_dir(output_prefix: Path) -> Path:
    return output_prefix / "details"


def work_zip(output_prefix: Path) -> Path:
    return output_prefix / "work.zip"


def manifest_path(output_prefix: Path) -> Path:
    return details_dir(output_prefix) / "lats_run.json"


def labels_path(output_prefix: Path) -> Path:
    return details_dir(output_prefix) / "labels.txt"


def flags_path(output_prefix: Path) -> Path:
    return qc_dir(output_prefix) / "flags.json"


def pre_qa_dir(output_prefix: Path) -> Path:
    return details_dir(output_prefix) / "pre_qa"


def qa_applied_path(output_prefix: Path) -> Path:
    return details_dir(output_prefix) / "qa_applied.json"


def sst_dir(output_prefix: Path) -> Path:
    return details_dir(output_prefix) / "sst"


def sst_segmenter_dir(output_prefix: Path) -> Path:
    return sst_dir(output_prefix) / "segmenter"


def labels_dir(output_prefix: Path) -> Path:
    return details_dir(output_prefix) / "labels"


def jacobian_dir(output_prefix: Path) -> Path:
    return details_dir(output_prefix) / "jacobian"


def stats_dir(output_prefix: Path) -> Path:
    return details_dir(output_prefix) / "stats"


def per_timepoint_stats_dir(output_prefix: Path) -> Path:
    return stats_dir(output_prefix) / "per_timepoint"


def qc_dir(output_prefix: Path) -> Path:
    return details_dir(output_prefix) / "qc"


def shape_dir(output_prefix: Path) -> Path:
    return details_dir(output_prefix) / "shape"


def lateral_labels_dir(output_prefix: Path) -> Path:
    return details_dir(output_prefix) / "labels_lateral"


def intermediate_dir(output_prefix: Path) -> Path:
    return details_dir(output_prefix) / "intermediate"


def sst_work_dir(output_prefix: Path) -> Path:
    return intermediate_dir(output_prefix) / "sst"


def reg_dir(output_prefix: Path) -> Path:
    return intermediate_dir(output_prefix) / "reg"


def nipype_base_dir(output_prefix: Path) -> Path:
    return details_dir(output_prefix) / "nipype"
