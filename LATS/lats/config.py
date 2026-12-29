"""Settings of a run."""
from __future__ import annotations

from dataclasses import dataclass
from pathlib import Path

MODALITIES = ("T1w", "T2w", "Spine-T2w")
RUNTIMES = ("auto", "docker", "apptainer", "native")


@dataclass(frozen=True)
class Timepoint:
    index: int
    image: Path

    @property
    def subject_id(self) -> str:
        return f"tp{self.index:02d}"


@dataclass
class LatsConfig:
    output_prefix: Path
    timepoints: list[Timepoint]

    modality: str = "T1w"
    runtime: str = "auto"
    container: str | None = None  # docker tag or .sif
    pipeline: Path | None = None
    assets: Path | None = None
    container_args: str = ""
    postproc: bool = True

    template_iterations: int = 2
    template_metric: str = "CC"
    template_transform: str = "SyN"
    template_gradient_step: float = 0.25
    template_pairwise_iters: str = "100x70x30x3"
    n4: bool = False
    denoise: bool = False  # after N4

    crop_n4: bool = True
    crop_denoise: bool = False
    isotropic_mm: float = 1.0  # 0 = off
    qc_preproc: bool = True

    reg_transform: str = "s"

    plugin: str = "Linear"
    n_procs: int = 2
    keep_tmp: bool = False

    jacobian: bool = True
    qc: bool = True
    shape: bool = True
    meshes: bool = True

    # 4 = genioglossus
    midline_label: int = 4
    midline_mode: str = "mirror"  # mirror, centroid or pca

    prior_refine: bool = False
    autofix: bool = True
    sl_trim_layers: int = 2
    il_trim_layers: int = 3
    trim_sd: float = 2.0
    prob_cut: float = 0.99  # 0 = off
    dark_sd: float = 3.0  # 0 = off
    dark_on: str = "n4"  # n4 or template
    side_shave: bool = True
    atlas_dir: Path | None = None
    qa_labels: Path | None = None

    @property
    def n_timepoints(self) -> int:
        return len(self.timepoints)

    def resolved_runtime(self) -> str:
        import shutil

        if self.runtime != "auto":
            return self.runtime
        if self.container and str(self.container).endswith(".sif"):
            return "apptainer"
        if self.container:
            if shutil.which("docker"):
                return "docker"
            if shutil.which("apptainer"):
                return "apptainer"
        if self.pipeline:
            return "native"
        raise ValueError(
            "--runtime auto needs --container (docker image or .sif) "
            "or --pipeline /path/to/run_tongue_pipeline.py"
        )
