"""Run configuration for LATS."""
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

    # segmenter
    modality: str = "T1w"
    runtime: str = "auto"
    container: str | None = None        # docker tag or path to .sif
    pipeline: Path | None = None        # run_tongue_pipeline.py, for runtime=native
    assets: Path | None = None          # override the segmenter's asset dir
    container_args: str = ""            # extra args spliced into docker/apptainer
    postproc: bool = True               # segmenter's anatomical clean-up

    # template
    template_iterations: int = 2
    template_metric: str = "CC"
    template_transform: str = "SyN"
    template_gradient_step: float = 0.25
    template_pairwise_iters: str = "100x70x30x3"
    n4: bool = False
    denoise: bool = False            # DenoiseImage(rician) after N4, per session

    # tongue-local crop + QC enhancement
    crop_n4: bool = True
    crop_denoise: bool = False
    isotropic_mm: float = 1.0        # resample crop + QC image to this iso mm (0 = off)
    qc_preproc: bool = True          # build the re-preprocessed native QC image

    # SST -> timepoint registration
    reg_transform: str = "s"            # antsRegistrationSyN.sh -t

    # execution
    plugin: str = "Linear"
    n_procs: int = 2
    keep_tmp: bool = False

    # optional stages
    jacobian: bool = True
    qc: bool = True
    shape: bool = True
    meshes: bool = True

    # lateralisation
    # Midline passes through this label's centroid (4 = genioglossus).
    midline_label: int = 4
    midline_mode: str = "mirror"   # 'mirror' | 'centroid' | 'pca'

    prior_refine: bool = False       # opt-in: the atlas step (tempered Bayes over the registered atlases)
    autofix: bool = True
    sl_trim_layers: int = 2
    il_trim_layers: int = 3
    trim_sd: float = 2.0
    prob_cut: float = 0.99           # drop template tongue below this tongue probability; 0 is off
    dark_sd: float = 3.0             # remove thick dark tongue below median - this many robust SD; 0 is off
    dark_on: str = "n4"              # image the dark cut measures: "n4" (bias-corrected within the tongue) or "template"
    side_shave: bool = True          # outermost side voxel of vertical and superior longitudinal removed
    atlas_dir: Path | None = None    # dir with <id>_T1w and <id>_labels atlases
    qa_labels: Path | None = None

    @property
    def n_timepoints(self) -> int:
        return len(self.timepoints)

    def resolved_runtime(self) -> str:
        """Resolve ``auto`` to a concrete runtime."""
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
            "cannot resolve --runtime auto: pass --container (docker tag or .sif) "
            "or --pipeline /path/to/run_tongue_pipeline.py"
        )
