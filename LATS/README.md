# LATS: Longitudinal Automatic Tongue Segmentation

LATS segments the tongue muscles on MRI and measures how they change between sessions. It builds one template from all of a person's scans, segments the template once, and carries the labels back to every scan.

The labels are 1 vertical, 2 superior longitudinal, 3 inferior longitudinal and 4 genioglossus.

## Install

```bash
pip install -e .
```

You also need [ANTs](https://github.com/ANTsX/ANTs) on your `PATH` and the tongue segmenter, a neural network that runs as a Docker or Apptainer container or from its `run_tongue_pipeline.py` script. `docker/Dockerfile.lats` builds one container with LATS, ANTs and the segmenter.

## Run

Give one scan per session, in the order they were acquired:

```bash
lats -o out/ --container tongue-seg:amd64 ses-01_T1w.nii.gz ses-02_T1w.nii.gz
```

Or with the segmenter's script and the atlases:

```bash
lats -o out/ --runtime native --pipeline /path/to/run_tongue_pipeline.py --prior-refine --atlas-dir atlas-assets ses-01_T1w.nii.gz ses-02_T1w.nii.gz
```

`lats --help` shows all options. The main ones:

- `--prior-refine`: use 23 hand-labelled tongues as well as the network to label the template (T1w only)
- `-n`: N4 bias correction of the whole scan first
- `--no-autofix`: skip the clean-up of the labels
- `--overwrite`: delete a finished run in the output folder and run again

To run a BIDS dataset on a cluster, see [`hpc/`](hpc/README.md).

## Steps

1. Crop each scan to the tongue, correct the bias field and resample to 1 mm.
2. Build the template from the crops. With one session, the crop is the template.
3. Segment the template with the network. With `--prior-refine`, the hand-labelled tongues are registered to the template and each voxel gets its label from the network and the atlases together.
4. Clean up the labels. Superior longitudinal becomes an even layer over the top of the tongue, dark voxels and loose pieces go, and the edges are smoothed. The code is in `lats/nodes/autofix.py`.
5. Register the template to each scan. This gives the labels on the scan and the change in volume (from the Jacobian).

## Output

The names come from the `sub-` and `ses-` in the scan names. With one session, they all start with `sub-X_ses-Y` and there is no change file.

| File | |
|---|---|
| `sub-X_change.csv` | change per muscle: `jac_pct_change` is % since the first session, `logjac_pct_vs_template` is size against the template |
| `sub-X_volumes.csv` | volumes per session and muscle: `jac_volume_mm3` from the registration, `seg_volume_mm3` from counting voxels |
| `sub-X_sessions.csv` | head and tongue position and image quality per session |
| `sub-X_flags.json` | things to check, see below |
| `sub-X_template.nii.gz`, `sub-X_template_labels.nii.gz` | the template and its labels |
| `sub-X_ses-Y_labels.nii.gz` | the labels on each scan |
| `qc/sub-X_ses-Y.png` | picture of the labels on each scan |
| `details/`, `work.zip` | everything else, needed again after QA |

Flags that end in `tp01` are about the second session, `tp00` is the first.

- `atlas_failed`: most atlases did not fit, so only the network was used. Probably exclude.
- `atlas_retried`, `atlas_dropped`: an atlas needed a second try or was left out
- `network_turned`: the network had the muscles turned round, so the atlases named them
- `label_missing_2`: muscle 2 is missing
- `crop_edge`, `tongue_outside_scan_tp01`: part of the tongue may be cut off
- `dark_tongue`: part of the tongue is very dark
- `position_tp01`: the tongue or jaw is in a different position in this session, which can affect the volumes
- `tongue_change_tp01`: the tongue changed by more than 10%
- `seg_jac_tp01`: the two ways of measuring the volume differ by more than 5%
- `cap_coverage`, `il_sides`, `il_height`, `gg_offset`, `asymmetric`: the labels have an unusual shape

The values and limits are in the same file.

## After QA

The [QA app](postproc-qa/README.md) saves corrected template labels. To put them on every session without running everything again:

```bash
lats -o <run folder> --qa-labels <corrected labels> <scans>
```

`lats -o <run folder> --refix <scans>` does the same with the automatic clean-up, for runs made with an older LATS. Both keep the earlier results in `details/pre_qa/`. If an older run has all its files at the top level, `python -m lats.arrange <run folder>` moves them into the layout above.

## Clean up other labels

The clean-up also works on its own, on a tongue scan and its labels (same numbers as above, same grid):

```bash
python -c "from lats.nodes.autofix import _autofix; _autofix('labels.nii.gz', 'T1w.nii.gz', 'out')"
```

or in the container:

```bash
docker run --rm --platform linux/amd64 -v "$PWD":/data --entrypoint python lats-tongue:amd64 -c "from lats.nodes.autofix import _autofix; _autofix('/data/labels.nii.gz', '/data/T1w.nii.gz', '/data/out')"
```

The new labels are in `out/sst_seg_autofix.nii.gz`. It is made for 1 mm isotropic scans cropped to the tongue.

## Tests

```bash
pip install -e ".[dev]"
pytest
```

Tests that need ANTs are skipped if it is not installed.

## Sources

The network is from [Shaw et al. 2025](https://doi.org/10.1016/j.compbiomed.2025.110824). The 23 atlases in `atlas-assets/` are from the dataset of [Ribeiro et al. 2025](https://doi.org/10.1038/s41597-025-05092-8) ([data](https://osf.io/wt9fc/)), resampled to the network's template. The atlases are CC0 and are not covered by the licence of this repository.
