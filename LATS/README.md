# LATS: Longitudinal Automatic Tongue Segmentation

LATS is a Nipype pipeline that builds a single-subject template (SST) from a subject's MRI sessions, segments the tongue muscles on it once and propagates the labels back to every session to measure volume and shape over time.
The tongue segmentation model is from Shaw et al., Computers in Biology and Medicine 2025, https://doi.org/10.1016/j.compbiomed.2025.110824.
The atlas step uses 23 of the 24 manually labelled T1w tongues (the BMC scans) of the annotated tongue MRI dataset
(Ribeiro et al., Scientific Data 2025, https://doi.org/10.1038/s41597-025-05092-8; data at https://osf.io/wt9fc/, CC0).
`atlas-assets/` holds them resampled onto the segmenter's template crop, as `<id>_T1w.nii.gz` and `<id>_labels.nii.gz`
under the dataset's own IDs. They remain CC0; the code licence does not cover them.

## Pipeline

1. `preprocess`: optional whole-image N4 bias correction (`-n`) and Rician denoising (`--denoise`). Denoising is off by
   default here and in `enhance_crop`, as the segmenter was trained on images that were not denoised.
2. `prep_crop`: register each session to the segmenter's template and crop to the tongue.
3. `enhance_crop`: tongue-local N4 and isotropic resampling of each crop (denoising with `--crop-denoise`).
4. `sst`: build the SST from the crops; a single session uses its own crop.
5. `segment_sst`: segment the SST with the tongue model. With `--prior-refine` (T1w only), the atlas step follows:
   `autofix_network` fixes the network's labels as below (`sst/network/`), each atlas is registered to the SST from an
   identity start, one thread per atlas and as many at once as the run has CPUs, and an atlas whose tongue overlaps
   the fixed network tongue at Dice below 0.5 is registered again from the network tongue's centre, and left out if
   it still misses. Each voxel then takes the class (background or a muscle) that maximises the network's probability
   to the power 1/1.5 times the kept atlases' votes (plus 0.01 each), so the atlases can add and remove tongue
   (`sst/sst_seg_refined.nii.gz`, per-atlas results in `sst/prior_refine.json`). If fewer than half the atlases are
   kept, the network's own labels go on to `autofix` instead and the run is flagged `atlas_failed`, which the QA app
   shows as a likely exclusion. A run with a retried or left-out atlas is flagged (`atlas_retried`, `atlas_dropped`),
   and `qc/flags.json` records how much tongue the atlas step removed and added against the network with the fixes.
   `autofix` then corrects the SST labels:
   - bias-corrects the SST within the tongue (N4);
   - clips superior longitudinal below vertical, and keeps superior longitudinal as a continuous cap over the dorsum;
   - trims superior and inferior longitudinal surface voxels outside each muscle's own intensity band
     (`--sl-trim-layers`, `--il-trim-layers`, `--trim-sd`);
   - moves inferior longitudinal that lies above superior longitudinal;
   - removes thick dark tongue joined to the outside (`--dark-sd`);
   - drops tongue below the tongue probability set by `--prob-cut` (0.99; 0 turns this off; the atlas step's
     probability with `--prior-refine`), then restores the superior longitudinal cap;
   - smooths the outline by 1 mm, removing voxels only, so no voxel changes muscle;
   - removes genioglossus at the side or top of the tongue, or far in front of vertical or superior longitudinal;
   - removes the outermost side voxel of vertical and superior longitudinal (`--no-side-shave` turns this off);
   - gives stray pieces to the label around them and keeps one connected tongue.

   Each session's warped labels get the last step too, but are not smoothed. `--no-autofix` skips autofix for both
   the template and the sessions.
6. `register`, `warp_labels`: register the SST to each crop and warp its labels to native space.
7. `jacobian`: per-label log-Jacobian volumes (two or more sessions).
8. `stats`, `shape`: label volumes, Jacobian change from the first session, left/right shape descriptors and meshes.
9. `native_qc`, `qc`: re-preprocessed native QC image and labels, and a QC montage per session.

## Install

```bash
pip install -e .
```

ANTs must be on `PATH` (`antsMultivariateTemplateConstruction2.sh`, `antsRegistrationSyN.sh`, `antsApplyTransforms`, `CreateJacobianDeterminantImage`, `N4BiasFieldCorrection`, `DenoiseImage`, `ResampleImage`). LATS also needs the tongue segmenter, as a Docker or Apptainer container or as its `run_tongue_pipeline.py` script.

## Usage

```bash
lats -o out/ --container tongue-seg:amd64 ses-01_T1w.nii.gz ses-02_T1w.nii.gz
lats -o out/ --runtime native --pipeline /path/to/run_tongue_pipeline.py --prior-refine --atlas-dir atlas-assets ses-01_T1w.nii.gz ses-02_T1w.nii.gz
```

Give one image per session, in acquisition order. Main flags: `--container`, `--pipeline`, `-R/--runtime`, `-M/--modality`, `-n/--n4`, `--denoise`, `--prior-refine`, `--no-autofix`, `--sl-trim-layers`, `--il-trim-layers`, `--trim-sd`, `--prob-cut`, `--dark-sd`, `--no-side-shave`, `--atlas-dir`, `-c/--plugin`, `-j/--n-procs`, `--no-jacobian`, `--no-shape`, `--no-qc`, `-b/--keep-tmp`, `--overwrite`, `--dry-run`, `--check-deps`.

## Outputs

- `lats_run.json` (run configuration) and `labels.txt` (label ids and names).
- `sst/` (template, its tongue bias-corrected copy, its segmentation and the fixed `sst_seg_autofix.nii.gz`; with
  `--prior-refine` also the network with the fixes in `network/`, the atlas step's labels `sst_seg_refined.nii.gz`,
  probabilities `sst_seg_atlas_probs.nii.gz`, votes `atlas_votes.nii.gz` and per-atlas results `prior_refine.json`), `labels/`
  and `labels_lateral/` (labels in each session's native space; the unfixed warps are in `intermediate/`). Left and right are split at the template's mirror-symmetry plane, recorded in `sst/midline.json`.
- After QA, `lats -o <run> --qa-labels <corrected template labels> <images>` re-applies the corrections to every session, reusing the run's template and registrations; the original run's outputs move to `pre_qa/`, and a later re-apply replaces the previous re-apply's outputs. A full run refuses a folder that has been through QA; give it a new `-o`. A full run also refuses a folder that holds a finished run unless given `--overwrite`, which first deletes that run's outputs.
- `jacobian/` (Jacobian and log-Jacobian images), `shape/` (descriptors and SST meshes) and `stats/` (`volumes.csv`, `longitudinal.csv`, `shape.csv`, `asymmetry.csv`).
  `sst_volume_mm3` is the template's label volume in template space; `seg_volume_mm3` and `jac_volume_mm3` are in each
  session's native space. `jac_pct_change` is change from the first session; `logjac_pct_vs_template` is size against
  the template, not change.
- `qc/` (montages, QC images and labels, and `flags.json` with provisional checks of the run) and `intermediate/` (working files, including the SST-to-session registrations).

## Tests

Run `pip install -e ".[dev]"`, then `pytest`. Tests that need ANTs skip without it; `LATS_REQUIRE_ANTS=1` makes them fail instead (it also
requires bash 4.4 for the cluster script tests).
