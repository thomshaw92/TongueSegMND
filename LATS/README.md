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
   `autofix_network` fixes the network's labels as below (`details/sst/network/`), each atlas is registered to the SST from an
   identity start, one thread per atlas and as many at once as the run has CPUs, and an atlas whose tongue overlaps
   the fixed network tongue at Dice below 0.5 is registered again from the network tongue's centre, and left out if
   it still misses. Each voxel then takes the class (background or a muscle) that maximises the network's probability
   to the power 1/1.5 times the kept atlases' votes (plus 0.01 each), so the atlases can add and remove tongue
   (`details/sst/sst_seg_refined.nii.gz`, per-atlas results in `details/sst/prior_refine.json`). Where the network has
   the muscles turned round (its line from the middle of superior longitudinal to the middle of genioglossus is over
   25° from the atlases'), the atlases alone name the muscles. The two still decide together what is tongue, but what
   the network calls genioglossus or inferior longitudinal above the tongue of most atlases gets probability 0, and
   `autofix` drops it at its probability cut. Such a run is flagged `network_turned`. If fewer than half the atlases
   are kept, the network's own labels go on to `autofix` instead and the run is flagged `atlas_failed`, which the QA app
   shows as a likely exclusion. A run with a retried or left-out atlas is flagged (`atlas_retried`, `atlas_dropped`),
   and `<run>_flags.json` records how much tongue the atlas step removed and added against the network with the fixes.
   `autofix` then corrects the SST labels:
   - bias-corrects the SST within the tongue (N4);
   - makes superior longitudinal a cap over the whole dorsum (wherever vertical or genioglossus tops a column), keeps
     its outer 90% by depth, and moves any superior longitudinal lying underneath vertical to the muscles around it;
   - trims superior and inferior longitudinal surface voxels outside each muscle's own intensity band, superior
     longitudinal's measured before the cap (`--sl-trim-layers`, `--il-trim-layers`, `--trim-sd`);
   - moves inferior longitudinal that lies above superior longitudinal or in the top quarter of its coronal slice;
   - removes thick dark tongue joined to the outside (`--dark-sd`), measured on the bias-corrected SST, or on the SST
     itself with `--dark-on template`, where a dark front stays dark; dark pieces centred in the lowest 35% of the
     tongue's height stay, as the base of genioglossus is darker than the rest;
   - drops tongue below the tongue probability set by `--prob-cut` (0.99; 0 turns this off; the atlas step's
     probability with `--prior-refine`), then restores the superior longitudinal cap;
   - smooths the outline by 2 mm, removing voxels only, so no voxel changes muscle;
   - removes genioglossus at the side or top of the tongue, far in front of vertical or superior longitudinal, or further
     forward than both;
   - removes the outermost side voxel of vertical and superior longitudinal (`--no-side-shave` turns this off);
   - gives stray pieces to the label around them and keeps one connected tongue;
   - moves inferior longitudinal above superior longitudinal or in the top quarter of its coronal slice again;
   - restores the superior longitudinal cap, then makes superior longitudinal an even layer under the dorsum it covers:
     down to the depth that keeps its volume, with vertical below, so its underside follows the dorsum (the steep back
     and sides are left alone);
   - smooths the boundaries between the muscles by 1 mm, leaving the outline as it is;
   - makes genioglossus within 4 mm of superior longitudinal vertical, so vertical always lies between them;
   - makes vertical genioglossus where it lies below the genioglossus of its column, deeper than 1.25 times the usual
     depth of the vertical-genioglossus border and nearer genioglossus than the rest of vertical, so vertical does not
     hook under genioglossus;
   - again moves superior longitudinal lying underneath vertical and restores the cap, so the finished labels cover the
     dorsum;
   - keeps vertical, superior longitudinal and genioglossus in one piece each, and drops inferior longitudinal pieces
     under 50 mm³; what goes joins the muscles around it.

   Each session's warped labels get the stray-piece step too, but are not smoothed. `--no-autofix` skips autofix for both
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

Give one image per session, in acquisition order. Main flags: `--container`, `--pipeline`, `-R/--runtime`, `-M/--modality`, `-n/--n4`, `--denoise`, `--prior-refine`, `--no-autofix`, `--sl-trim-layers`, `--il-trim-layers`, `--trim-sd`, `--prob-cut`, `--dark-sd`, `--dark-on`, `--no-side-shave`, `--atlas-dir`, `-c/--plugin`, `-j/--n-procs`, `--no-jacobian`, `--no-shape`, `--no-qc`, `-b/--keep-tmp`, `--overwrite`, `--dry-run`, `--check-deps`.

## Outputs

The top level of the output folder holds the files most people need, named by the BIDS subject and session labels of
the inputs (`sub-X`, `ses-Y`; taken from `inputs.txt` in the folder when present, otherwise from the image names; the
session's position, `tp00`, when the names hold no session label). `<run>` is `sub-X`, or `sub-X_ses-Y` for a single
session.

- `<run>_volumes.csv`: per session and label, `sst_volume_mm3` (the template's label volume, in template space),
  `seg_volume_mm3` and `jac_volume_mm3` (in each session's native space).
- `<run>_change.csv` (two or more sessions): `jac_pct_change` is change from the first session;
  `logjac_pct_vs_template` is size against the template, not change.
- `<run>_sessions.csv`: per session, the head-level registration against the mean of the person's sessions
  (`head_scale`, `head_rotation_deg`, `head_shift_mm`), the template-to-session affine (`tongue_scale`;
  `tongue_rotation_deg` and its parts `tongue_tilt_up_deg`, front of the tongue up, `tongue_tilt_right_deg`, top to the
  right, `tongue_turn_left_deg`, front to the left; `tongue_shift_mm` and its parts `tongue_shift_right_mm`,
  `tongue_shift_front_mm`, `tongue_shift_up_mm`, in the template's space) and warp inside the template tongue (`warp_mean_mm`, `warp_p95_mm`,
  `warp_volume_ratio`), the template being the mean of the sessions, and image quality around the session's labels
  (`cnr`: median absolute difference between the tissue 1.5 to 4 mm around the tongue, smoothed by 1 mm, and the
  tongue's median intensity, in units of the tongue interior's robust SD; `edge_sharpness`: median intensity gradient on
  the tongue boundary per unit of that difference, 1/mm; `cv_<muscle>`: robust coefficient of variation inside each
  muscle; `tongue_in_scan`). `tongue_scale` and `warp_*` are part of the measured volume change. In a run of two
  or more sessions, a session whose tongue is shifted more than 5 mm or rotated more than 2.25 degrees from the
  template, or whose mean warp exceeds 2 mm, is flagged `position_tpNN`: its tongue or jaw position may differ from the
  other sessions.
- `<run>_flags.json`: provisional checks of the run. `dark_tongue` marks a run where the dark cut at 2 SD, measured on
  the SST itself, would remove more than 5% of the final tongue (`dark_tongue_pct`); the QA app offers that cut.
- `<run>_template.nii.gz` and `<run>_template_labels.nii.gz`: the template and its final labels.
- `sub-X_ses-Y_labels.nii.gz`: the labels in each session's native space.
- `qc/sub-X_ses-Y.png`: a QC montage per session.
- `work.zip`: the working files of `details/intermediate/` (including the template-to-session registrations), zipped
  after a successful run; a re-apply unzips it.

`details/` holds everything else: `lats_run.json` (run configuration), `labels.txt` (label ids and names), `sst/` (the
template, its tongue bias-corrected copy, its segmentation and the fixed `sst_seg_autofix.nii.gz`; with
`--prior-refine` also the network with the fixes in `network/`, the atlas step's labels `sst_seg_refined.nii.gz`,
probabilities `sst_seg_atlas_probs.nii.gz`, votes `atlas_votes.nii.gz` and per-atlas results `prior_refine.json`;
left and right are split at the template's mirror-symmetry plane, recorded in `midline.json`), `labels/` and
`labels_lateral/` (labels in each session's native space, by session position), `jacobian/`, `shape/` (descriptors and
template meshes), `stats/` (`volumes.csv`, `longitudinal.csv`, `shape.csv`, `asymmetry.csv`), `qc/` (montages, QC
images and labels, `flags.json`) and `intermediate/enhance_crop/` (each session's cropped tongue).

After QA, `lats -o <run> --qa-labels <corrected template labels> <images>` re-applies the corrections to every session,
reusing the run's template and registrations; the original run's outputs move to `details/pre_qa/`, and a later
re-apply replaces the previous re-apply's outputs. `lats -o <run> --refix <images>` does the same with the automatic
fixes of this LATS version run again on the run's unfixed template labels, after renaming the muscles of a turned
network from the saved atlas votes (the labels from before go to `details/pre_qa/` as well). A full run refuses a folder
that has been through QA; give it a new `-o`. A full run also refuses a folder that holds a finished run unless given
`--overwrite`, which first deletes that run's outputs.

`python -m lats.arrange <run>...` lays out finished runs again, and moves a finished run from an older LATS, which kept
everything at the top level, into this layout, measuring the session metrics if the run has none (the sessions' images
must be readable at the paths in `details/lats_run.json` for the image quality columns).

## Fixing labels from another segmentation

`autofix` also runs on its own, on one image and its labels on the same grid, labelled 1 vertical, 2 superior
longitudinal, 3 inferior longitudinal and 4 genioglossus:

```bash
python -c "from lats.nodes.autofix import _autofix; _autofix('labels.nii.gz', 'T1w.nii.gz', 'out')"
```

or in the container, from the folder holding both images:

```bash
docker run --rm --platform linux/amd64 -v "$PWD":/data --entrypoint python lats-tongue:amd64 -c "from lats.nodes.autofix import _autofix; _autofix('/data/labels.nii.gz', '/data/T1w.nii.gz', '/data/out')"
```

`out/sst_seg_autofix.nii.gz` holds the fixed labels and `out/autofix.json` the voxels each step changed. The steps
were tuned on 1 mm isotropic tongue crops. The probability cut is off, as it needs the segmenter's probabilities.

## Tests

Run `pip install -e ".[dev]"`, then `pytest`. Tests that need ANTs skip without it; `LATS_REQUIRE_ANTS=1` makes them fail instead (it also
requires bash 4.4 for the cluster script tests).
