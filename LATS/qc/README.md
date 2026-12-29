# Tongue-QC

App to rate the MRI and the segmentation of each scan from 1 to 5, two key presses per scan. It works on the output of the tongue segmentation pipeline. The scales are from [Shaw et al. 2025](https://doi.org/10.1016/j.compbiomed.2025.110824) and are in [`TONGUE_QC_SCALE.md`](TONGUE_QC_SCALE.md).

## Install

```bash
pip install -r requirements.txt
```

## Build

```bash
python build_tongue_qc.py --root <study> --out <build>
```

`--root` can be a study, a derivatives folder, a folder of scans or one scan. `--zip` also makes a zip to send to another rater, and `--help` shows the other options.

## Rate

```bash
cd <build>
python qc_serve.py
```

This opens the app in your browser. The keys are listed there.

## Output

Your ratings are saved as you go in `tongue_qc_ratings.csv`, one row per scan:

```text
schema_version, scan_id, sub, ses, space, mri_quality, seg_quality, mri_disposition, seg_disposition,
touched, notes, tooth_artefact, tooth_affects_volume, tooth_affects_shape, rater, rated_at, order
```

## Tests

```bash
pytest
```
