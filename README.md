# TongueSegMND

Exploring tongue segmentation in MND patients. Segmentation, data wrangling, analysis.

- [`LATS/`](LATS/README.md): segments the tongue muscles on MRI and measures how they change between sessions
  - [`LATS/postproc-qa/`](LATS/postproc-qa/README.md): browser app to check the LATS labels and fix them by hand
  - [`LATS/qc/`](LATS/qc/README.md): app to rate MRI and segmentation quality from 1 to 5
  - [`LATS/hpc/`](LATS/hpc/README.md): scripts to run LATS on a Slurm cluster
- `SciData-paper-code/`: code for the [tongue MRI dataset paper](https://doi.org/10.1038/s41597-025-05092-8)
- `2025-CIBM-paper-code/`: code for the [tongue segmentation paper](https://doi.org/10.1016/j.compbiomed.2025.110824)
- `stats/`: analysis of tongue volumes in MND
- `utils/`: helper scripts

The analysis scripts read their data from `$TONGUE_ROOT` and write to `$TONGUE_OUT`. The data are not in this repository.
