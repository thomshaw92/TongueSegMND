# Running LATS on a Slurm cluster

Three scripts run LATS over a BIDS dataset with the LATS Apptainer image, one Slurm array task per
run. Each script prints its options with `--help`.

1. `lats_make_lists.sh` finds one T1w image per session and writes the run lists:
   `longitudinal.tsv` for subjects with two or more sessions, `cross-sectional.tsv` for
   single-session runs, plus `excluded.tsv` and `summary.txt`.
   ```bash
   ./lats_make_lists.sh -b /path/to/bids -o lists
   ```
2. `lats_submit.sh` submits one list as an array job. Run it once per list.
   ```bash
   ./lats_submit.sh -l lists/longitudinal.tsv -i lats-tongue.sif
   ./lats_submit.sh -l lists/cross-sectional.tsv -i lats-tongue.sif -J lats-cross
   ```
3. `lats_task.sh` is the array task that `lats_submit.sh` submits; it is not run by hand.

Outputs go to `BIDS/derivatives/lats/longitudinal/sub-X/` and
`BIDS/derivatives/lats/cross-sectional/sub-X_ses-Y/` (layout: the LATS README). A run counts as done when its folder
has its `*_flags.json` (LATS writes it last), so resubmitting a list redoes only the runs that are missing, and
`lats_make_lists.sh --skip-done` lists only those.
A finished run whose sessions have changed is refused. Redo it alone, with `--tasks` and `--overwrite` added to the
LATS options after `--` (repeat the defaults there too): `--overwrite` applies to every line submitted, so a whole list
would be computed again.

After QA with the postproc-qa app, which writes `BIDS/derivatives/lats-qa/`, re-apply the corrected
template labels of the runs marked include, reusing each run's template and registrations:
```bash
./lats_make_lists.sh -b /path/to/bids -o qa_lists --qa /path/to/bids/derivatives/lats-qa
./lats_submit.sh -l qa_lists/longitudinal.tsv -i lats-tongue.sif --qa /path/to/bids/derivatives/lats-qa
```
and the same for `qa_lists/cross-sectional.tsv`. Give `lats_make_lists.sh --qa` the same options that made the original
lists (for example `--cross all` or `--cross-session`), or runs those options added are left out. A template included in
the app without a change needs no re-apply and is skipped. Each run keeps its original outputs in `details/pre_qa/` (a
later re-apply replaces the previous re-apply's outputs) and records the applied labels in `details/qa_applied.json`; a
run is redone only when its QA labels or QA record change. A run whose re-apply failed is redone by submitting again with
`--qa`; a submit without `--qa` refuses a folder that has been through QA.
