# LATS on a Slurm cluster

Scripts to run LATS on a BIDS dataset with the LATS Apptainer image. `--help` shows the options of each script.

## Run

Make the lists of runs:

```bash
./lats_make_lists.sh -b /path/to/bids -o lists
```

`longitudinal.tsv` has the people with two or more sessions, `cross-sectional.tsv` has the people with one, and `excluded.tsv` has what was left out and why.

Submit each list:

```bash
./lats_submit.sh -l lists/longitudinal.tsv -i lats-tongue.sif
./lats_submit.sh -l lists/cross-sectional.tsv -i lats-tongue.sif -J lats-cross
```

The results are in `derivatives/lats` in the BIDS folder, with the files listed in the [LATS README](../README.md#output).

If some runs failed, submit the same list again. Finished runs are skipped.

If there is a new scan for a finished run, that run has to start again. Make the lists again and submit only its line, here line 7:

```bash
./lats_submit.sh -l lists/longitudinal.tsv -i lats-tongue.sif --tasks 7 -- -M T1w -n --prior-refine --overwrite
```

Do not leave out `--tasks`, or every run on the list is deleted and run again.

## After QA

The [QA app](../postproc-qa/README.md) saves the corrected labels in `derivatives/lats-qa`. Make the lists with the same options as before plus `--qa`, and submit them:

```bash
./lats_make_lists.sh -b /path/to/bids -o qa_lists --qa /path/to/bids/derivatives/lats-qa
./lats_submit.sh -l qa_lists/longitudinal.tsv -i lats-tongue.sif --qa /path/to/bids/derivatives/lats-qa
./lats_submit.sh -l qa_lists/cross-sectional.tsv -i lats-tongue.sif --qa /path/to/bids/derivatives/lats-qa
```

Only templates that you changed and included are run. The earlier results are kept in `details/pre_qa/`.
