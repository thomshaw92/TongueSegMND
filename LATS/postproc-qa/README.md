# Tongue QA

Browser app to check LATS segmentations and fix them by hand. Needs Chrome or Edge. Your images are not uploaded.

## Run

```bash
npm run serve
```

Open http://localhost:8000, enter your initials and open the BIDS folder that has `derivatives/lats` in it. A folder of LATS runs also works.

1. Templates: rate the scans, rate the labels, then include the template, edit it or exclude it.
2. If you changed a template, run LATS on it again to update its sessions, with `lats --qa-labels` ([LATS README](../README.md#after-qa)) or `lats_submit.sh --qa` ([on a cluster](../hpc/README.md#after-qa)).
3. Sessions: check the labels on each scan, then include or exclude it. If you change the template again, its sessions need checking again.

The `i` buttons explain each step. Everything is saved as you go, so you can stop and come back later.

To check only some runs, list their folder names in `derivatives/lats-qa/qa_scope.txt`, one per line.

## Output

The labels and `qa.tsv` are in `derivatives/lats-qa`. `qa.tsv` has a row for each template and session with your ratings, notes and decision:

- `decision`: `include`, `exclude`, or `fix` if you pressed "Needs a fix" to leave it for later
- `tongue_only`: the outline is right but the muscles are not, so use the whole tongue only
- `unchanged`: included as LATS made it, so there is nothing to run again

## Test

```bash
npm test
```

Needs Python 3 with numpy and nibabel.
