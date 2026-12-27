# Tongue segmentation post-processing QA

A web app for checking and correcting LATS segmentations, in Chrome or Edge. It runs in the
browser and does not upload images.

## Run

```
npm run serve
```

Then open http://localhost:8000, enter your initials and open a BIDS folder whose `derivatives/lats`
holds LATS outputs, or a folder with LATS runs up to two folders down, where each session's scan is found by the path LATS
recorded for it. If `derivatives/lats-qa/qa_scope.txt` exists in that folder (one run folder name per line), only
those runs are shown, in that order. The app has two streams, done in order.

1. **Templates**, one per run, in two steps:
   1. rate the template and each session's scan, with no labels shown;
   2. rate the labels, as LATS fixed them, and decide: include, edit by hand (in the app or in ITK-SNAP), or exclude. If the
      outline is right but the muscle labels are not, tick "Use the whole tongue only" (`tongue_only` in `qa.tsv`)
      and include it. The grey outlines number each piece of inferior longitudinal; to leave a fix for later, write
      what is wrong in the notes with those numbers and press "Needs a fix" (`decision` is `fix` in `qa.tsv`).
      "Midline" holds the controls that move the midline, and opens by itself when LATS flagged genioglossus off the
      midline or an asymmetric tongue.

   A template included without a change to its labels or midline (`unchanged` in `qa.tsv`) needs nothing more. Re-apply
   the changed ones with LATS (`--qa-labels`, or `lats_submit.sh --qa` on a cluster). LATS re-applies only templates
   marked include, and uses the midline saved with each one.
2. **Sessions**, which open once their template is included or, if it was changed, once LATS has re-applied it: rate how
   well the labels fit each session's scan, then include or exclude it. Every session must be checked; labels are not
   edited here. If a template is changed later, its sessions close until LATS re-applies it, and then need checking
   again.

Each step has an information button. Labels, a JSON record per item (ratings, midline, decision, rater and time) and
`qa.tsv` are written to `derivatives/lats-qa`, named after the image (`*_desc-qa_dseg.nii.gz`). Work is saved as you go;
reopening the folder resumes at the first unfinished item.

## Test

```
npm test
```

This regenerates the test fixtures first and needs Python 3 with numpy and nibabel.
