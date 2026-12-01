import { test } from 'node:test';
import assert from 'node:assert';
import { readFileSync } from 'node:fs';
import * as Q from '../../web/js/qa.js';

const tree = {
  'derivatives/lats/longitudinal': ['sub-01/', 'sub-02/', 'notes.txt'],
  'derivatives/lats/longitudinal/sub-01/sst': ['T_template0.nii.gz', 'sst_seg.nii.gz', 'sst_seg_refined.nii.gz', 'sst_seg_autofix.nii.gz', 'T_template0_tongueN4.nii.gz', 'sst_seg_tongue_prob.nii.gz', 'midline.json'],
  'derivatives/lats/longitudinal/sub-01/qc': ['flags.json'],
  'derivatives/lats/longitudinal/sub-01/pre_qa': ['midline.json'],
  'derivatives/lats/cross-sectional/sub-03_ses-01': ['sst/', 'qa_applied.json'],
  'derivatives/lats/longitudinal/sub-02/sst': ['sst_seg.nii.gz'],
  'derivatives/lats/cross-sectional': ['sub-03_ses-01/'],
  'derivatives/lats/cross-sectional/sub-03_ses-01/sst': ['T_template0.nii.gz', 'sst_seg.nii.gz'],
};
const runs = {
  'derivatives/lats/longitudinal/sub-01/lats_run.json': { timepoints: [
    { index: 0, image: '/in/sub-01_ses-01_acq-mp2rage_T1w.nii.gz' }, { index: 1, image: '/in/sub-01_ses-2_T1w.nii.gz' }] },
  'derivatives/lats/cross-sectional/sub-03_ses-01/lats_run.json': { timepoints: [{ index: 0, image: '/x/sub-03_ses-01_T1w.nii.gz' }] },
  'derivatives/lats/cross-sectional/sub-03_ses-01/qa_applied.json': { sha256: 'L3', sidecar_sha256: 'S3' },
};
const QA3 = 'derivatives/lats-qa/sub-03/ses-01/anat/sub-03_ses-01_space-sst_desc-qa_dseg';
const sha = async (p) => ({ [QA3 + '.nii.gz']: 'L3', [QA3 + '.json']: 'S3', 'derivatives/lats/cross-sectional/sub-03_ses-01/labels/tp00.nii.gz': 'T3' })[p.join('/')] || null;
const list = async (p) => (tree[p.join('/')] || []).map(n => ({ name: n.replace(/\/$/, ''), kind: n.endsWith('/') ? 'directory' : 'file' }));
const readJson = async (p) => runs[p.join('/')] || null;

test('names follow BIDS and the image', () => {
  assert.strictEqual(Q.labelsName('sub-01_ses-01_acq-mp2rage_T1w.nii.gz'), 'sub-01_ses-01_acq-mp2rage_desc-qa_dseg.nii.gz');
  assert.strictEqual(Q.templateLabelsName('sub-01'), 'sub-01_space-sst_desc-qa_dseg.nii.gz');
  assert.strictEqual(Q.templateLabelsName('sub-03', 'ses-01'), 'sub-03_ses-01_space-sst_desc-qa_dseg.nii.gz');
  assert.strictEqual(Q.sidecarName('a_desc-qa_dseg.nii.gz'), 'a_desc-qa_dseg.json');
});

test('discover finds templates and sessions, skips incomplete runs', async () => {
  const items = await Q.discover(list, readJson, sha);
  assert.deepStrictEqual(items.map(i => `${i.pass}:${i.id}`),
    ['template:sub-01', 'session:sub-01_ses-01', 'session:sub-01_ses-2', 'template:sub-03_ses-01', 'session:sub-03_ses-01_single']);
  const t = items[0];
  assert.strictEqual(t.labelsIn.at(-1), 'sst_seg_refined.nii.gz', 'the untrimmed labels, so the app can redo the fixes');
  assert.strictEqual(t.image.at(-1), 'T_template0.nii.gz', 'raters see the ordinary template');
  assert.strictEqual(t.fixImage.at(-1), 'T_template0_tongueN4.nii.gz', 'the fixes use the tongue-N4 image');
  assert.strictEqual(items[3].fixImage, null);
  assert.strictEqual(items[3].image.at(-1), 'T_template0.nii.gz');
  assert.strictEqual(t.prob.at(-1), 'sst_seg_tongue_prob.nii.gz', 'tongue probability map for the confidence cut');
  assert.strictEqual(items[3].prob, null);
  assert.deepStrictEqual(t.midline, ['derivatives', 'lats', 'longitudinal', 'sub-01', 'pre_qa', 'midline.json'], 'the original LATS plane, not a re-applied one');
  assert.deepStrictEqual(t.qaFolder, ['derivatives', 'lats-qa', 'sub-01', 'anat']);
  const s = items[2];
  assert.deepStrictEqual(s.image, ['sub-01', 'ses-2', 'anat', 'sub-01_ses-2_T1w.nii.gz']);
  assert.strictEqual(s.labelsIn.at(-1), 'tp01.nii.gz');
  assert.strictEqual(s.labels, 'sub-01_ses-2_desc-qa_dseg.nii.gz');
  assert.deepStrictEqual(items[3].qaFolder, ['derivatives', 'lats-qa', 'sub-03', 'ses-01', 'anat']);
  assert.deepStrictEqual([s.applied, items[4].applied, items[4].appliedSha], [false, true, 'L3 S3']);
  assert.deepStrictEqual([items[1].labelsIn.at(-1), s.labelsInSha, items[4].labelsInSha], ['tp00.nii.gz', null, 'T3'], 'hash of the session labels LATS wrote');
  assert.ok(Q.TSV_COLUMNS.includes('applied_sha256') && Q.TSV_COLUMNS.includes('labels_in_sha256'));
  const edited = await Q.discover(list, readJson, async (p) => (p.at(-1).endsWith('.json') ? 'S3' : 'L3 edited'));
  assert.deepStrictEqual([edited[4].applied, edited[4].appliedSha], [false, null], 'labels changed since LATS re-applied them');
  assert.deepStrictEqual(t.sessions.map(x => x.id), ['sub-01_ses-01', 'sub-01_ses-2'], 'the template knows its sessions');
  assert.deepStrictEqual(items[3].sessions, [items[4]]);
  assert.deepStrictEqual(t.flags, ['derivatives', 'lats', 'longitudinal', 'sub-01', 'qc', 'flags.json']);
  assert.strictEqual(items[3].flags, null);
  assert.strictEqual(Q.likelyExclude(['atlas_retried', 'atlas_failed']), 'atlas step failed');
  assert.strictEqual(Q.likelyExclude(['atlas_retried']), null);
  assert.strictEqual(Q.likelyExclude(undefined), null);
  const html = readFileSync(new URL('../../web/index.html', import.meta.url), 'utf8');
  for (const reason of Object.values(Q.LIKELY_EXCLUDE)) assert.ok(html.includes(`<option>${reason}</option>`), `exclusion reason offered: ${reason}`);
  assert.strictEqual(items[4].labels, 'sub-03_ses-01_desc-qasingle_dseg.nii.gz');
});

test('sessions take their BIDS names from inputs.txt when LATS recorded resolved symlinks', async () => {
  const raw = { ...runs, 'derivatives/lats/longitudinal/sub-01/lats_run.json': { timepoints: [
    { index: 0, image: '/raw/a/T1.nii.gz' }, { index: 1, image: '/raw/b/T1.nii.gz' }] } };
  const read = async (p) => raw[p.join('/')] || null, sub01 = (items) => items.filter(i => i.pass === 'session' && i.sub === 'sub-01');
  const given = '/bids/sub-01/ses-01/anat/sub-01_ses-01_T1w.nii.gz\n/bids/sub-01/ses-02/anat/sub-01_ses-02_T1w.nii.gz\n';
  const named = await Q.discover(list, read, sha, async (p) => (p.join('/') === 'derivatives/lats/longitudinal/sub-01/inputs.txt' ? given : null));
  assert.deepStrictEqual(sub01(named).map(i => i.image.join('/')), ['sub-01/ses-01/anat/sub-01_ses-01_T1w.nii.gz', 'sub-01/ses-02/anat/sub-01_ses-02_T1w.nii.gz']);
  assert.deepStrictEqual(sub01(await Q.discover(list, read, sha)).length, 0, 'without inputs.txt the raw names give no sessions');
  const short = await Q.discover(list, read, sha, async (p) => (p.at(-1) === 'inputs.txt' ? given.split('\n')[0] : null));
  assert.deepStrictEqual(sub01(short).map(i => i.ses), ['ses-01'], 'a line missing from inputs.txt falls back to the recorded name');
});

test('records, tsv and resume', async () => {
  const items = await Q.discover(list, readJson, sha);
  let r = Q.newRecord(items[0]);
  r = Q.touch({ ...r, mri_quality: 4, seg_quality_final: 4, status: 'done', decision: 'include', notes: 'tab\there',
    options_changed: 'slTrim=3; mirror=on', midline: { mode: 'lats', shift_mm: 1.5, yaw_deg: -4, roll_deg: 0 } }, 'TS', 'save', new Date('2026-11-11T09:00:00Z'));
  assert.strictEqual(r.rater, 'TS'); assert.strictEqual(r.updated, '2026-11-11T09:00:00.000Z'); assert.strictEqual(r.history.length, 1);
  const lines = Q.toTsv([r]).trim().split('\n');
  assert.strictEqual(lines[0].split('\t').length, Q.TSV_COLUMNS.length);
  const row = Object.fromEntries(Q.TSV_COLUMNS.map((c, i) => [c, lines[1].split('\t')[i]]));
  assert.strictEqual(row.mri_disposition, 'Pass'); assert.strictEqual(row.seg_disposition, 'Pass'); assert.strictEqual(row.notes, 'tab here');
  assert.strictEqual(row.exclude_reason, 'n/a');
  assert.deepStrictEqual([row.options_changed, row.midline_mode, row.midline_shift_mm, row.midline_yaw_deg, row.midline_roll_deg],
    ['slTrim=3; mirror=on', 'lats', '1.5', '-4', '0']);
  assert.ok(!Q.TSV_COLUMNS.includes('seg_quality_raw'), 'labels are rated once, after the fixes');
  const recs = { 'template:sub-01': r };
  assert.strictEqual(Q.nextToDo(items, recs), 1);
  assert.strictEqual(Q.nextToDo(items, recs, 4), 1);
  const all = Object.fromEntries(items.map(i => [i.pass + ':' + i.id, { status: 'done' }]));
  assert.strictEqual(Q.nextToDo(items, all), -1);
});

test('a template is reopened when LATS rewrites its image or starting labels', async () => {
  const hashed = async (p) => (p.at(-2) === 'sst' ? `H:${p.at(-1)}` : sha(p));
  const t = (await Q.discover(list, readJson, hashed))[0];
  assert.deepStrictEqual([t.templateSha, t.labelsInSha], ['H:T_template0.nii.gz', 'H:sst_seg_refined.nii.gz'], 'the files re-apply hashes');
  const r = { status: 'done', template_sha256: t.templateSha, labels_in_sha256: t.labelsInSha };
  assert.deepStrictEqual([Q.stale(t, r), Q.stale(t, { status: 'done' })], [false, false], 'records without hashes stay done');
  assert.ok(Q.stale(t, { ...r, template_sha256: 'old' }) && Q.stale(t, { ...r, status: 'in progress', labels_in_sha256: 'old' }));
  assert.ok(!Q.stale({ ...t, templateSha: null, labelsInSha: null }, r), 'a file that could not be read is not a change');
});
