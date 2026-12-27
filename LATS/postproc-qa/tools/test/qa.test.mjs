import { test } from 'node:test';
import assert from 'node:assert';
import { readFileSync } from 'node:fs';
import * as Q from '../../web/js/qa.js';

const L = 'derivatives/lats/longitudinal/sub-01', C = 'derivatives/lats/cross-sectional/sub-03_ses-01';
const tree = {
  'derivatives/lats/longitudinal': ['sub-01/', 'sub-02/', 'sub-04/', 'notes.txt'],
  [L]: ['details/', 'qc/', 'inputs.txt', 'work.zip', 'sub-01_flags.json', 'sub-01_template.nii.gz', 'sub-01_template_labels.nii.gz',
    'sub-01_ses-01_labels.nii.gz', 'sub-01_ses-2_labels.nii.gz', 'sub-01_volumes.csv'],
  [`${L}/details/sst`]: ['T_template0.nii.gz', 'sst_seg.nii.gz', 'sst_seg_refined.nii.gz', 'sst_seg_autofix.nii.gz', 'T_template0_tongueN4.nii.gz', 'sst_seg_tongue_prob.nii.gz', 'autofix.json', 'midline.json'],
  [`${L}/details/pre_qa`]: ['midline.json'],
  'derivatives/lats/longitudinal/sub-02': ['details/'],
  'derivatives/lats/longitudinal/sub-02/details/sst': ['sst_seg.nii.gz'],
  'derivatives/lats/longitudinal/sub-04': ['sst/', 'qc/', 'lats_run.json'],
  'derivatives/lats/longitudinal/sub-04/sst': ['T_template0.nii.gz', 'sst_seg.nii.gz'],
  'derivatives/lats/cross-sectional': ['sub-03_ses-01/'],
  [C]: ['details/', 'sub-03_ses-01_template.nii.gz', 'sub-03_ses-01_labels.nii.gz'],
  [`${C}/details`]: ['sst/', 'qa_applied.json'],
  [`${C}/details/sst`]: ['T_template0.nii.gz', 'sst_seg.nii.gz', 'qa_labels.nii.gz'],
};
const runs = {
  [`${L}/details/lats_run.json`]: { timepoints: [
    { index: 0, image: '/in/sub-01_ses-01_acq-mp2rage_T1w.nii.gz' }, { index: 1, image: '/in/sub-01_ses-2_T1w.nii.gz' }] },
  [`${C}/details/lats_run.json`]: { timepoints: [{ index: 0, image: '/x/sub-03_ses-01_T1w.nii.gz' }] },
  [`${C}/details/qa_applied.json`]: { sha256: 'L3', sidecar_sha256: 'S3' },
  [`${L}/sub-01_flags.json`]: { flags: [], session_names: { tp00: 'ses-01', tp01: 'ses-2' } },
};
const QA3 = 'derivatives/lats-qa/sub-03/ses-01/anat/sub-03_ses-01_space-sst_desc-qa_dseg';
const sha = async (p) => ({ [QA3 + '.nii.gz']: 'L3', [QA3 + '.json']: 'S3', [`${C}/sub-03_ses-01_labels.nii.gz`]: 'T3' })[p.join('/')] || null;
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
  assert.deepStrictEqual(t.image, ['derivatives', 'lats', 'longitudinal', 'sub-01', 'sub-01_template.nii.gz'], 'raters see the ordinary template');
  assert.deepStrictEqual(t.labelsIn.slice(-3), ['details', 'sst', 'sst_seg_refined.nii.gz']);
  assert.strictEqual(t.fixImage.at(-1), 'T_template0_tongueN4.nii.gz', 'the fixes use the tongue-N4 image');
  assert.strictEqual(items[3].fixImage, null);
  assert.strictEqual(items[3].image.at(-1), 'sub-03_ses-01_template.nii.gz');
  assert.strictEqual(t.prob.at(-1), 'sst_seg_tongue_prob.nii.gz', 'tongue probability map for the confidence cut');
  assert.strictEqual(items[3].prob, null);
  assert.deepStrictEqual(t.midline, ['derivatives', 'lats', 'longitudinal', 'sub-01', 'details', 'pre_qa', 'midline.json'], 'the original LATS plane, not a re-applied one');
  assert.deepStrictEqual(t.qaFolder, ['derivatives', 'lats-qa', 'sub-01', 'anat']);
  const s = items[2];
  assert.deepStrictEqual(s.image, ['sub-01', 'ses-2', 'anat', 'sub-01_ses-2_T1w.nii.gz']);
  assert.deepStrictEqual(s.labelsIn, ['derivatives', 'lats', 'longitudinal', 'sub-01', 'sub-01_ses-2_labels.nii.gz']);
  assert.strictEqual(s.labels, 'sub-01_ses-2_desc-qa_dseg.nii.gz');
  assert.deepStrictEqual(items[3].qaFolder, ['derivatives', 'lats-qa', 'sub-03', 'ses-01', 'anat']);
  assert.deepStrictEqual([s.applied, items[4].applied, items[4].appliedSha], [false, true, 'L3 S3']);
  assert.deepStrictEqual([items[1].labelsIn.at(-1), s.labelsInSha, items[4].labelsInSha], ['sub-01_ses-01_labels.nii.gz', null, 'T3'], 'hash of the session labels LATS wrote');
  assert.ok(Q.TSV_COLUMNS.includes('applied_sha256') && Q.TSV_COLUMNS.includes('labels_in_sha256'));
  const edited = await Q.discover(list, readJson, async (p) => (p.at(-1).endsWith('.json') ? 'S3' : 'L3 edited'));
  assert.deepStrictEqual([edited[4].applied, edited[4].appliedSha], [false, null], 'labels changed since LATS re-applied them');
  assert.deepStrictEqual([t.edited, items[3].edited, edited[3].edited.at(-1)], [null, null, 'qa_labels.nii.gz'], 'labels applied from elsewhere open as hand edits');
  assert.deepStrictEqual(t.sessions.map(x => x.id), ['sub-01_ses-01', 'sub-01_ses-2'], 'the template knows its sessions');
  assert.deepStrictEqual(items[3].sessions, [items[4]]);
  assert.deepStrictEqual(t.flags, ['derivatives', 'lats', 'longitudinal', 'sub-01', 'sub-01_flags.json']);
  assert.strictEqual(items[3].flags, null);
  assert.strictEqual(Q.likelyExclude(['atlas_retried', 'atlas_failed']), 'atlas step failed');
  assert.strictEqual(Q.likelyExclude(['atlas_retried']), null);
  assert.strictEqual(Q.likelyExclude(undefined), null);
  assert.deepStrictEqual([items[1].tp, s.tp], [0, 1], 'sessions know their position in the run');
  assert.deepStrictEqual([Q.positionDiffers(['position_tp01'], 1), Q.positionDiffers(['position_tp01'], 0), Q.positionDiffers(null, 1)], [true, false, false]);
  const html = readFileSync(new URL('../../web/index.html', import.meta.url), 'utf8');
  for (const reason of Object.values(Q.LIKELY_EXCLUDE)) assert.ok(html.includes(`<option>${reason}</option>`), `exclusion reason offered: ${reason}`);
  assert.ok(html.includes('<option>tongue or jaw position differs from the other sessions</option>'));
  assert.strictEqual(items[4].labels, 'sub-03_ses-01_desc-qasingle_dseg.nii.gz');
});

test('sessions take their BIDS names from inputs.txt when LATS recorded resolved symlinks', async () => {
  const raw = { ...runs, [`${L}/details/lats_run.json`]: { timepoints: [
    { index: 0, image: '/raw/a/T1.nii.gz' }, { index: 1, image: '/raw/b/T1.nii.gz' }] } };
  const read = async (p) => raw[p.join('/')] || null, sub01 = (items) => items.filter(i => i.pass === 'session' && i.sub === 'sub-01');
  const given = '/bids/sub-01/ses-01/anat/sub-01_ses-01_T1w.nii.gz\n/bids/sub-01/ses-2/anat/sub-01_ses-2_T1w.nii.gz\n';
  const named = await Q.discover(list, read, sha, async (p) => (p.join('/') === 'derivatives/lats/longitudinal/sub-01/inputs.txt' ? given : null));
  assert.deepStrictEqual(sub01(named).map(i => i.image.join('/')), ['sub-01/ses-01/anat/sub-01_ses-01_T1w.nii.gz', 'sub-01/ses-2/anat/sub-01_ses-2_T1w.nii.gz']);
  assert.deepStrictEqual(sub01(await Q.discover(list, read, sha)).map(i => i.id), ['sub-01_ses-01', 'sub-01_ses-2'], 'without inputs.txt: the names LATS gave');
  const short = await Q.discover(list, read, sha, async (p) => (p.at(-1) === 'inputs.txt' ? given.split('\n')[0] : null));
  assert.deepStrictEqual(sub01(short).map(i => `${i.ses} ${i.image.at(-1)}`), ['ses-01 sub-01_ses-01_T1w.nii.gz', 'ses-2 T1.nii.gz'], 'a line missing from inputs.txt falls back to the recorded name');
});

test('session labels follow the names LATS recorded, not a guess from the image', async () => {
  const tree2 = { ...tree, [L]: [...tree[L].filter(n => !n.endsWith('_labels.nii.gz') || n.includes('template')), 'sub-01_tp00_labels.nii.gz', 'sub-01_tp01_labels.nii.gz'] };
  const list2 = async (p) => (tree2[p.join('/')] || []).map(n => ({ name: n.replace(/\/$/, ''), kind: n.endsWith('/') ? 'directory' : 'file' }));
  const same = '/sub-01_ses-01_T1w.nii.gz', twice = { timepoints: [{ index: 0, image: '/a' + same }, { index: 1, image: '/b' + same }] };
  const read2 = async (p) => ({ ...runs, [`${L}/details/lats_run.json`]: twice, [`${L}/sub-01_flags.json`]: { session_names: { tp00: 'tp00', tp01: 'tp01' } } })[p.join('/')] || null;
  const s01 = (await Q.discover(list2, read2, sha)).filter(i => i.pass === 'session' && i.sub === 'sub-01');
  assert.deepStrictEqual(s01.map(i => i.labelsIn.at(-1)), ['sub-01_tp00_labels.nii.gz', 'sub-01_tp01_labels.nii.gz']);
  assert.deepStrictEqual([s01.map(i => i.id), new Set(s01.map(i => [...i.qaFolder, i.sidecar].join('/'))).size], [['sub-01_tp00', 'sub-01_tp01'], 2], 'two images of one session: two records');
});

test('a template opens with the labels LATS fixed and the settings LATS used', async () => {
  const t = (await Q.discover(list, readJson, sha))[0];
  assert.deepStrictEqual([t.auto, t.madeWith].map(p => p.slice(-3).join('/')), ['details/sst/sst_seg_autofix.nii.gz', 'details/sst/autofix.json']);
  const made = { sl_trim_layers: 1, il_trim_layers: 4, trim_sd: 1.5, prob_cut: 0.9, dark_sd: 2, side_shave: false, dark_on: 'template' };
  assert.deepStrictEqual(Q.runSettings({ ...made, smooth_mm: 2 }), { slTrim: 1, ilTrim: 4, trimSd: 1.5, probCut: 0.9, darkSd: 2, shave: false, darkOnTemplate: true });
  assert.deepStrictEqual([Q.runSettings({ dark_on: 'n4' }), Q.runSettings(undefined)], [{ darkOnTemplate: false }, {}], 'an older run: the rest stays as the app has it');
  const lats = readFileSync(new URL('../../../lats/nodes/autofix.py', import.meta.url), 'utf8');
  for (const k of Object.keys(made)) assert.ok(lats.includes(`"${k}": `), `LATS writes ${k}`);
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
  const hashed = async (p) => (['sub-01_template.nii.gz', 'sst_seg_refined.nii.gz'].includes(p.at(-1)) ? `H:${p.at(-1)}` : sha(p));
  const t = (await Q.discover(list, readJson, hashed))[0];
  assert.deepStrictEqual([t.templateSha, t.labelsInSha], [undefined, undefined], 'discover reads no template image');
  await Q.hashTemplate(t, hashed);
  assert.deepStrictEqual([t.templateSha, t.labelsInSha], ['H:sub-01_template.nii.gz', 'H:sst_seg_refined.nii.gz'], 'the files re-apply hashes');
  const r = { status: 'done', template_sha256: t.templateSha, labels_in_sha256: t.labelsInSha };
  assert.deepStrictEqual([Q.stale(t, r), Q.stale(t, { status: 'done' })], [false, false], 'records without hashes stay done');
  assert.ok(Q.stale(t, { ...r, template_sha256: 'old' }) && Q.stale(t, { ...r, status: 'in progress', labels_in_sha256: 'old' }));
  assert.ok(!Q.stale({ ...t, templateSha: null, labelsInSha: null }, r), 'a file that could not be read is not a change');
});

test('runs found two folders down, images found by the longest tail of the recorded path', async () => {
  const P = 'archive/runs/longitudinal/sub-01', F = { ...runs };
  F[`${P}/details/lats_run.json`] = { timepoints: [
    { index: 0, image: '/cluster/u/scans/A_1/raw.nii.gz' }, { index: 1, image: '/cluster/u/scans/A_2/raw.nii.gz' }] };
  F[`${P}/sub-01_flags.json`] = runs[`${L}/sub-01_flags.json`];
  const t = { '': ['scans/', 'A_1/', 'archive/', 'sub-01/'], scans: ['A_1/', 'A_2/'], archive: ['runs/'], 'sub-01': ['ses-2/'],
    'archive/runs': ['longitudinal/'], 'archive/runs/longitudinal': ['sub-01/'], [P]: tree[L],
    [`${P}/details/sst`]: tree[`${L}/details/sst`], 'scans/A_1': ['raw.nii.gz'], 'A_1': ['raw.nii.gz'],
    'sub-01/ses-2/anat': ['sub-01_ses-2_T1w.nii.gz'], 'scans/A_2': ['raw.nii.gz'] };
  const lst = async (p) => (t[p.join('/')] || []).map(n => ({ name: n.replace(/\/$/, ''), kind: n.endsWith('/') ? 'directory' : 'file' }));
  const given = '/b/sub-01_ses-01_T1w.nii.gz\n/b/sub-01_ses-2_T1w.nii.gz\n';
  const items = await Q.discover(lst, async (p) => F[p.join('/')] || null, sha, async (p) => (p.at(-1) === 'inputs.txt' ? given : null));
  assert.deepStrictEqual(items.map(i => `${i.pass}:${i.id}`), ['template:sub-01', 'session:sub-01_ses-01', 'session:sub-01_ses-2']);
  assert.deepStrictEqual(items[0].image, [...P.split('/'), 'sub-01_template.nii.gz']);
  assert.deepStrictEqual(items[1].image, ['scans', 'A_1', 'raw.nii.gz'], 'longest existing tail, not A_1/raw.nii.gz');
  assert.deepStrictEqual(items[2].image, ['sub-01', 'ses-2', 'anat', 'sub-01_ses-2_T1w.nii.gz'], 'a BIDS image comes first');
  assert.deepStrictEqual(items[0].qaFolder, ['derivatives', 'lats-qa', 'sub-01', 'anat'], 'QA output stays in derivatives/lats-qa');
  const none = await Q.discover(lst, async (p) => ({ ...F, [`${P}/details/lats_run.json`]: { timepoints: [{ index: 0, image: '/gone/x.nii.gz' }] } })[p.join('/')] || null, sha,
    async (p) => (p.at(-1) === 'inputs.txt' ? given : null));
  assert.deepStrictEqual(none[1].image, ['sub-01', 'ses-01', 'anat', 'sub-01_ses-01_T1w.nii.gz'], 'no image anywhere: the BIDS path, as before');
});

test('an optional scope list keeps only the listed runs and their sessions, in its order', async () => {
  const items = await Q.discover(list, readJson, sha);
  assert.strictEqual(Q.inScope(items, null), items, 'no list: every run');
  assert.deepStrictEqual(Q.inScope(items, 'sub-03_ses-01\r\n\n').map(i => `${i.pass}:${i.id}`), ['template:sub-03_ses-01', 'session:sub-03_ses-01_single']);
  assert.deepStrictEqual(Q.inScope(items, ' sub-01 \nsub-99\n').map(i => i.id), ['sub-01', 'sub-01_ses-01', 'sub-01_ses-2']);
  assert.deepStrictEqual(Q.inScope(items, 'sub-03_ses-01\nsub-01\n').map(i => i.id), ['sub-03_ses-01', 'sub-01', 'sub-03_ses-01_single', 'sub-01_ses-01', 'sub-01_ses-2']);
  assert.deepStrictEqual(Q.inScope(items, 'sub-01_ses-01\n'), [], 'session ids are not run names');
  assert.deepStrictEqual(Q.SCOPE_FILE, ['derivatives', 'lats-qa', 'qa_scope.txt']);
});

test('dental artefact: a record field, a qa.tsv column, a checkbox and an exclusion reason', async () => {
  const items = await Q.discover(list, readJson, sha);
  const r = Q.newRecord(items[0]);
  assert.strictEqual(r.dental_artefact, false);
  const head = Q.toTsv([{ ...r, dental_artefact: true }]).split('\n');
  const col = head[0].split('\t').indexOf('dental_artefact');
  assert.ok(col > 0 && head[1].split('\t')[col] === 'true');
  const html = readFileSync(new URL('../../web/index.html', import.meta.url), 'utf8');
  assert.ok(html.includes('id="dental"') && html.includes('<option>filling or dental work causing artefact</option>'));
});

test('whole tongue only: a record field, a qa.tsv column and a checkbox', async () => {
  const r = Q.newRecord((await Q.discover(list, readJson, sha))[0]);
  assert.strictEqual(r.tongue_only, false);
  const [head, row] = Q.toTsv([{ ...r, tongue_only: true }]).split('\n').map(l => l.split('\t'));
  assert.strictEqual(row[head.indexOf('tongue_only')], 'true');
  assert.ok(readFileSync(new URL('../../web/index.html', import.meta.url), 'utf8').includes('id="tongueOnly"'));
});

test('a template can wait for a fix: a button, the note in qa.tsv, and it counts as finished', async () => {
  const items = await Q.discover(list, readJson, sha), r = { ...Q.newRecord(items[0]), status: 'done', decision: 'fix', notes: 'remove piece 3' };
  const [head, row] = Q.toTsv([r]).split('\n').map(l => l.split('\t'));
  assert.deepStrictEqual(['decision', 'notes'].map(c => row[head.indexOf(c)]), ['fix', 'remove piece 3']);
  assert.strictEqual(Q.nextToDo([items[0]], { [`template:${items[0].id}`]: r }), -1);
  assert.ok(readFileSync(new URL('../../web/index.html', import.meta.url), 'utf8').includes('id="needsFix"'));
});
