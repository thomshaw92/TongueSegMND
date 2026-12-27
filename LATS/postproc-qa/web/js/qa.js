export const QA_DIR = ['derivatives', 'lats-qa'];
export const LATS_DIR = ['derivatives', 'lats'];
// Optional list of run folder names, one per line; when present only those runs (and their sessions) are shown, in that order.
export const SCOPE_FILE = [...QA_DIR, 'qa_scope.txt'];
const KINDS = ['longitudinal', 'cross-sectional'];

// The folder holding the longitudinal/ and cross-sectional/ run folders: derivatives/lats, else the first found up to two
// folders down, looking first in folders with fewer entries.
export async function runsDir(list) {
  const holds = (entries) => entries.some(e => e.kind === 'directory' && KINDS.includes(e.name));
  if (holds(await list(LATS_DIR))) return LATS_DIR;
  const level1 = [];
  for (const d of (await list([])).filter(e => e.kind === 'directory' && !e.name.startsWith('.'))) {
    const entries = await list([d.name]);
    if (holds(entries)) return [d.name];
    level1.push([d.name, entries]);
  }
  level1.sort((a, b) => a[1].length - b[1].length);
  for (const [name, entries] of level1) {
    for (const e of entries) if (e.kind === 'directory' && !e.name.startsWith('.') && holds(await list([name, e.name]))) return [name, e.name];
  }
  return LATS_DIR;
}

export function inScope(items, text) {
  if (text === null || text === undefined) return items;
  const at = new Map(text.split(/\r?\n/).map((s, k) => [s.trim(), k]));
  const runs = items.filter(i => i.pass === 'template' && at.has(i.id)).sort((a, b) => at.get(a.id) - at.get(b.id));
  return [...runs, ...runs.flatMap(t => t.sessions)];
}

export const SCALES = {
  mri: {
    1: ['Unacceptable Quality.', "The tongue is not visible, there are large artifacts obscuring the tongue, extreme motion artifacts are present, or there's a complete lack of contrast or signal.", 'Fail'],
    2: ['Poor Quality.', 'Smaller artifacts like those described in 1, or minor motion artifacts. However, the tongue is still identifiable despite these issues.', 'Fail or check'],
    3: ['Moderate Quality.', 'The tongue is shown with adequate quality, but with noticeable imperfections. These may include moderate artifacts, slight motion blur, or some issues with contrast. The overall structure and some of the internal structures of the tongue are discernible, but the image is not ideal for detailed segmentation.', 'Pass + check'],
    4: ['Good Quality.', 'Minor errors in image quality are present in one or more of the domains (CNR, SNR, ringing, etc.). However, these do not significantly impair the visibility of the tongue structure.', 'Pass'],
    5: ['Excellent Quality.', 'Perfect image quality across all domains, including CNR, SNR, absence of ringing, and other artefacts. The entire tongue is visible, and the image is ideal for segmentation.', 'Pass'],
  },
  seg: {
    1: ['Unusable Quality.', 'Either completely unusable segmentations or labels that do not fit the anatomy.', 'Fail'],
    2: ['Poor Quality.', 'Missing large sections of the required labels or having labels in incorrect locations. Alternatively, this level can also include many (5+) small errors in segmentation.', 'Fail'],
    3: ['Moderate Quality.', 'More than three errors, but these errors are not so severe as to make the segmentation unusable. The errors could be minor misplacements or inaccuracies in labelling. Despite these errors, the segmentation is generally accurate.', 'Pass'],
    4: ['Good Quality.', 'The overall quality of the segmentation is good, with either minor errors present or perhaps one large error. However, these errors do not substantially impact the overall utility of the segmentation.', 'Pass'],
    5: ['Excellent Quality.', 'Virtually error-free. It represents the anatomy accurately without any noticeable mistakes.', 'Pass'],
  },
};

export const TSV_COLUMNS = ['pass', 'item', 'sub', 'ses', 'status', 'decision', 'exclude_reason', 'dental_artefact', 'tongue_only',
  'mri_quality', 'mri_disposition', 'seg_quality_final', 'seg_disposition', 'options_changed',
  'touched_up', 'asymmetry_pct', 'midline_mode', 'midline_shift_mm', 'midline_yaw_deg', 'midline_roll_deg',
  'cap_coverage_pct', 'il_side_ratio', 'il_height_mm', 'gg_offset_mm', 'shape_flags',
  'labels', 'applied_sha256', 'labels_in_sha256', 'rater', 'updated', 'notes'];

export const LIKELY_EXCLUDE = { atlas_failed: 'atlas step failed' };
export const likelyExclude = (flags) => (flags || []).map(f => LIKELY_EXCLUDE[f]).find(Boolean) || null;
export const positionDiffers = (flags, tp) => (flags || []).includes(`position_tp${String(tp).padStart(2, '0')}`);

// The app's settings for the fixes LATS made a run with (settings in its autofix.json); what the file lacks is left out.
const FIXES = { sl_trim_layers: 'slTrim', il_trim_layers: 'ilTrim', trim_sd: 'trimSd', prob_cut: 'probCut', dark_sd: 'darkSd', side_shave: 'shave' };
export function runSettings(made) {
  const s = made || {}, out = Object.fromEntries(Object.keys(FIXES).filter(k => k in s).map(k => [FIXES[k], s[k]]));
  return 'dark_on' in s ? { ...out, darkOnTemplate: s.dark_on === 'template' } : out;
}

const entities = (name) => name.replace(/\.nii(\.gz)?$/, '').split('_');

export function labelsName(imageName, desc = 'qa') {
  const parts = entities(imageName);
  return [...parts.slice(0, -1), `desc-${desc}`, 'dseg'].join('_') + '.nii.gz';
}

export function templateLabelsName(sub, ses) {
  return [sub, ses, 'space-sst', 'desc-qa', 'dseg'].filter(Boolean).join('_') + '.nii.gz';
}

export const sidecarName = (labels) => labels.replace(/\.nii\.gz$/, '.json');

export function sesOf(imageName) {
  const m = imageName.match(/(?:^|_)(ses-[^_]+)/);
  return m ? m[1] : null;
}

// sha256(parts) gives a file's hex digest, or null if it is missing; readText(parts) a file's text, or null.
export async function discover(list, readJson, sha256, readText = async () => null) {
  const items = [], dir = await runsDir(list);
  const exists = async (parts) => (await list(parts.slice(0, -1))).some(e => e.kind === 'file' && e.name === parts.at(-1));
  // A session's image: BIDS under the folder, else the longest tail of the path LATS recorded that exists under it.
  const findImage = async (bids, recorded) => {
    if (await exists(bids)) return bids;
    const p = String(recorded || '').split('/').filter(Boolean);
    for (let i = 0; i < p.length - 1; i++) if (await exists(p.slice(i))) return p.slice(i);
    return bids;
  };
  for (const kind of KINDS) {
    for (const run of (await list([...dir, kind])).filter(e => e.kind === 'directory' && e.name.startsWith('sub-')).map(e => e.name).sort()) {
      const base = [...dir, kind, run], det = [...base, 'details'];
      const top = (await list(base)).map(e => e.name);
      const sst = (await list([...det, 'sst'])).map(e => e.name);
      const seg = ['sst_seg_refined.nii.gz', 'sst_seg.nii.gz'].find(n => sst.includes(n));
      const inSst = (n) => (sst.includes(n) ? [...det, 'sst', n] : null);
      const image = top.find(n => n.endsWith('_template.nii.gz'));
      if (!image || !seg) continue;
      const [sub, ses] = run.split('_');
      const qaFolder = [...QA_DIR, sub, ...(ses ? [ses] : []), 'anat'];
      const pre = (await list([...det, 'pre_qa'])).map(e => e.name);
      const labels = templateLabelsName(sub, ses);
      const flagsName = top.find(n => n.endsWith('_flags.json'));
      const flags = flagsName ? [...base, flagsName] : null;
      // Sessions open only while qa_applied.json matches the QA labels and record on disk.
      const done = await readJson([...det, 'qa_applied.json']);
      const applied = !!done && done.sha256 === await sha256([...qaFolder, labels])
        && done.sidecar_sha256 === await sha256([...qaFolder, sidecarName(labels)]);
      const appliedSha = applied ? `${done.sha256} ${done.sidecar_sha256}` : null;
      const template = { pass: 'template', id: run, sub, ses: ses || null, image: [...base, image], flags,
        prob: inSst('sst_seg_tongue_prob.nii.gz'), fixImage: inSst('T_template0_tongueN4.nii.gz'), labelsIn: [...det, 'sst', seg],
        auto: inSst('sst_seg_autofix.nii.gz'), madeWith: inSst('autofix.json'),   // the labels LATS fixed, and their settings
        edited: done && !applied ? inSst('qa_labels.nii.gz') : null,   // labels applied to the run from elsewhere
        midline: pre.includes('midline.json') ? [...det, 'pre_qa', 'midline.json'] : inSst('midline.json'),
        qaFolder, labels, sidecar: sidecarName(labels), sessions: [] };
      items.push(template);
      const runInfo = await readJson([...det, 'lats_run.json']);
      const sessionNames = ((flags && await readJson(flags)) || {}).session_names || {};
      const given = ((await readText([...base, 'inputs.txt'])) || '').split(/\r?\n/);
      for (const tp of (runInfo && runInfo.timepoints) || []) {
        const imageName = String(given[tp.index] || tp.image).split('/').pop();
        const named = sessionNames[`tp${String(tp.index).padStart(2, '0')}`] || sesOf(imageName);
        const labelsFile = named && top.find(n => n.endsWith(`_${named}_labels.nii.gz`));
        if (!labelsFile) continue;
        const single = kind === 'cross-sectional';
        const sLabels = labelsName(imageName, single ? 'qasingle' : 'qa');
        const labelsIn = [...base, labelsFile];
        const image = await findImage([sub, sesOf(imageName) || named, 'anat', imageName], tp.image);
        const session = { pass: 'session', id: `${sub}_${named}${single ? '_single' : ''}`, sub, ses: named, tp: tp.index, image,
          labelsIn, midline: null, flags, qaFolder: [...QA_DIR, sub, named, 'anat'], labels: sLabels, sidecar: sidecarName(sLabels),
          applied, appliedSha, labelsInSha: applied ? await sha256(labelsIn) : null };
        items.push(session);
        template.sessions.push(session);
      }
    }
  }
  return items;
}

// A template's hashes are read when needed (each template image is megabytes): when it is opened, or at the start for
// runs already rated. Undefined means not read yet; null means the file could not be read.
export async function hashTemplate(t, sha256) {
  if (t.templateSha === undefined) [t.templateSha, t.labelsInSha] = [await sha256(t.image), await sha256(t.labelsIn)];
  return t;
}

export function newRecord(item) {
  return { pass: item.pass, item: item.id, sub: item.sub, ses: item.ses, image: item.image.join('/'),
    labels_in: item.labelsIn.join('/'), status: 'to do', decision: null, exclude_reason: null, dental_artefact: false, tongue_only: false,
    mri_quality: null, seg_quality_final: null, options_changed: null, touched_up: false,
    steps: null, midline: null, asymmetry_pct: null, labels: null, applied_sha256: null, labels_in_sha256: null, template_sha256: null,
    notes: '', rater: null, updated: null, history: [] };
}

export function stale(item, r) {
  const changed = (was, now) => !!was && !!now && was !== now;
  if (item.pass === 'template') return changed(r.template_sha256, item.templateSha) || changed(r.labels_in_sha256, item.labelsInSha);
  return item.applied && (changed(r.applied_sha256, item.appliedSha) || (r.status === 'done' && changed(r.labels_in_sha256, item.labelsInSha)));
}

export function touch(record, rater, action, now = new Date()) {
  const date = now.toISOString();
  return { ...record, rater, updated: date, history: [...record.history, { rater, date, action }] };
}

export function disposition(scale, grade) {
  return grade ? SCALES[scale][grade][2] : '';
}

export function tsvRow(r) {
  const v = { ...r, mri_disposition: disposition('mri', r.mri_quality), seg_disposition: disposition('seg', r.seg_quality_final),
    midline_mode: r.midline?.mode, midline_shift_mm: r.midline?.shift_mm, midline_yaw_deg: r.midline?.yaw_deg, midline_roll_deg: r.midline?.roll_deg };
  return TSV_COLUMNS.map(c => (v[c] === null || v[c] === undefined || v[c] === '' ? 'n/a' : String(v[c]).replace(/[\t\n\r]+/g, ' '))).join('\t');
}

export const toTsv = (records) => [TSV_COLUMNS.join('\t'), ...records.map(tsvRow)].join('\n') + '\n';

export function nextToDo(items, records, from = -1) {
  for (let k = 1; k <= items.length; k++) {
    const i = (from + k) % items.length;
    if ((records[items[i].pass + ':' + items[i].id] || {}).status !== 'done') return i;
  }
  return -1;
}
