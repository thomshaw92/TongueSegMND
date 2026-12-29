import { readNifti, writeNiftiLabels, gunzipIfNeeded, sameAffine } from './nifti.js';
import { largestPiece, tongueCentre, qcMetrics, midlinePlane, adjustPlane, lateralCounts, planeMask, shapeChecks, SHAPE_FLAGS, outlines, rasOrder, toRas } from './postproc.js';
import * as Q from './qa.js';
import { brushVoxels, applyTool, artefactFill } from './edit.js';

const $ = (id) => document.getElementById(id);
const LABEL_LUT = {
  R: [0, 230, 38, 51, 250], G: [0, 38, 204, 115, 204], B: [0, 38, 64, 242, 26], A: [0, 255, 255, 255, 255],
  I: [0, 1, 2, 3, 4], labels: ['bg', 'vertical', 'sup-long', 'inf-long', 'genioglossus'],
};
const MIDLINE_LUT = { R: [0, 255], G: [0, 255], B: [0, 255], A: [0, 255], I: [0, 1], labels: ['bg', 'midline'] };
const ML_SLIDERS = ['mlShift', 'mlYaw', 'mlRoll'];

const scaleInfo = (scale) => Object.entries(Q.SCALES[scale])
  .map(([g, [t, d, disp]]) => `<p><b>${g}. ${t}</b> ${d} <i>(${disp})</i></p>`).join('');
const LANDMARKS = `<p><b>What to look for.</b> Axial: superior longitudinal has a "W" shape and becomes a larger sheet
superiorly. Coronal: superior longitudinal has an "M" shape over transverse/vertical. Sagittal: superior longitudinal is a
band across the top quarter of the tongue, from the front of the palate. Air between the tongue and the palate should not be
labelled. Inferior longitudinal lies next to the salivary glands and mylohyoid. Mylohyoid (the floor of the mouth) is not a
tongue muscle.</p>`;
const INFO = {
  midline: `<p><b>LATS mirror plane</b>: the plane halfway between the template and its left-right mirror image (from
midline.json). <b>Genioglossus centroid</b>: a sagittal plane through the centre of genioglossus. <b>Tilted</b>: a plane through
the same point, at right angles to the tongue's shortest axis.</p><p><b>Shift</b> moves the plane left or right. Drag round a
<b>dial</b> to turn the plane: yaw in the axial view, roll in the coronal view, up to 20 degrees each way.</p><p>These controls
open when LATS flagged an asymmetric tongue or genioglossus off the midline. A 2 mm shift can change the asymmetry by more than
20 points. The saved midline is used for every session when LATS re-applies the template.</p>`,
  qc: `<p><b>sup-long / tongue</b>: superior longitudinal as a share of the tongue. <b>Not-tissue</b>: share of superior
longitudinal, or of the whole tongue, more than 1.5 robust SD from the median intensity of the other three muscles. A high
value for the tongue suggests a poor scan. <b>Left / right</b> and <b>asymmetry</b>: tongue volume on each side of the midline,
and left minus right over their mean. <b>Sup-long cap</b>: share of tongue columns with superior longitudinal on top.
<b>Inf-long L/R</b>: the smaller side of inferior longitudinal over the larger. <b>Genioglossus off midline</b>: mean signed
distance of genioglossus from the LATS mirror plane.</p><p>Flagged values are orange. The LATS flags are listed on the Decide
step.</p>`,
  outline: `<p>The pieces of inferior longitudinal, numbered from the largest, over the tongue in grey. There should be two
pieces, one low on each side, rising to the front. If not, describe the problem in the notes with these numbers, then press
<b>Needs a fix</b> on the Decide step.</p>`,
  view: `<p><b>Segmentation (H)</b> shows or hides the labels. <b>After fixes (B)</b> switches between the template labels
after and before the LATS fixes. <b>Opacity</b> sets the strength of the labels. <b>Midline</b> shows or hides the white midline
(templates only).</p><p>To move one slice, use the arrows on a view, the mouse wheel, or + and - with the mouse over a
view.</p>`,
  tools: `<p>Paint, Erase, Erode and Dilate are brushes. Choose a brush, choose a muscle (buttons or keys 1 to 4), then drag over
the image. A brush changes one slice, inside the circle.</p><p><b>Paint</b> (P) labels the area as the chosen muscle.
<b>Erase</b> (X) clears the area. <b>Erode</b> removes one layer of the chosen muscles from the outside of the tongue.
<b>Dilate</b> adds one layer of the chosen muscles outwards. Erode and Dilate can change several muscles at once: click a
muscle to add or remove one. Each stroke changes one layer. To move a boundary between two muscles, use Paint.</p>
<p><b>Artefact fill</b> (F) closes a gap in the tongue left by a filling or other artefact. Click inside the gap. Voxels between
tongue voxels, within the fill radius, take the nearest muscle, and air outside the tongue stays empty. Each click is recorded
and ticks the dental artefact box.</p><p><b>Keep largest piece</b> removes loose pieces of tongue. <b>Navigate</b> (N) stops
editing. Z, Cmd+Z or Ctrl+Z undoes the last change. Changes are saved as you make them. On a finished template, press Include to
save.</p><p><b>Touch up in ITK-SNAP</b> saves the labels and shows a command. Paste the command into a terminal, fix the labels,
save over the same file, then press Include. A finished template stays open until you press Include again.</p>`,
};
const STEPS = [
  { key: 'scans', short: 'Scans', title: 'Rate the scans', template: true,
    what: "Rate the template and each session's scan from 1 to 5, without the labels. Click a name to view that scan.",
    info: '<p>Scale from Shaw et al. 2025 (Computers in Biology and Medicine):</p>' + scaleInfo('mri') },
  { key: 'decide', short: 'Decide', title: 'Rate the labels and decide', titleSession: 'Rate the fit and decide',
    what: 'Rate the labels from 1 to 5, then press Include (S) or Exclude. To correct the labels by hand, press Edit here (E).',
    whatSession: 'Rate the fit of the labels to this scan from 1 to 5, then press Include (S), or Exclude if the labels do not fit. Labels cannot be edited here.',
    info: scaleInfo('seg') + LANDMARKS + `<p><b>Include</b> saves the labels, ratings, midline, notes, your initials and the time
to derivatives/lats-qa, then loads the next template. The sessions open straight away if you changed nothing, otherwise after
LATS has re-applied the template.</p><p><b>Edit here</b> opens the brushes and ITK-SNAP.</p><p><b>Needs a fix</b> saves the
labels with your note, for someone to fix later. LATS does not re-apply these templates.</p><p><b>Exclude</b> saves the reason,
without labels.</p><p>Aim for under 5 minutes per template.</p>`,
    infoSession: scaleInfo('seg') + LANDMARKS + `<p><b>Include</b> saves the labels, rating, notes, your initials and the time to
derivatives/lats-qa, then loads the next session. <b>Exclude</b> saves the reason. Rate the
scans in <b>1. Templates</b>.</p>` },
];

const state = { root: null, items: [], allItems: [], records: {}, pass: 'template', idx: -1, step: 0, image: null, label: null, raw: null,
  corrected: null, ras: null, rawR: null, correctedR: null, frozen: false, lats: null, plane: null, auto: null, nv: null, overlayUrl: null,
  midlineUrl: null, bg: null, bgUrl: null, scan: 0, labelsHidden: false, allDone: false,
  writes: Promise.resolve(), seen: {}, busy: false, stepping: false, latsFlags: [], edit: { tool: 'nav', stroke: null, undo: [], muscles: [1] } };

const status = (t) => { $('status').textContent = t; };
const keyOf = (it) => it.pass + ':' + it.id;
const passItems = () => state.items.filter(i => i.pass === state.pass && (i.pass === 'template' || i.applied));
const cur = () => passItems()[state.idx];
const rec = (it = cur()) => state.records[keyOf(it)];
const steps = () => STEPS.filter(s => !(s.template && state.pass === 'session'));
const stepKey = () => (steps()[state.step] || {}).key;
const rater = () => $('rater').value.trim().toUpperCase();
const stepStore = (it) => 'tongueqa_step:' + (state.root ? state.root.name : '') + ':' + keyOf(it);
const scanTargets = (it = cur()) => [{ name: 'template', item: it }, ...it.sessions.map(s => ({ name: s.ses, item: s }))];
const waitingRuns = () => state.items.filter(i => i.pass === 'template' && i.sessions.length && !i.sessions[0].applied && !['exclude', 'fix'].includes(rec(i).decision)).length;

let busyN = 0;
async function busy(f) {
  if (!busyN++) $('spin').hidden = false;
  await new Promise(r => requestAnimationFrame(() => setTimeout(r, 0)));
  try { return await f(); } finally { if (!--busyN) $('spin').hidden = true; }
}

// Finish saving and redrawing before switching items.
async function goItem(f) {
  if (!state.root || state.switching) return;
  state.switching = true;
  try {
    while (busyN || state.busy || state.stepping) await new Promise(r => setTimeout(r, 50));
    await saving; await state.writes; await viewRun;
    await f();
  } finally { state.switching = false; }
}

async function dirAt(parts, create = false) {
  let d = state.root;
  for (const p of parts) d = await d.getDirectoryHandle(p, { create });
  return d;
}
async function list(parts) {
  try {
    const out = [];
    for await (const [name, h] of (await dirAt(parts)).entries()) out.push({ name, kind: h.kind });
    return out;
  } catch { return []; }
}
const readFile = async (parts) => (await (await dirAt(parts.slice(0, -1))).getFileHandle(parts.at(-1))).getFile();
async function readJson(parts) {
  try { return JSON.parse(await (await readFile(parts)).text()); } catch { return null; }
}
const readText = (parts) => readFile(parts).then(f => f.text()).catch(() => null);
function writeFile(parts, data) {
  const p = state.writes.then(async () => {
    const fh = await (await dirAt(parts.slice(0, -1), true)).getFileHandle(parts.at(-1), { create: true });
    const w = await fh.createWritable();
    await w.write(data);
    await w.close();
  });
  state.writes = p.catch(() => {});
  return p.catch(e => { const m = `Could not save ${parts.at(-1)}: ${e.message}.`; status(m); alert(m); throw e; });
}
async function sha256(parts) {
  try { return [...new Uint8Array(await crypto.subtle.digest('SHA-256', await (await readFile(parts)).arrayBuffer()))].map(b => b.toString(16).padStart(2, '0')).join(''); }
  catch { return null; }
}
const gzip = async (bytes) => new Uint8Array(await new Response(new Blob([bytes]).stream().pipeThrough(new CompressionStream('gzip'))).arrayBuffer());
const saveRecord = (it) => writeFile([...it.qaFolder, it.sidecar], JSON.stringify(rec(it), null, 2) + '\n').then(() => { state.seen[keyOf(it)] = rec(it).updated; });
const loadNifti = async (parts) => readNifti(await gunzipIfNeeded(await (await readFile(parts)).arrayBuffer()));

function idb(mode, fn) {
  return new Promise((resolve, reject) => {
    const open = indexedDB.open('tongue-qa', 1);
    open.onupgradeneeded = () => open.result.createObjectStore('kv');
    open.onerror = () => reject(open.error);
    open.onsuccess = () => {
      const tx = open.result.transaction('kv', mode), req = fn(tx.objectStore('kv'));
      tx.oncomplete = () => resolve(req.result);
      tx.onerror = () => reject(tx.error);
    };
  });
}

async function openFolder(handle) {
  while (state.switching || busyN || state.busy || state.stepping || viewRun) await new Promise(r => setTimeout(r, 50));
  state.switching = true; state.label = null; state.failed = false;
  try { await saving; await state.writes; await openRoot(handle); } finally { state.switching = false; }
}
async function openRoot(handle) {
  state.root = handle; state.items = []; state.allItems = [];
  $('folderName').textContent = handle.name;
  $('reopenFolder').hidden = true;
  $('rootPath').value = localStorage.getItem('tongueqa_root:' + handle.name) || '';
  await idb('readwrite', s => s.put(handle, 'root')).catch(() => {});
  status('Looking for LATS outputs...');
  state.allItems = await Q.discover(list, readJson, sha256, readText);
  state.items = Q.inScope(state.allItems, await readText(Q.SCOPE_FILE));
  if (!state.items.length && state.allItems.length) { status('None of the runs listed in derivatives/lats-qa/qa_scope.txt is in this folder.'); return; }
  if (!state.items.length) { status('No LATS outputs found in derivatives/lats or up to two folders down. For runs from an older LATS, run python -m lats.arrange first.'); return; }
  state.records = {};
  for (const it of state.allItems) {
    const r = state.records[keyOf(it)] = (await readJson([...it.qaFolder, it.sidecar])) || Q.newRecord(it);
    if (it.pass === 'template' && (r.template_sha256 || r.labels_in_sha256)) await Q.hashTemplate(it, sha256);
  }
  state.seen = Object.fromEntries(Object.entries(state.records).map(([k, r]) => [k, r.updated]));
  for (const t of state.items.filter(i => i.pass === 'template')) if (!Q.stale(t, rec(t))) await openSessions(t);
  await reopenStale(state.items);
  if (!(await readJson([...Q.QA_DIR, 'dataset_description.json']))) {
    await writeFile([...Q.QA_DIR, 'dataset_description.json'], JSON.stringify({ Name: 'Tongue QA of LATS outputs',
      BIDSVersion: '1.9.0', DatasetType: 'derivative', GeneratedBy: [{ Name: 'postproc-qa' }] }, null, 2) + '\n');
  }
  const sessions = gateSessions();
  const templatesLeft = state.items.some(i => i.pass === 'template' && state.records[keyOf(i)].status !== 'done');
  await setPass(templatesLeft || !sessions ? 'template' : 'session');
}

// Reopen items with new LATS files. A session keeps its scan rating.
async function reopenStale(items) {
  const stale = items.filter(i => Q.stale(i, rec(i)));
  for (const i of stale) {
    const r = rec(i), q = i.pass === 'session' ? r.mri_quality : null;
    state.records[keyOf(i)] = Q.touch({ ...Q.newRecord(i), mri_quality: q, status: q || r.notes ? 'in progress' : 'to do',
      notes: r.notes, tongue_only: r.tongue_only, dental_artefact: r.dental_artefact, history: r.history },
      rater() || null, i.pass === 'session' ? 'reopened: template re-applied by LATS' : 'reopened: template rewritten by LATS');
    await saveRecord(i).catch(() => {});
  }
  if (stale.length) await writeTsv();
}

function gateSessions() {
  const open = state.items.some(i => i.pass === 'session' && i.applied);
  $('passSession').disabled = !open;
  $('passSession').title = open ? '' : 'Sessions open after their template is included and, if changed, re-applied by LATS.';
  return open;
}
const closeSessions = (it) => { it.sessions.forEach(s => { s.applied = false; }); gateSessions(); };
async function openSessions(it) {
  if (Q.asLats(it, rec(it))) for (const s of it.sessions) Object.assign(s, { applied: true, appliedSha: 'unchanged', labelsInSha: await sha256(s.labelsIn) });
  gateSessions();
}

async function setPass(pass) {
  state.pass = pass;
  $('passTemplate').classList.toggle('on', pass === 'template');
  $('passSession').classList.toggle('on', pass === 'session');
  if (!passItems().length) { status(`No ${pass} items yet.`); return; }
  const next = Q.nextToDo(passItems(), state.records);
  await loadItem(next < 0 ? 0 : next);
  if (next < 0) showAllDone();
}

function renderItemBar() {
  const items = passItems(), done = items.filter(i => rec(i).status === 'done').length, w = waitingRuns();
  $('progress').textContent = `${done} of ${items.length} ${state.pass === 'template' ? 'templates' : 'sessions'} done`
    + (state.pass === 'session' && w ? `. Sessions of ${w} more runs open after their templates are included and, if changed, re-applied` : '');
  $('itemList').innerHTML = items.map((it, i) => {
    const s = rec(it).status;
    return `<option value="${i}"${i === state.idx ? ' selected' : ''}>${s === 'done' ? (rec(it).decision === 'fix' ? '[to fix] ' : '[done] ') : s === 'in progress' ? '[open] ' : ''}${it.id}</option>`;
  }).join('');
  const s = rec().status, chip = $('itemStatus');
  chip.textContent = s === 'done' ? `done: ${rec().decision}` : s;
  chip.className = 'chip ' + (s === 'done' ? 'done' : s === 'in progress' ? 'progress' : '');
}

function showAllDone() {
  const n = passItems().length, w = waitingRuns(), f = passItems().filter(i => rec(i).decision === 'fix').length;
  state.allDone = true; $('stepCard').hidden = true; $('doneCard').hidden = false; $('editPanel').hidden = true; setTool('nav');
  $('doneText').innerHTML = state.pass === 'template'
    ? `All ${n} templates are done${f ? ` (${f} waiting for a fix)` : ''}. ${w ? `Changed templates: ${w}. Re-apply them with <code>lats_submit.sh --qa</code> on
a cluster, or <code>--qa-labels</code> for one run, to open their sessions. ` : ''}Next, rate the sessions in <b>2. Sessions</b>.`
    : `All ${n} sessions are done.${w ? ` Sessions of ${w} more runs open after their templates are included and, if changed, re-applied.` : ''} The
ratings and decisions are in derivatives/lats-qa/qa.tsv.`;
  $('doneBack').textContent = `Back to ${cur().id}`;
  $('goSessions').hidden = state.pass !== 'template' || $('passSession').disabled;
  renderItemBar();
  status('Everything in this list is done. To review an item, pick one from the list.');
}

const lastOne = () => status(`${cur().id} is the last item to do. Rate the labels on the Decide step, then press Include (S) or Exclude.`);

async function nextItem() {
  if (!state.root || !state.items.length) return;
  if (state.idx + 1 < passItems().length) return loadItem(state.idx + 1);
  const n = Q.nextToDo(passItems(), state.records, -1);
  if (n < 0) { showAllDone(); return; }
  if (n === state.idx) { lastOne(); return; }
  await loadItem(n);
  const left = passItems().filter(i => rec(i).status !== 'done').length;
  status(`End of the list. ${left} of ${passItems().length} still to do, starting with ${cur().id}.`);
}

function drawDials() {
  document.querySelectorAll('.dial').forEach(d => {
    const v = +$(d.dataset.for).value;
    d.querySelector('g').setAttribute('transform', `rotate(${(+d.dataset.sign || 1) * v})`);
  });
}
function setMidlineControls(m) {
  $('midlineMode').value = m.mode;
  [['mlShift', m.shift_mm], ['mlYaw', m.yaw_deg], ['mlRoll', m.roll_deg]].forEach(([id, v], k) => {
    $(id).value = v; $(id + 'V').textContent = v;
  });
  drawDials();
}
const defaultMidline = () => ({ mode: state.lats ? 'lats' : 'gg', shift_mm: 0, yaw_deg: 0, roll_deg: 0 });
const latsMidline = (m) => !!m && m.mode === 'lats' && !m.shift_mm && !m.yaw_deg && !m.roll_deg;
// Show the midline instead of the crosshair while the midline controls are open.
function showFold() {
  const open = $('midlineFold').open && stepKey() === 'decide';
  $('showMidline').checked = open;
  if (state.nv) state.nv.setCrosshairWidth(open ? 0 : 1);
}

function loadItem(i) {
  return busy(async () => {
    state.label = null; state.failed = false; state.allDone = false; $('doneCard').hidden = true; $('stepCard').hidden = false;
    await state.writes;
    const items = passItems();
    if (!items.length) { status(`No ${state.pass} items found.`); return; }
    state.idx = (i + items.length) % items.length;
    const it = cur();
    await dropHeld(it);
    const r = rec(it);
    status(`Loading ${it.id}...`);
    let image, label;
    try {
      if (it.pass === 'template') await Q.hashTemplate(it, sha256);
      image = await loadNifti(it.image);
      label = await loadNifti(it.labelsIn);
    } catch (e) {
      loadFailed(it, `Could not load ${it.id}: ${e.message}.`); return;
    }
    if (image.dims.some((d, k) => d !== label.dims[k])) {
      loadFailed(it, `Grid mismatch for ${it.id}: image ${image.dims} vs labels ${label.dims}.`); return;
    }
    const moved = sameAffine(image.affine, label.affine) ? '' : ' Warning: the image and the labels have different affines. Check that the labels sit on the tongue.';
    try { state.ras = rasOrder(label.dims, label.zooms, label.affine); } catch (e) {
      loadFailed(it, `${it.id}: ${e.message}.`); return;
    }
    state.auto = Int32Array.from(label.dataC, v => Math.round(v));   // labels from LATS
    const unfixed = it.unfixed && await loadNifti(it.unfixed).catch(() => null);
    state.raw = unfixed && unfixed.dims.every((d, k) => d === label.dims[k]) ? Int32Array.from(unfixed.dataC, v => Math.round(v)) : state.auto;
    state.rawR = toRas(state.raw, state.ras);
    state.lats = null;
    state.latsFlags = ((it.flags && await readJson(it.flags)) || {}).flags || [];
    $('excludeReason').value = r.exclude_reason || (it.pass === 'template' && Q.likelyExclude(state.latsFlags)) || $('excludeReason').options[0].value;
    let j = null;   // LATS mirror plane (after a re-apply, sst/ can hold a rater's plane)
    for (const p of it.midline) if (!j || j.mode === 'qa') j = await readJson(p);
    if (j && j.mode !== 'qa' && [j.point_mm, j.normal].every(a => Array.isArray(a) && a.length === 3)) state.lats = { point: j.point_mm, normal: j.normal };
    $('midlineMode').querySelector('option[value=lats]').disabled = !state.lats;
    const m = r.midline && (r.midline.mode !== 'lats' || state.lats) ? r.midline : defaultMidline();
    setMidlineControls(m);
    $('midlineFold').open = it.pass === 'template' && (!latsMidline(m) || state.latsFlags.some(f => ['gg_offset', 'asymmetric'].includes(f)));
    state.frozen = false;
    const byHand = r.labels ? r.touched_up && [...it.qaFolder, r.labels] : it.edited;
    if (byHand) {
      try { state.corrected = Int32Array.from((await loadNifti(byHand)).dataC, v => Math.round(v)); state.frozen = true; } catch (e) {
        loadFailed(it, `Could not read the hand-edited labels of ${it.id}: ${e.message}.`); return;
      }
    }
    $('notes').value = r.notes || ''; $('dental').checked = !!r.dental_artefact; $('tongueOnly').checked = !!r.tongue_only;
    $('touchPanel').hidden = !r.touch_pending; $('excludePanel').hidden = true; $('editPanel').hidden = true;
    state.edit = { tool: 'nav', stroke: null, undo: [], muscles: state.edit.muscles }; setTool('nav');
    $('itkCmd').textContent = itkCommand();
    state.scan = it.pass === 'template' ? Math.max(0, scanTargets(it).findIndex(x => !rec(x.item).mri_quality)) : 0;
    state.step = r.status === 'done' ? steps().length - 1 : Math.min(+localStorage.getItem(stepStore(it)) || r.step || 0, steps().length - 1);
    state.bg = null;
    if (!state.nv) {
      state.nv = new niivue.Niivue({ show3Dcrosshair: false, backColor: [0.1, 0.1, 0.12, 1], isNearestInterpolation: true });
      const interp = state.nv.updateInterpolation.bind(state.nv);
      state.nv.updateInterpolation = (layer, linear = false) => interp(layer, linear || layer === 0);
      await state.nv.attachTo('gl');
    }
    state.image = image; state.label = label;
    renderItemBar();
    renderStep();
    await recompute();
    status(`${it.id}: ${r.status === 'done' ? `done (${r.decision}). Saving again replaces the earlier decision` : 'ready'}.${moved}`);
  });
}

function loadFailed(it, m) {
  state.failed = true; state.frozen = false; state.step = steps().length - 1; $('notes').value = rec(it).notes || ''; $('dental').checked = !!rec(it).dental_artefact; $('tongueOnly').checked = !!rec(it).tongue_only;
  state.latsFlags = []; $('excludeReason').value = rec(it).exclude_reason || 'other (see notes)'; $('flagNote').textContent = ''; $('flagNote').classList.remove('flag');
  renderItemBar(); renderStep();
  $('excludePanel').hidden = false; $('touchPanel').hidden = true; $('editPanel').hidden = true;
  status(`${m} The view still shows the previous item. Exclude ${it.id}, or fix the files and open the folder again.`);
}

async function showImage(item) {
  const f = await readFile(item.image);
  if (state.bgUrl) URL.revokeObjectURL(state.bgUrl);
  state.bgUrl = URL.createObjectURL(f);
  await state.nv.loadVolumes([{ url: state.bgUrl, name: f.name.endsWith('.gz') ? 'image.nii.gz' : 'image.nii' }]);
  state.bg = item;
  const lab = item === cur() ? { dataC: state.raw, dims: state.label.dims, affine: state.label.affine } : await loadNifti(item.labelsIn).catch(() => null);
  const c = lab && tongueCentre(lab.dataC, lab.dims);
  if (c && !isNaN(c[0])) state.nv.scene.crosshairPos = state.nv.mm2frac([0, 1, 2].map(r => c.reduce((s, v, k) => s + lab.affine[r][k] * v, lab.affine[r][3])));
}

function currentPlane() {
  const mode = $('midlineMode').value;
  const base = mode === 'lats' && state.lats ? state.lats
    : midlinePlane(state.corrected, state.label.dims, state.label.affine, mode === 'lats' ? 'gg' : mode);
  return base && adjustPlane(base, +$('mlShift').value, +$('mlYaw').value, +$('mlRoll').value);
}
const midlineRecord = () => (state.pass === 'template' && state.plane ? {
  mode: $('midlineMode').value, shift_mm: +$('mlShift').value, yaw_deg: +$('mlYaw').value, roll_deg: +$('mlRoll').value,
  point_mm: state.plane.point, normal: state.plane.normal } : null);
const shown = () => ($('showCorrected').checked ? state.corrected : state.raw);
const shownR = () => ($('showCorrected').checked ? state.correctedR : state.rawR);
const labelOpacity = () => (state.labelsHidden ? 0 : +$('opacity').value);

async function recompute() {
  if (!state.label) return;
  state.drawn = null;
  if (!state.frozen) state.corrected = state.auto.slice();
  state.correctedR = toRas(state.corrected, state.ras);
  state.plane = state.pass === 'template' ? currentPlane() : null;
  updateQc();
  await refreshOverlay();
}

function asymmetry() {
  if (!state.plane) return null;
  const lr = lateralCounts(state.corrected, state.label.dims, state.label.affine, state.plane);
  return { ...lr, pct: 100 * (lr.left - lr.right) / Math.max((lr.left + lr.right) / 2, 1) };
}

function updateQc() {
  if (!state.label) return;
  const lab = shown(), m = qcMetrics(lab, state.image.dataC);
  $('qcRatio').textContent = m.suplongOverTongue.toFixed(3);
  $('qcRatio').className = (m.suplongOverTongue >= 0.237 && m.suplongOverTongue <= 0.392) ? 'ok' : 'flag';
  $('qcSlNt').textContent = (100 * m.suplongNotTissueFrac).toFixed(1) + '%';
  $('qcFgNt').textContent = (100 * m.tongueNotTissueFrac).toFixed(1) + '%';
  const vox = state.label.zooms[0] * state.label.zooms[1] * state.label.zooms[2] / 1000;
  let sl = 0; for (let i = 0; i < lab.length; i++) if (lab[i] === 2) sl++;
  $('qcVol').textContent = (sl * vox).toFixed(1);
  const a = asymmetry();
  $('qcLR').textContent = a ? `${(a.left * vox).toFixed(1)} / ${(a.right * vox).toFixed(1)}` : '-';
  $('qcAsym').textContent = a ? a.pct.toFixed(1) + '%' : '-';
  const sc = shapes(shownR());
  [['qcCap', sc.capPct.toFixed(1) + '%', 'capPct'], ['qcIl', `${sc.ilRatio.toFixed(2)} (${(sc.ilLeft * vox).toFixed(1)} / ${(sc.ilRight * vox).toFixed(1)} mL)`, 'ilRatio'],
    ['qcIlH', sc.ilHeightMm === null ? '-' : sc.ilHeightMm.toFixed(1) + ' mm', 'ilHeightMm'],
    ['qcGg', sc.ggOffsetMm === null ? '-' : sc.ggOffsetMm.toFixed(1) + ' mm', 'ggOffsetMm']].forEach(([id, text, k]) => {
    $(id).textContent = text; $(id).className = sc[k] === null ? '' : SHAPE_FLAGS[k](sc[k]) ? 'flag' : 'ok';
  });
  drawOutlines();
  $('qcTitle').textContent = state.pass === 'session' ? 'QC of the labels' : `QC ${$('showCorrected').checked ? 'after' : 'before'} the fixes`;
  const f = shapeRecord().shape_flags, lx = state.pass === 'template' && Q.likelyExclude(state.latsFlags);
  const pos = state.pass === 'session' && Q.positionDiffers(state.latsFlags, cur().tp);
  $('flagNote').textContent = (lx ? `Likely exclude: ${lx}, so these labels come from the network alone. ` : '')
    + (pos ? 'Position differs from this person\'s other sessions. Compare the jaw and tongue before including. ' : '')
    + (f ? `Flags: ${f}. Check them before including.` : 'No flags.');
  $('flagNote').classList.toggle('flag', !!(lx || pos));
}

const PIECE_COLOURS = ['#5aa9e6', '#f0883e', '#e7e9ee', '#c58af9', '#7ccf8a'];
function drawOutlines() {
  $('outlineCard').hidden = stepKey() === 'scans';
  if ($('outlineCard').hidden || state.drawn === shownR()) return;
  state.drawn = shownR();
  $('outlines').innerHTML = outlines(shownR(), state.ras.dims, state.ras.zooms).map(({ view, scale: [sx, sy], box: [x, y, w, h], tongue, pieces }) => {
    const size = Math.max(w * sx, h * sy) / 7;
    return `<div><svg viewBox="${(x - 1) * sx} ${(y - 1) * sy} ${(w + 2) * sx} ${(h + 2) * sy}"><g transform="scale(${sx} ${sy})"><path d="${tongue}" fill="#3d414e" shape-rendering="crispEdges"/>`
      + pieces.map((p, i) => `<path d="${p.d}" fill="none" stroke="${PIECE_COLOURS[i % 5]}" stroke-width="1.6" stroke-linecap="round" vector-effect="non-scaling-stroke"/>`).join('') + '</g>'
      + pieces.map((p, i) => `<text x="${p.at[0] * sx}" y="${p.at[1] * sy}" font-size="${size}" fill="${PIECE_COLOURS[i % 5]}">${i + 1}</text>`).join('')
      + `</svg>${view}</div>`;
  }).join('');
}

function shapes(labR) {
  const sc = shapeChecks(labR, state.ras.dims, state.ras.affine, state.plane);
  if (!(state.pass === 'template' && $('midlineMode').value === 'lats')) sc.ggOffsetMm = null;
  return sc;
}

function shapeRecord() {
  const sc = shapes(state.correctedR);
  const flags = Object.keys(SHAPE_FLAGS).filter(k => SHAPE_FLAGS[k](sc[k]));
  return { cap_coverage_pct: +sc.capPct.toFixed(1), il_side_ratio: +sc.ilRatio.toFixed(3),
    il_height_mm: sc.ilHeightMm === null ? null : +sc.ilHeightMm.toFixed(2), gg_offset_mm: sc.ggOffsetMm === null ? null : +sc.ggOffsetMm.toFixed(2),
    shape_flags: [...new Set([...flags, ...state.latsFlags])].join(',') };
}

// One viewer update at a time. want: 1 midline moved, 2 labels changed.
let viewRun = null, want = 0;
function updateView(bits) {
  want |= bits;
  if (!viewRun) viewRun = (async () => {
    try {
      while (want) {
        const w = want; want = 0;
        if (!state.label) continue;
        if (w & 1 && stepKey() !== 'scans') { state.plane = currentPlane(); updateQc(); }
        if (w & 2) await drawOverlay(); else if (stepKey() !== 'scans') { await addMidline(); state.nv.updateGLVolume(); }
      }
    } finally { viewRun = null; }
  })();
  return viewRun;
}
const refreshOverlay = () => updateView(2);
const midlineLive = () => (state.label && stepKey() !== 'scans' ? updateView(1) : Promise.resolve());

async function drawOverlay() {
  const nv = state.nv, scan = stepKey() === 'scans' ? scanTargets()[state.scan] : null, bg = scan ? scan.item : cur();
  if (state.bg !== bg) await showImage(bg);
  while (nv.volumes.length > 1) nv.removeVolumeByIndex(1);
  if (!scan) {
    const { dims, header } = state.label;
    if (state.overlayUrl) URL.revokeObjectURL(state.overlayUrl);
    state.overlayUrl = URL.createObjectURL(new Blob([writeNiftiLabels(header, shown(), dims)]));
    const v = await nv.addVolumeFromUrl({ url: state.overlayUrl, name: 'labels.nii', opacity: labelOpacity() });
    if (v && v.setColormapLabel) v.setColormapLabel(LABEL_LUT);
    await addMidline();
  }
  nv.updateGLVolume();
  requestAnimationFrame(placeSliceButtons);
}

async function addMidline() {
  const nv = state.nv;
  while (nv.volumes.length > 2) nv.removeVolumeByIndex(2);
  if (!(state.plane && $('showMidline').checked)) return;
  const { dims, zooms, affine, header } = state.label;
  if (state.midlineUrl) URL.revokeObjectURL(state.midlineUrl);
  const mask = planeMask(state.corrected, dims, affine, state.plane, 0.5 * Math.max(...zooms));
  state.midlineUrl = URL.createObjectURL(new Blob([writeNiftiLabels(header, mask, dims)]));
  const m = await nv.addVolumeFromUrl({ url: state.midlineUrl, name: 'midline.nii', opacity: 0.9 });
  if (m && m.setColormapLabel) m.setColormapLabel(MIDLINE_LUT);
}

function setOpacity() {
  if (state.nv && state.nv.volumes.length > 1 && stepKey() !== 'scans') state.nv.setOpacity(1, labelOpacity());
}
function toggleSeg() {
  state.labelsHidden = !state.labelsHidden;
  $('toggleSeg').textContent = `Segmentation: ${state.labelsHidden ? 'off' : 'on'} (H)`;
  $('toggleSeg').classList.toggle('primary', !state.labelsHidden);
  setOpacity();
}

function renderScans() {
  const t = scanTargets();
  $('scanList').innerHTML = t.map((x, k) => {
    const g = rec(x.item).mri_quality;
    return `<div class="scanrow${k === state.scan ? ' on' : ''}" data-k="${k}"><button class="scanname">${x.name}</button>`
      + [1, 2, 3, 4, 5].map(n => `<button data-g="${n}"${n === g ? ' class="sel"' : ''}>${n}</button>`).join('') + '</div>';
  }).join('');
  const g = rec(t[state.scan].item).mri_quality;
  $('scanAnchor').textContent = `${t[state.scan].name}: ${g ? `${g}. ${Q.SCALES.mri[g][0]} ${Q.SCALES.mri[g][2]}.` : 'not rated yet.'}`;
}

function renderStep() {
  const list = steps(), s = list[state.step], r = rec(), tmpl = state.pass === 'template';
  $('stepper').innerHTML = list.map((x, i) => `<li data-i="${i}" class="${i === state.step ? 'on' : i < state.step || r.status === 'done' ? 'done' : ''}"><b>${i + 1}</b><span>${x.short}</span></li>`).join('');
  $('stepTitle').textContent = `${state.step + 1}. ${(!tmpl && s.titleSession) || s.title}`;
  $('stepWhat').textContent = (!tmpl && s.whatSession) || s.what;
  $('stepInfo').innerHTML = (!tmpl && s.infoSession) || s.info;
  document.querySelectorAll('.stepbody').forEach(b => b.classList.toggle('on', b.dataset.step === s.key));
  $('showCorrected').checked = true; $('afterFixes').hidden = !tmpl;
  $('midlineToggle').hidden = $('midlineFold').hidden = $('editHere').hidden = $('fixRow').hidden = !tmpl; showFold();
  $('frozenRow').hidden = !state.frozen;
  if (s.key === 'scans') renderScans();
  renderGrades();
  $('backStep').disabled = state.step === 0;
  $('nextStep').disabled = state.step === list.length - 1;
}

function renderGrades() {
  const g = document.querySelector('.grades'), val = rec().seg_quality_final;
  [...g.children].forEach(b => b.classList.toggle('sel', +b.dataset.g === val));
  $('include').classList.toggle('ready', !!val && rec().status !== 'done');
  document.querySelector('[data-anchor="seg_final"]').textContent = val ? `${val}. ${Q.SCALES.seg[val][0]} ${Q.SCALES.seg[val][2]}.` : 'Not rated yet.';
}

async function unchangedOnDisk(it) {
  const disk = await readJson([...it.qaFolder, it.sidecar]);
  if (!disk || disk.updated === state.seen[keyOf(it)]) return true;
  const m = `${it.id} was changed in another window (${disk.rater}, ${disk.updated}). Reopen the folder first.`;
  status(m); alert(m); return false;
}

// One save at a time.
let saving = Promise.resolve();
const serial = (f) => { const p = saving.then(f); saving = p.catch(() => {}); return p; };

const itemFields = () => {
  const tmpl = state.pass === 'template', ids = { applied_sha256: tmpl ? null : cur().appliedSha, labels_in_sha256: cur().labelsInSha,
    template_sha256: tmpl ? cur().templateSha : null, notes: $('notes').value, dental_artefact: $('dental').checked,
    tongue_only: $('tongueOnly').checked };
  if (!state.label) return ids;
  const a = asymmetry(), midline = midlineRecord();
  return { unchanged: tmpl ? latsMidline(midline) && state.corrected.every((v, i) => v === state.auto[i]) : null, midline,
    asymmetry_pct: a ? +a.pct.toFixed(2) : null, ...shapeRecord(), ...ids };
};

function edit(patch, action) {
  if (!state.label) return Promise.resolve();
  const it = cur(), fields = { step: state.step, ...itemFields() };
  return serial(async () => {
    const r = rec(it);
    if (r.status !== 'done' && !(await unchangedOnDisk(it))) return;
    const done = r.status === 'done';
    state.records[keyOf(it)] = Q.touch({ ...r, ...patch, status: done ? 'done' : 'in progress', ...fields }, rater(), action);
    renderItemBar();
    if (done) { status(`${it.id} is already done. To save this change, press Include or Exclude again.`); return; }
    await saveRecord(it).catch(() => {});
  });
}

function rateSession(s, grade) {
  return serial(async () => {
    if (!(await unchangedOnDisk(s))) return;
    await dropHeld(s);
    const r = rec(s);
    state.records[keyOf(s)] = Q.touch({ ...r, mri_quality: grade, status: r.status === 'to do' ? 'in progress' : r.status }, rater(), `rate mri_quality ${grade}`);
    await saveRecord(s).catch(() => {});
    if (r.status === 'done') await writeTsv().catch(() => {});
  });
}

function needRater() {
  if (/^[A-Z]{2,8}$/.test(rater())) return true;
  status('Enter your initials (letters only) first.'); $('rater').focus(); return false;
}

async function rateScan(k, grade) {
  if (!state.label || state.stepping || !needRater()) return;
  const t = scanTargets(), x = t[k], it = cur();
  state.stepping = true;
  status(`You chose ${grade} (${Q.SCALES.mri[grade][0].replace(/\.$/, '')}) for the ${x.name} scan of ${it.id}.`);
  try {
    if (k === 0) await edit({ mri_quality: grade }, `rate mri_quality ${grade}`);
    else await rateSession(x.item, grade);
    const todo = t.map((y, j) => j).filter(j => !rec(t[j].item).mri_quality), next = todo.find(j => j > k) ?? todo[0];
    if (next !== undefined) { state.scan = next; renderScans(); await busy(refreshOverlay); }
    else { renderScans(); await new Promise(r => setTimeout(r, 250)); if (stepKey() === 'scans') await goStep(state.step + 1); }
  } finally { state.stepping = false; }
}

async function rate(grade) {
  if (!state.label || !needRater()) return;
  const it = cur(), chose = `You chose ${grade} (${Q.SCALES.seg[grade][0].replace(/\.$/, '')}) for the labels on ${it.id}.`;
  await edit({ seg_quality_final: grade }, `rate seg_quality_final ${grade}`);
  renderGrades();
  if (rec(it).seg_quality_final === grade && rec(it).status !== 'done') status(`${chose} Press Include (S) or Exclude.`);
}

async function goStep(i) {
  const n = steps().length;
  if (!state.label || i < 0 || i >= n) return;
  state.step = i;
  if (state.root) localStorage.setItem(stepStore(cur()), i);
  renderStep();
  await busy(refreshOverlay);
  updateQc();
}

async function finish(patch, action) {
  const it = cur(), fields = itemFields();
  await serial(async () => {
    if (!(await unchangedOnDisk(it))) throw new Error('changed elsewhere');
    state.records[keyOf(it)] = Q.touch({ ...rec(it), touched_up: state.frozen, ...patch, status: 'done', step: steps().length - 1,
      ...fields }, rater(), action);
    await saveRecord(it);
  });
  if (it.pass === 'template') { closeSessions(it); await openSessions(it); await reopenStale(it.sessions); }
  localStorage.removeItem(stepStore(it));
  await writeTsv();
  status(`${it.id} saved (${patch.decision}).`);
  const next = Q.nextToDo(passItems(), state.records, state.idx);
  if (next < 0) { renderStep(); showAllDone(); return; }
  await loadItem(next);
}

// held: changed but not saved yet.
const held = (i) => state.records[keyOf(i)].updated !== state.seen[keyOf(i)];
async function dropHeld(it) {   // drop unsaved changes to a finished item
  if (rec(it).status !== 'done' || !held(it)) return;
  const d = await readJson([...it.qaFolder, it.sidecar]);
  if (d) { state.records[keyOf(it)] = d; state.seen[keyOf(it)] = d.updated; }
}
async function writeTsv() {
  const rows = [], out = new Set(state.allItems.filter(i => i.pass === 'template' && rec(i).decision === 'exclude').flatMap(t => t.sessions));
  for (const i of state.allItems) {
    if (state.records[keyOf(i)].status === 'to do') continue;   // avoids thousands of reads on a slow drive
    const d = await readJson([...i.qaFolder, i.sidecar]);
    if (!d) continue;
    if (!held(i)) { state.records[keyOf(i)] = d; state.seen[keyOf(i)] = d.updated; }
    if (d.status !== 'to do') rows.push(out.has(i) ? { ...d, decision: 'exclude', exclude_reason: 'template excluded' } : d);
  }
  await writeFile([...Q.QA_DIR, 'qa.tsv'], Q.toTsv(rows.sort((a, b) => (a.pass + a.item).localeCompare(b.pass + b.item))));
}

const saveLabels = (it = cur()) => serial(async () => writeFile([...it.qaFolder, it.labels], await gzip(writeNiftiLabels(state.label.header, state.corrected, state.label.dims))));
const onDiskOk = (it) => serial(() => unchangedOnDisk(it));

function missingRating() {
  if (state.pass === 'template') {
    const k = scanTargets().findIndex(x => !rec(x.item).mri_quality);
    if (k >= 0) { const m = 'Rate every scan first, then include.'; status(m); alert(m); state.scan = k; goStep(0); return true; }
  }
  if (rec().seg_quality_final) return false;
  const m = 'Rate the labels from 1 to 5 first, then include.';
  status(m); alert(m); return true;
}

async function include(decision = 'include') {
  if (!state.label || state.busy || !needRater()) return;
  const it = cur(), g = rec(it).seg_quality_final;
  if (decision === 'fix') {
    if (!$('notes').value.trim()) { status('Describe the problem in the notes first, then press Needs a fix.'); $('notes').focus(); return; }
  } else if (missingRating()) return;
  else if (g <= 2 && !confirm(`The labels on ${it.id} are rated ${g} (${Q.SCALES.seg[g][0].replace(/\.$/, '')}), a fail. Include them anyway?`)) return;
  state.busy = true;
  try {
    await busy(async () => {
      if (!(await onDiskOk(it))) return;
      if (rec(it).touch_pending) { if (!(await reloadEdit())) return; } else await saveLabels(it);
      await finish({ decision, exclude_reason: null, labels: it.labels, touch_pending: false }, decision);
    });
  } catch { /* message already shown */ } finally { state.busy = false; }
}

function itkCommand() {
  const it = cur(), root = $('rootPath').value.trim().replace(/\/$/, '') || '<BIDS folder>';
  return `itksnap -g "${root}/${it.image.join('/')}" -s "${root}/${[...it.qaFolder, it.labels].join('/')}"`;
}

async function touchUp() {
  if (!state.label || !needRater()) return;
  const it = cur();
  await busy(async () => {
    if (!(await onDiskOk(it))) return;
    if (!rec(it).touch_pending) try { await saveLabels(it); } catch { return; }
    state.edit.undo = [];
    const reopen = rec(it).status === 'done';
    if (reopen) state.records[keyOf(it)] = { ...rec(it), status: 'in progress' };
    await edit({ labels: it.labels, touch_pending: true }, reopen ? 'reopened for touch-up' : 'touch-up started');
    if (reopen) { closeSessions(it); await writeTsv(); }
    $('touchPanel').hidden = false; $('excludePanel').hidden = true; $('editPanel').hidden = true; setTool('nav');
    $('itkCmd').textContent = itkCommand();
    status(`Labels saved.${reopen ? ` ${it.id} is open again until you press Include.` : ''} Copy the command, fix and save in ITK-SNAP, then press Reload edited labels.`);
  });
}

async function reloadEdit() {
  const it = cur();
  let moved = false;
  try {
    const edited = await loadNifti([...it.qaFolder, it.labels]);
    if (edited.dims.some((d, k) => d !== state.label.dims[k])) throw new Error('grid differs from the image');
    moved = !sameAffine(edited.affine, state.label.affine);
    const vals = Int32Array.from(edited.dataC, v => Math.round(v));
    const bad = [...new Set(vals)].filter(v => v < 0 || v > 4);
    if (bad.length) throw new Error(`labels must be 0 to 4, found ${bad.sort((a, b) => a - b).join(', ')}`);
    state.corrected = vals;
  } catch (e) { status('Could not reload: ' + e.message); return false; }
  state.frozen = true; state.edit.undo = [];
  await edit({ touched_up: true, touch_pending: false }, 'touch-up reloaded');
  renderStep(); await recompute();
  status('Edited labels loaded. Press Include to save.' + (moved ? ' Warning: the affine differs from the LATS labels. Check that the labels sit on the tongue.' : ''));
  return true;
}

async function undoTouch() {
  if (!state.label) return;
  state.frozen = false; state.edit.undo = [];
  await edit({ touched_up: false, touch_pending: false }, 'hand edits undone');
  $('touchPanel').hidden = true;
  renderStep(); await busy(recompute);
}

async function confirmExclude() {
  if (!(state.label || state.failed) || state.busy || !needRater()) return;
  const it = cur();
  try {
    await busy(async () => {
      if ($('excludeReason').value === 'filling or dental work causing artefact') $('dental').checked = true;
      await finish({ decision: 'exclude', exclude_reason: $('excludeReason').value, labels: null, touch_pending: false, touched_up: false }, 'exclude');
      await (await dirAt(it.qaFolder)).removeEntry(it.labels).catch(() => {});
    });
  } catch { /* message already shown */ }
}

// Hand editing (templates only). Strokes are saved on release. state.frozen: labels edited by hand.
const editing = () => state.label && state.edit.tool !== 'nav' && stepKey() === 'decide' && !$('editPanel').hidden && $('showCorrected').checked;
const drawMuscles = () => document.querySelectorAll('#muscles [data-k]').forEach(b => b.classList.toggle('on', state.edit.muscles.includes(+b.dataset.k)));
function pickMuscle(k) {
  const m = state.edit.muscles;
  state.edit.muscles = !['erode', 'dilate'].includes(state.edit.tool) ? [k] : !m.includes(k) ? [...m, k].sort() : m.length > 1 ? m.filter(x => x !== k) : m;
  drawMuscles();
}
function setTool(t) {
  state.edit.tool = t;
  if (t === 'paint') state.edit.muscles = state.edit.muscles.slice(0, 1);
  drawMuscles();
  document.querySelectorAll('#editPanel [data-tool]').forEach(b => b.classList.toggle('on', b.dataset.tool === t));
  if (t === 'nav') $('brushCursor').style.display = 'none';
}
function canvasPoint(e) {
  const nv = state.nv, dpr = nv.uiData.dpr || 1, r = $('gl').getBoundingClientRect();
  const x = (e.clientX - r.left) * dpr, y = (e.clientY - r.top) * dpr, t = nv.tileIndex(x, y);
  return t < 0 || nv.screenSlices[t].axCorSag > 2 ? null : { x, y, dpr, axis: [2, 1, 0][nv.screenSlices[t].axCorSag] };
}
function moveCursor(e) {
  const c = $('brushCursor'), p = editing() && canvasPoint(e), nv = state.nv;
  const f1 = p && nv.canvasPos2frac([p.x, p.y]), f2 = p && nv.canvasPos2frac([p.x + 10, p.y]);
  if (!p || f1[0] < 0 || f2[0] < 0) { c.style.display = 'none'; return; }
  const a = nv.frac2mm(f1), b = nv.frac2mm(f2), mmPerPx = Math.hypot(a[0] - b[0], a[1] - b[1], a[2] - b[2]) / 10;
  const sizeMm = state.edit.tool === 'fill' ? 2 * +$('fillR').value : +$('brush').value * Math.min(...state.label.zooms);
  const d = sizeMm / mmPerPx / p.dpr, r = $('nv').getBoundingClientRect();
  Object.assign(c.style, { display: 'block', width: d + 'px', height: d + 'px', left: e.clientX - r.left + 'px', top: e.clientY - r.top + 'px' });
}
let redraw = 0;
function stroke(e) {
  const p = canvasPoint(e), f = p && state.nv.canvasPos2frac([p.x, p.y]);
  if (!p || f[0] < 0) return;
  const mm = state.nv.frac2mm(f, 0, true), { dims, affine } = state.label;
  const { idx } = brushVoxels(dims, affine, [mm[0], mm[1], mm[2]], p.axis, +$('brush').value);
  const t = state.edit.tool;
  if (!idx.length) return;
  const ch = applyTool(state.corrected, dims, idx, t, state.edit.muscles, state.edit.ref || state.corrected), v = state.nv.volumes[1], [nx, ny, nz] = dims;
  for (const [i, from, to] of ch) {
    if (!state.edit.stroke.has(i)) state.edit.stroke.set(i, from);
    const z = i % nz, y = ((i - z) / nz) % ny, x = (i - z - y * nz) / (ny * nz);
    if (v) v.img[x + nx * (y + ny * z)] = to;
  }
  if (ch.length && !redraw) redraw = requestAnimationFrame(() => { redraw = 0; state.nv.updateGLVolume(); });
}
const touchPending = () => !!rec().touch_pending && (status('Press Reload edited labels first, to keep the edits from ITK-SNAP.'), true);
function afterEdit(action) {
  if (!state.label) return Promise.resolve(false);
  const it = cur(), first = !rec(it).touched_up;
  return busy(async () => {
    if (rec(it).status !== 'done') {
      if (!(await onDiskOk(it))) return false;
      try { await saveLabels(it); } catch (e) { status('Could not save the labels: ' + e.message); return false; }
    }
    state.frozen = true;
    if (first) await edit({ touched_up: true, labels: it.labels }, action);
    renderStep(); await recompute();
    return true;
  });
}
async function endStroke() {
  const s = state.edit.stroke;
  state.edit.stroke = null;
  if (!s || !s.size) return;
  state.edit.undo.push(s);
  if (await afterEdit('edited in the app')) status(`${s.size} voxels changed${rec().status === 'done' ? ' (press Include to save)' : ' and saved'}. Z or Cmd+Z undoes the stroke.`);
}
async function artefactClick(e) {
  if (touchPending()) return;
  const p = canvasPoint(e), f = p && state.nv.canvasPos2frac([p.x, p.y]);
  if (!p || f[0] < 0) return;
  const mm = state.nv.frac2mm(f, 0, true), { dims, affine } = state.label, [nx, ny, nz] = dims;
  const ch = artefactFill(state.corrected, dims, affine, [mm[0], mm[1], mm[2]], +$('fillR').value), v = state.nv.volumes[1];
  if (!ch.length) { status('Nothing to fill here. Click inside the gap left by the artefact.'); return; }
  for (const [i, , to] of ch) { const z = i % nz, y = ((i - z) / nz) % ny, x = (i - z - y * nz) / (ny * nz); if (v) v.img[x + nx * (y + ny * z)] = to; }
  state.nv.updateGLVolume();
  const s = new Map(ch.map(([i, from]) => [i, from]));
  s.fill = true; state.edit.undo.push(s);
  $('dental').checked = true;
  await edit({ artefact_points: [...(rec().artefact_points || []), [0, 1, 2].map(j => +mm[j].toFixed(1))] }, 'artefact fill');
  if (await afterEdit('artefact fill')) status(`${ch.length} voxels filled${rec().status === 'done' ? ' (press Include to save)' : ' and saved'}. Z or Cmd+Z undoes the fill.`);
}
async function keepLargest() {
  if (!state.label || state.busy || !needRater()) return;
  if (busyN) { status('Still working. Press Keep largest piece again when the spinner stops.'); return; }
  if (touchPending()) return;
  const kept = largestPiece(state.corrected, state.label.dims), s = new Map();
  kept.forEach((v, i) => { if (v !== state.corrected[i]) s.set(i, state.corrected[i]); });
  if (!s.size) { status('The tongue is already one piece.'); return; }
  for (const i of s.keys()) state.corrected[i] = 0;
  state.edit.undo.push(s);
  if (await afterEdit('kept the largest piece')) status(`${s.size} voxels in loose pieces removed${rec().status === 'done' ? ' (press Include to save)' : ' and saved'}. Z or Cmd+Z undoes this.`);
}
async function undoStroke() {
  if (!state.label) return;
  if (touchPending()) return;
  const s = state.edit.undo.pop();
  if (!s) { status('Nothing to undo.'); return; }
  for (const [i, from] of s) state.corrected[i] = from;
  if (s.fill) await edit({ artefact_points: (rec().artefact_points || []).slice(0, -1) }, 'artefact fill undone');
  if (await afterEdit('edit undone')) status(`Stroke undone (${s.size} voxels).`);
}
['mousedown', 'mousemove', 'mouseup'].forEach(type => $('nv').addEventListener(type, (e) => {
  if (e.target.closest('#sliceBtns')) return;
  if (type === 'mousemove') { moveCursor(e); state.hoverAxis = state.label ? (canvasPoint(e) || {}).axis : undefined; }
  if (!editing()) return;
  e.stopPropagation(); e.preventDefault();
  if (type === 'mousedown' && e.button === 0 && state.edit.tool === 'fill') artefactClick(e);
  else if (type === 'mousedown' && e.button === 0) {
    state.edit.stroke = new Map();
    state.edit.ref = ['erode', 'dilate'].includes(state.edit.tool) ? state.corrected.slice() : null;
    stroke(e);
  }
  else if (type === 'mousemove' && state.edit.stroke) stroke(e);
  else if (type === 'mouseup') endStroke();
}, true));
document.addEventListener('mouseup', () => state.edit.stroke && endStroke());
$('nv').addEventListener('mouseleave', () => { state.hoverAxis = undefined; });

const WHEEL_STEP = 100;   // wheel travel per slice
// axis: 0 x, 1 y, 2 z (RAS voxels)
function moveSlice(axis, d) {
  if (!state.nv || !state.label || axis === undefined) return;
  const v = [0, 0, 0]; v[axis] = d; state.nv.moveCrosshairInVox(...v);
}
let wheelAcc = 0;
$('nv').addEventListener('wheel', (e) => {
  const p = state.label && !e.ctrlKey && canvasPoint(e);
  if (!p) return;
  e.preventDefault(); e.stopPropagation();
  wheelAcc += e.deltaY;
  while (Math.abs(wheelAcc) >= WHEEL_STEP) { const d = Math.sign(wheelAcc); wheelAcc -= d * WHEEL_STEP; moveSlice(p.axis, d); }
}, { capture: true, passive: false });
const SLICE_DIR = [['Right', 'Left'], ['Forward', 'Back'], ['Up', 'Down']];
function placeSliceButtons() {
  const nv = state.nv, dpr = (nv && nv.uiData.dpr) || 1;
  const html = (nv ? nv.screenSlices : []).filter(t => t.axCorSag <= 2).map(t => {
    const [l, top, w] = t.leftTopWidthHeight.map(v => v / dpr), a = [2, 1, 0][t.axCorSag];
    return `<div class="slicebtns" style="left:${l + w - 34}px;top:${top + 4}px"><button data-axis="${a}" data-d="1" title="${SLICE_DIR[a][0]} one slice (+)">\u25B2</button>`
      + `<button data-axis="${a}" data-d="-1" title="${SLICE_DIR[a][1]} one slice (-)">\u25BC</button></div>`;
  }).join('');
  if ($('sliceBtns').innerHTML !== html) $('sliceBtns').innerHTML = html;
}
$('sliceBtns').addEventListener('click', (e) => { const b = e.target.closest('[data-axis]'); if (b) { moveSlice(+b.dataset.axis, +b.dataset.d); b.blur(); } });
new ResizeObserver(() => requestAnimationFrame(placeSliceButtons)).observe($('nv'));
$('editHere').addEventListener('click', () => {
  if (!state.label || !needRater()) return;
  if (touchPending()) return;
  $('editPanel').hidden = !$('editPanel').hidden; $('touchPanel').hidden = true; $('excludePanel').hidden = true;
  setTool($('editPanel').hidden ? 'nav' : 'paint');
});
document.querySelectorAll('#editPanel [data-tool]').forEach(b => b.addEventListener('click', () => setTool(b.dataset.tool)));
$('brush').addEventListener('input', () => { $('brushV').textContent = $('brush').value; });
$('fillR').addEventListener('input', () => { $('fillRV').textContent = $('fillR').value; });
$('editUndo').addEventListener('click', undoStroke);
$('keepLargest').addEventListener('click', keepLargest);
$('muscles').addEventListener('click', (e) => { const b = e.target.closest('[data-k]'); if (b) pickMuscle(+b.dataset.k); });
$('doneBack').addEventListener('click', () => goItem(() => loadItem(state.idx)));
$('goSessions').addEventListener('click', () => goItem(() => setPass('session')));

document.querySelectorAll('.dial svg').forEach(svg => {
  const dial = svg.closest('.dial'), input = $(dial.dataset.for);
  const turn = (e) => {
    const r = svg.getBoundingClientRect();
    let th = Math.atan2(e.clientX - r.left - r.width / 2, r.top + r.height / 2 - e.clientY) * 180 / Math.PI;
    if (th > 90) th -= 180; else if (th < -90) th += 180;
    const v = Math.max(+input.min, Math.min(+input.max, Math.round((+dial.dataset.sign || 1) * th))) || 0;
    if (+input.value !== v) { input.value = v; input.dispatchEvent(new Event('input')); }
  };
  svg.addEventListener('pointerdown', (e) => { if (!state.label || input.disabled) return; svg.setPointerCapture(e.pointerId); turn(e); });
  svg.addEventListener('pointermove', (e) => { if (svg.hasPointerCapture(e.pointerId)) turn(e); });
  svg.addEventListener('pointerup', (e) => {
    if (!svg.hasPointerCapture(e.pointerId)) return;
    svg.releasePointerCapture(e.pointerId); input.dispatchEvent(new Event('change'));
  });
});

document.addEventListener('click', (e) => {
  const b = e.target.closest('[data-info]');
  if (!b) return;
  const row = b.parentElement;
  let box = row.nextElementSibling;
  if (!box || !box.classList.contains('infobox')) { box = document.createElement('div'); box.className = 'infobox'; box.hidden = true; row.after(box); }
  box.innerHTML = INFO[b.dataset.info]; box.hidden = !box.hidden;
});
$('scanList').addEventListener('click', async (e) => {
  const row = e.target.closest('.scanrow'), b = e.target.closest('[data-g]');
  if (!row) return;
  if (b) { rateScan(+row.dataset.k, +b.dataset.g); return; }
  if (+row.dataset.k !== state.scan) { state.scan = +row.dataset.k; renderScans(); await busy(refreshOverlay); }
});
$('openFolder').addEventListener('click', async () => {
  if (!window.showDirectoryPicker) { status('This browser cannot open folders. Use Chrome or Edge.'); return; }
  try { await openFolder(await window.showDirectoryPicker({ id: 'lats-bids', mode: 'readwrite' })); }
  catch (e) { if (e.name !== 'AbortError') status('Could not open the folder: ' + e.message); }
});
$('reopenFolder').addEventListener('click', async () => {
  const h = await idb('readonly', s => s.get('root'));
  if (h && (await h.requestPermission({ mode: 'readwrite' })) === 'granted') await openFolder(h);
});
$('rater').value = localStorage.getItem('tongueqa_rater') || '';
$('rater').addEventListener('change', () => { $('rater').value = rater(); localStorage.setItem('tongueqa_rater', rater()); });
$('rootPath').addEventListener('change', () => { localStorage.setItem('tongueqa_root:' + (state.root ? state.root.name : ''), $('rootPath').value); $('itkCmd').textContent = itkCommand(); });
$('passTemplate').addEventListener('click', () => goItem(() => setPass('template')));
$('passSession').addEventListener('click', () => goItem(() => setPass('session')));
$('prevItem').addEventListener('click', () => goItem(() => loadItem(state.idx - 1)));
$('nextItem').addEventListener('click', () => goItem(nextItem));
$('nextTodo').addEventListener('click', () => goItem(async () => {
  const n = Q.nextToDo(passItems(), state.records, state.idx);
  if (n === state.idx) lastOne(); else if (n >= 0) await loadItem(n); else showAllDone();
}));
$('itemList').addEventListener('change', () => { $('itemList').blur(); goItem(() => loadItem(+$('itemList').value)); });
$('stepper').addEventListener('click', (e) => { const li = e.target.closest('li'); if (li) goStep(+li.dataset.i); });
$('backStep').addEventListener('click', () => goStep(state.step - 1));
$('nextStep').addEventListener('click', () => goStep(state.step + 1));
$('infoBtn').addEventListener('click', () => { $('stepInfo').hidden = !$('stepInfo').hidden; });
document.querySelector('.grades').addEventListener('click', (e) => { const b = e.target.closest('button'); if (b) rate(+b.dataset.g); });
ML_SLIDERS.forEach(id => {
  $(id).addEventListener('input', () => { $(id + 'V').textContent = $(id).value; drawDials(); midlineLive(); });
  $(id).addEventListener('change', () => busy(async () => { await midlineLive(); await edit({}, 'midline'); }));
});
$('midlineMode').addEventListener('change', () => { $('midlineMode').blur(); busy(async () => { await midlineLive(); await edit({}, 'midline'); }); });
$('mlReset').addEventListener('click', () => busy(async () => { setMidlineControls(defaultMidline()); await midlineLive(); await edit({}, 'midline reset'); }));
$('showCorrected').addEventListener('change', async () => { updateQc(); await busy(refreshOverlay); });
$('showMidline').addEventListener('change', () => midlineLive());
$('midlineFold').addEventListener('toggle', () => { showFold(); midlineLive(); });
$('opacity').addEventListener('input', setOpacity);
$('toggleSeg').addEventListener('click', () => { toggleSeg(); $('toggleSeg').blur(); });
$('notes').addEventListener('change', () => state.label && edit({}, 'notes'));
$('dental').addEventListener('change', () => state.label && edit({}, $('dental').checked ? 'dental artefact noted' : 'dental artefact cleared'));
$('tongueOnly').addEventListener('change', () => state.label && edit({}, $('tongueOnly').checked ? 'whole tongue only' : 'muscle labels usable'));
document.querySelectorAll('.toExclude').forEach(b => b.addEventListener('click', async () => {
  $('excludeReason').value = 'MRI unusable'; await goStep(steps().length - 1); $('excludePanel').hidden = false; $('touchPanel').hidden = true; }));
$('include').addEventListener('click', () => include());
$('needsFix').addEventListener('click', () => include('fix'));
$('touchUp').addEventListener('click', touchUp);
$('reloadEdit').addEventListener('click', () => busy(reloadEdit));
$('undoTouch').addEventListener('click', undoTouch);
$('copyCmd').addEventListener('click', () => navigator.clipboard.writeText($('itkCmd').textContent));
$('exclude').addEventListener('click', () => { $('excludePanel').hidden = false; $('touchPanel').hidden = true; });
$('confirmExclude').addEventListener('click', confirmExclude);

document.addEventListener('keydown', (e) => {
  if (e.target.matches('textarea, select, input:not([type=range]):not([type=checkbox])') || !state.label || state.stepping) return;
  const k = e.key.toLowerCase(), sk = stepKey(), editOpen = !$('editPanel').hidden && sk === 'decide';
  if (state.allDone && k !== '[' && k !== ']') return;
  const undoable = sk === 'decide' && state.pass === 'template';
  if (e.metaKey || e.ctrlKey) { if (undoable && k === 'z' && !e.shiftKey) { e.preventDefault(); undoStroke(); } return; }
  if (editOpen && /^[1-5]$/.test(k)) { if (k !== '5') pickMuscle(+k); }
  else if (/^[1-5]$/.test(k) && sk === 'scans') rateScan(state.scan, +k);
  else if (/^[1-5]$/.test(k) && sk === 'decide') rate(+k);
  else if (k === 'enter') goStep(state.step + 1);
  else if (k === 'b' && state.pass === 'template') { $('showCorrected').checked = !$('showCorrected').checked; updateQc(); busy(refreshOverlay); }
  else if (k === 'h') toggleSeg();
  else if (k === 's' && sk === 'decide' && $('excludePanel').hidden) include();
  else if (k === 'e' && sk === 'decide' && state.pass === 'template') $('editHere').click();
  else if (editOpen && 'npxf'.includes(k)) setTool({ n: 'nav', p: 'paint', x: 'erase', f: 'fill' }[k]);
  else if (undoable && k === 'z') undoStroke();
  else if ((k === '+' || k === '=' || k === '-') && state.hoverAxis !== undefined) moveSlice(state.hoverAxis, k === '-' ? -1 : 1);
  else if (k === '[') goItem(() => loadItem(state.idx - 1));
  else if (k === ']') goItem(nextItem);
  else return;
  e.preventDefault();
});

idb('readonly', s => s.get('root')).then(h => {
  if (h) { $('reopenFolder').textContent = `Reopen ${h.name}`; $('reopenFolder').hidden = false; }
}).catch(() => {});
