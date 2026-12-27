// What the QA app measures and draws. The fixes themselves are LATS's (lats/nodes/autofix.py).
// Volumes are flat typed arrays in C order: idx = (x*ny + y)*nz + z.
// Labels: 0 bg, 1 vertical, 2 superior-long, 3 inferior-long, 4 genioglossus.

const SUPLONG = 2, INFLONG = 3, GENIO = 4;
const CORE = [1, 3, 4];

// The connected pieces of a mask, as voxel lists, in the order their first voxels come.
function components(mask, dims) {
  const [nx, ny, nz] = dims, sx = ny * nz, sy = nz, N = mask.length;
  const seen = new Uint8Array(N), q = new Int32Array(N), comps = [];
  for (let start = 0; start < N; start++) {
    if (!mask[start] || seen[start]) continue;
    let head = 0, tail = 0; q[tail++] = start; seen[start] = 1;
    while (head < tail) {
      const i = q[head++];
      const z = i % nz, rem = (i - z) / nz, y = rem % ny, x = (rem - y) / ny;
      const nb = [];
      if (x > 0) nb.push(i - sx); if (x < nx - 1) nb.push(i + sx);
      if (y > 0) nb.push(i - sy); if (y < ny - 1) nb.push(i + sy);
      if (z > 0) nb.push(i - 1); if (z < nz - 1) nb.push(i + 1);
      for (const k of nb) if (mask[k] && !seen[k]) { seen[k] = 1; q[tail++] = k; }
    }
    comps.push(q.slice(0, tail));
  }
  return comps;
}

export function largestPiece(labels, dims) {
  const comps = components(Uint8Array.from(labels, v => (v > 0 ? 1 : 0)), dims), out = new Int32Array(labels.length);
  for (const i of comps.reduce((b, c) => (c.length > b.length ? c : b), [])) out[i] = labels[i];
  return out;
}

export function fillNearest(labels, holes, dims) {
  const [nx, ny, nz] = dims, sx = ny * nz, sy = nz;
  const out = Int32Array.from(labels);
  const todo = Uint8Array.from(holes);
  for (let i = 0; i < out.length; i++) if (todo[i] && out[i] !== 0) todo[i] = 0;
  while (true) {
    const assign = [];
    for (let i = 0; i < out.length; i++) {
      if (!todo[i]) continue;
      const z = i % nz, y = ((i - z) / nz) % ny, x = ((i - z) / nz - y) / ny;
      const counts = new Map();
      const nb = [];
      if (x > 0) nb.push(i - sx); if (x < nx - 1) nb.push(i + sx);
      if (y > 0) nb.push(i - sy); if (y < ny - 1) nb.push(i + sy);
      if (z > 0) nb.push(i - 1); if (z < nz - 1) nb.push(i + 1);
      for (const j of nb) { const lv = out[j]; if (lv > 0) counts.set(lv, (counts.get(lv) || 0) + 1); }
      if (counts.size) {
        let best = -1, bc = -1;
        for (const k of [...counts.keys()].sort((a, b) => a - b)) if (counts.get(k) > bc) { bc = counts.get(k); best = k; }
        assign.push([i, best]);
      }
    }
    if (!assign.length) break;
    for (const [i, lv] of assign) { out[i] = lv; todo[i] = 0; }
  }
  return out;
}

const median = (a) => { const s = Float64Array.from(a).sort(); const n = s.length; return n % 2 ? s[(n - 1) / 2] : (s[n / 2 - 1] + s[n / 2]) / 2; };

export function tissueBand(image, labels, k = 1.5) {
  const core = [];
  for (let i = 0; i < labels.length; i++) if (CORE.includes(labels[i])) core.push(image[i]);
  const med = median(core);
  const dev = core.map(v => Math.abs(v - med));
  const mad = median(dev) / 0.6745 + 1e-6;
  return [med - k * mad, med + k * mad];
}

export function inv4(A) {   // inverse of an affine (last row 0 0 0 1), as its top three rows
  const [[a, b, d, tx], [e, f, g, ty], [h, i, k, tz]] = A, det = a * (f * k - g * i) - b * (e * k - g * h) + d * (e * i - f * h);
  const R = [[f * k - g * i, d * i - b * k, b * g - d * f], [g * h - e * k, a * k - d * h, d * e - a * g],
    [e * i - f * h, b * h - a * i, a * f - b * e]].map(r => r.map(v => v / det));
  return R.map(r => [...r, -(r[0] * tx + r[1] * ty + r[2] * tz)]);
}

export function tongueCentre(labels, dims) {
  const [, ny, nz] = dims, s = [0, 0, 0];
  let n = 0;
  for (let q = 0; q < labels.length; q++) if (labels[q] > 0) { s[0] += Math.floor(q / (ny * nz)); s[1] += Math.floor(q / nz) % ny; s[2] += q % nz; n++; }
  return s.map(v => v / n);
}

export function qcMetrics(labels, image) {
  let fg = 0, sl = 0, slNt = 0, fgNt = 0;
  const [lo, hi] = tissueBand(image, labels);
  for (let i = 0; i < labels.length; i++) {
    const nt = image[i] < lo || image[i] > hi;
    if (labels[i] > 0) { fg++; if (nt) fgNt++; }
    if (labels[i] === SUPLONG) { sl++; if (nt) slNt++; }
  }
  return {
    suplongOverTongue: sl / Math.max(fg, 1),
    suplongNotTissueFrac: slNt / Math.max(sl, 1),
    tongueNotTissueFrac: fgNt / Math.max(fg, 1),
  };
}

const world = (affine, i, j, k) => [0, 1, 2].map(r => affine[r][0] * i + affine[r][1] * j + affine[r][2] * k + affine[r][3]);

function forEachVoxel(labels, dims, keep, fn) {
  const [nx, ny, nz] = dims;
  for (let i = 0; i < nx; i++) for (let j = 0; j < ny; j++) for (let k = 0; k < nz; k++) {
    const v = labels[(i * ny + j) * nz + k];
    if (keep(v)) fn(i, j, k, v);
  }
}

function smallestEigvec(m) {
  const a = m.map(r => r.slice()), v = [[1, 0, 0], [0, 1, 0], [0, 0, 1]];
  for (let sweep = 0; sweep < 50; sweep++) {
    if (a[0][1] ** 2 + a[0][2] ** 2 + a[1][2] ** 2 < 1e-30) break;
    for (const [p, q] of [[0, 1], [0, 2], [1, 2]]) {
      if (a[p][q] === 0) continue;
      const th = (a[q][q] - a[p][p]) / (2 * a[p][q]);
      const t = (th >= 0 ? 1 : -1) / (Math.abs(th) + Math.sqrt(th * th + 1));
      const c = 1 / Math.sqrt(t * t + 1), s = t * c;
      for (let k = 0; k < 3; k++) { const x = a[k][p], y = a[k][q]; a[k][p] = c * x - s * y; a[k][q] = s * x + c * y; }
      for (let k = 0; k < 3; k++) { const x = a[p][k], y = a[q][k]; a[p][k] = c * x - s * y; a[q][k] = s * x + c * y; }
      for (let k = 0; k < 3; k++) { const x = v[k][p], y = v[k][q]; v[k][p] = c * x - s * y; v[k][q] = s * x + c * y; }
    }
  }
  const i = [1, 2].reduce((best, k) => (a[k][k] < a[best][best] ? k : best), 0);
  return [v[0][i], v[1][i], v[2][i]];
}

const unit = (n) => { const l = Math.hypot(...n); return n.map(x => x / l); };

export function midlinePlane(labels, dims, affine, mode = 'gg') {
  const mean = (keep) => {
    const s = [0, 0, 0]; let n = 0;
    forEachVoxel(labels, dims, keep, (i, j, k) => { world(affine, i, j, k).forEach((w, d) => { s[d] += w; }); n++; });
    return n ? s.map(x => x / n) : null;
  };
  const point = mean(v => v === GENIO) || mean(v => v > 0);
  if (!point) return null;
  let normal = [1, 0, 0];
  if (mode === 'tilt') {
    const c = mean(v => v > 0), m = [[0, 0, 0], [0, 0, 0], [0, 0, 0]]; let n = 0;
    forEachVoxel(labels, dims, v => v > 0, (i, j, k) => {
      const d = world(affine, i, j, k).map((w, r) => w - c[r]); n++;
      for (let r = 0; r < 3; r++) for (let s = 0; s < 3; s++) m[r][s] += d[r] * d[s];
    });
    normal = smallestEigvec(m.map(r => r.map(x => x / n)));
  }
  if (normal[0] < 0) normal = normal.map(x => -x);
  return { point, normal: unit(normal) };
}

export function adjustPlane({ point, normal }, shiftMm = 0, yawDeg = 0, rollDeg = 0) {
  const a = yawDeg * Math.PI / 180, b = rollDeg * Math.PI / 180;
  const ry = [Math.cos(b) * normal[0] + Math.sin(b) * normal[2], normal[1], -Math.sin(b) * normal[0] + Math.cos(b) * normal[2]];
  const n = unit([Math.cos(a) * ry[0] - Math.sin(a) * ry[1], Math.sin(a) * ry[0] + Math.cos(a) * ry[1], ry[2]]);
  return { point: point.map((p, d) => p + shiftMm * n[d]), normal: n };
}

export function lateralCounts(labels, dims, affine, { point, normal }) {
  let left = 0, right = 0;
  forEachVoxel(labels, dims, v => v > 0, (i, j, k) => {
    const w = world(affine, i, j, k);
    if ((w[0] - point[0]) * normal[0] + (w[1] - point[1]) * normal[1] + (w[2] - point[2]) * normal[2] > 0) right++; else left++;
  });
  return { left, right };
}

export function planeMask(labels, dims, affine, { point, normal }, halfMm, pad = 4) {
  const [nx, ny, nz] = dims, lo = [nx, ny, nz], hi = [-1, -1, -1], out = new Uint8Array(labels.length);
  forEachVoxel(labels, dims, v => v > 0, (i, j, k) => [i, j, k].forEach((x, d) => { lo[d] = Math.min(lo[d], x); hi[d] = Math.max(hi[d], x); }));
  for (let i = Math.max(0, lo[0] - pad); i <= Math.min(nx - 1, hi[0] + pad); i++)
    for (let j = Math.max(0, lo[1] - pad); j <= Math.min(ny - 1, hi[1] + pad); j++)
      for (let k = Math.max(0, lo[2] - pad); k <= Math.min(nz - 1, hi[2] + pad); k++) {
        const w = world(affine, i, j, k);
        if (Math.abs((w[0] - point[0]) * normal[0] + (w[1] - point[1]) * normal[1] + (w[2] - point[2]) * normal[2]) <= halfMm)
          out[(i * ny + j) * nz + k] = 1;
      }
  return out;
}

export function shapeChecks(labels, dims, affine, plane = null) {
  const [nx, ny, nz] = dims;
  let cols = 0, capCols = 0;
  for (let x = 0; x < nx; x++) for (let y = 0; y < ny; y++) {
    const b = (x * ny + y) * nz;
    for (let z = nz - 1; z >= 0; z--) if (labels[b + z] > 0) { cols++; if (labels[b + z] === SUPLONG) capCols++; break; }
  }
  const ggRef = !!plane;
  if (!plane) {
    const c = [0, 0, 0]; let n = 0;
    forEachVoxel(labels, dims, v => v > 0, (i, j, k) => { world(affine, i, j, k).forEach((w, d) => { c[d] += w; }); n++; });
    plane = { point: c.map(v => v / Math.max(n, 1)), normal: [1, 0, 0] };
  }
  const { point: p, normal: m } = plane;
  let left = 0, right = 0, gg = 0, ng = 0;
  const rows = Array.from({ length: ny }, () => [0, 0, 0, 0]);   // per coronal slice: summed height and voxels, left then right
  forEachVoxel(labels, dims, v => v === INFLONG || v === GENIO, (i, j, k, v) => {
    const w = world(affine, i, j, k), d = (w[0] - p[0]) * m[0] + (w[1] - p[1]) * m[1] + (w[2] - p[2]) * m[2];
    if (v === INFLONG) { const s = d > 0 ? 2 : 0; rows[j][s] += w[2]; rows[j][s + 1]++; if (d > 0) right++; else left++; } else { gg += d; ng++; }
  });
  const up = rows.filter(r => r[1] && r[3]).map(r => r[2] / r[3] - r[0] / r[1]).sort((a, b) => a - b), h = up.length >> 1;
  return { capPct: cols ? 100 * capCols / cols : 0, ilLeft: left, ilRight: right,
    ilRatio: Math.min(left, right) / Math.max(left, right, 1),
    ilHeightMm: up.length ? (up.length % 2 ? up[h] : (up[h - 1] + up[h]) / 2) : null, ggOffsetMm: ggRef && ng ? gg / ng : null };
}

export const SHAPE_FLAGS = { capPct: (v) => v < 90, ilRatio: (v) => v < 0.5, ilHeightMm: (v) => Math.abs(v) > 5,
  ggOffsetMm: (v) => v !== null && Math.abs(v) > 3 };

// The tongue and the pieces of inferior longitudinal, largest first, seen from the side (front on the right), the front and
// above (front at the top), as SVG paths in voxels; labels in RAS order. scale: mm per voxel; box: the tongue's; at: a
// piece's middle.
export function outlines(labels, dims, zooms) {
  const [, ny, nz] = dims, tongue = [];
  labels.forEach((v, i) => { if (v > 0) tongue.push(i); });
  const parts = components(Uint8Array.from(labels, v => (v === INFLONG ? 1 : 0)), dims).sort((a, b) => b.length - a.length);
  return [['side', 1, 2], ['front', 0, 2], ['above', 0, 1]].map(([view, h, v]) => {
    // The view's cells: column, and row from the top.
    const flat = (list) => [...new Set(Array.from(list, i => {
      const c = [Math.floor(i / (ny * nz)), Math.floor(i / nz) % ny, i % nz];
      return c[h] * dims[v] + dims[v] - 1 - c[v];
    }))].map(k => [Math.floor(k / dims[v]), k % dims[v]]);
    const edge = (cells) => {
      const has = new Set(cells.map(String));
      return cells.flatMap(([a, r]) => [[a - 1, r, `M${a} ${r}v1`], [a + 1, r, `M${a + 1} ${r}v1`], [a, r - 1, `M${a} ${r}h1`], [a, r + 1, `M${a} ${r + 1}h1`]]
        .filter(([x, y]) => !has.has(`${x},${y}`)).map(e => e[2])).join('');
    };
    const range = (cells, k) => cells.reduce(([lo, hi], c) => [Math.min(lo, c[k]), Math.max(hi, c[k] + 1)], [Infinity, -Infinity]);
    const all = flat(tongue), [x0, x1] = range(all, 0), [y0, y1] = range(all, 1);
    return { view, scale: [zooms[h], zooms[v]], box: all.length ? [x0, y0, x1 - x0, y1 - y0] : [0, 0, 1, 1],
      tongue: all.map(([a, r]) => `M${a} ${r}h1v1h-1z`).join(''),
      pieces: parts.map(flat).map(c => ({ d: edge(c), at: [0, 1].map(k => c.reduce((t, q) => t + q[k] + 0.5, 0) / c.length) })) };
  });
}

// Processing assumes RAS voxel order; rasOrder finds the voxel axis nearest each world axis, toRas copies.
export function rasOrder(dims, zooms, affine) {
  const near = [0, 1, 2].map(a => { const c = [0, 1, 2].map(w => Math.abs(affine[w][a])); return c.indexOf(Math.max(...c)); });
  if (new Set(near).size !== 3) throw new Error('voxel axes are too oblique to tell up from left-right');
  const src = [0, 1, 2].map(w => near.indexOf(w)), flip = src.map((a, w) => affine[w][a] < 0);
  const st = [dims[1] * dims[2], dims[2], 1];
  const A = affine.map(r => r.slice());
  for (let r = 0; r < 3; r++) {
    A[r][3] = affine[r][3] + src.reduce((s, a, w) => s + (flip[w] ? affine[r][a] * (dims[a] - 1) : 0), 0);
    for (let w = 0; w < 3; w++) A[r][w] = affine[r][src[w]] * (flip[w] ? -1 : 1);
  }
  return { dims: src.map(a => dims[a]), zooms: src.map(a => zooms[a]), affine: A,
    identity: src.every((a, w) => a === w) && !flip.some(Boolean),
    stride: src.map((a, w) => st[a] * (flip[w] ? -1 : 1)),
    base: src.reduce((s, a, w) => s + (flip[w] ? (dims[a] - 1) * st[a] : 0), 0) };
}

export function toRas(arr, o) {
  if (o.identity) return arr;
  const [nx, ny, nz] = o.dims, [sx, sy, sz] = o.stride, out = new arr.constructor(arr.length);
  let n = 0;
  for (let i = 0; i < nx; i++) for (let j = 0; j < ny; j++) for (let k = 0, q = o.base + i * sx + j * sy; k < nz; k++, q += sz) out[n++] = arr[q];
  return out;
}
