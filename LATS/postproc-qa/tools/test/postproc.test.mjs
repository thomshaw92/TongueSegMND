import { test } from 'node:test';
import assert from 'node:assert';
import * as P from '../../web/js/postproc.js';

const dims = [5, 6, 7], zooms = [1, 0.8, 1.2], L = Int32Array.from({ length: 210 }, (_, i) => (7 * i) % 5);
const close = (a, b, name) => a.forEach((x, i) => assert.ok(Math.abs(x - b[i]) < 1e-9, `${name}: ${a} vs ${b}`));

test('largestPiece keeps only the first of two equal pieces, as LATS does', () => {
  const d = [5, 2, 2], two = new Int32Array(20);
  for (let i = 0; i < 4; i++) { two[i] = 1; two[16 + i] = 3; }
  assert.deepStrictEqual([...P.largestPiece(two, d)], [1, 1, 1, 1, ...new Array(16).fill(0)]);
});

test('tissueBand: the median of vertical, inferior longitudinal and genioglossus, plus or minus 1.5 robust SD', () => {
  close(P.tissueBand([1, 2, 3, 4, 5, 90, 90], [1, 1, 3, 4, 4, 2, 0]), [3 - 1.5 * (1 / 0.6745 + 1e-6), 3 + 1.5 * (1 / 0.6745 + 1e-6)], 'band');
});

test('midline: genioglossus centre, tilt from the tongue\'s shape, shift, turns, left and right', () => {
  const d = [9, 21, 13], M = new Int32Array(9 * 21 * 13).fill(1), c = Math.cos(Math.PI / 18), s = Math.sin(Math.PI / 18);
  const turned = [[c, -s, 0, 3], [s, c, 0, -2], [0, 0, 1, 5], [0, 0, 0, 1]];   // a box, thinnest left to right, turned 10 degrees
  M[(4 * 21 + 10) * 13 + 6] = 4;
  const middle = [4 * c - 10 * s + 3, 4 * s + 10 * c - 2, 11];
  const gg = P.midlinePlane(M, d, turned, 'gg'), tilt = P.midlinePlane(M, d, turned, 'tilt');
  close([...gg.point, ...gg.normal], [...middle, 1, 0, 0], 'genioglossus centre');
  close([...tilt.point, ...tilt.normal], [...middle, c, s, 0], 'tilt');
  close(P.adjustPlane(gg, 0, 10).normal, tilt.normal, 'yaw 10');
  close(P.adjustPlane(gg, 0, 0, 90).normal, [0, 0, -1], 'roll 90');
  const moved = P.adjustPlane(tilt, 1.5);
  close(moved.point, [middle[0] + 1.5 * c, middle[1] + 1.5 * s, 11], 'shift');
  assert.deepStrictEqual(P.lateralCounts(M, d, turned, moved), { left: 6 * 273, right: 3 * 273 });
  assert.deepStrictEqual(P.tongueCentre(M, d), [4, 10, 6]);
});

test('shapeChecks: cap coverage, inferior longitudinal sides, genioglossus offset', () => {
  const dims = [10, 10, 8], [nx, ny, nz] = dims, L = new Int32Array(nx * ny * nz), at = (x, y, z) => (x * ny + y) * nz + z;
  for (let x = 1; x <= 8; x++) for (let y = 1; y <= 8; y++) for (let z = 1; z <= 5; z++) L[at(x, y, z)] = z === 5 ? 2 : 1;
  for (const [x, y] of [[1, 1], [1, 2], [2, 1], [2, 2]]) L[at(x, y, 5)] = 1;
  for (const y of [3, 4, 5, 6]) L[at(2, y, 2)] = 3;
  for (const y of [3, 4]) L[at(7, y, 2)] = 3;
  L[at(5, 5, 2)] = 4; L[at(6, 5, 2)] = 4;
  const eye = [[1, 0, 0, 0], [0, 1, 0, 0], [0, 0, 1, 0], [0, 0, 0, 1]];
  const c = P.shapeChecks(L, dims, eye, { point: [4.5, 0, 0], normal: [1, 0, 0] });
  assert.strictEqual(c.capPct, 100 * 60 / 64);
  assert.deepStrictEqual([c.ilLeft, c.ilRight, c.ilRatio], [4, 2, 0.5]);
  assert.strictEqual(c.ggOffsetMm, 1);
  assert.strictEqual(c.ilHeightMm, 0);
  for (const y of [3, 4]) { L[at(7, y, 2)] = 1; L[at(7, y, 4)] = 3; }
  assert.strictEqual(P.shapeChecks(L, dims, eye, { point: [4.5, 0, 0], normal: [1, 0, 0] }).ilHeightMm, 2);
  assert.ok(P.SHAPE_FLAGS.ilHeightMm(-5.1) && !P.SHAPE_FLAGS.ilHeightMm(5) && !P.SHAPE_FLAGS.ilHeightMm(null));
  assert.deepStrictEqual(Object.keys(P.SHAPE_FLAGS).filter(k => P.SHAPE_FLAGS[k](c[k])), []);
  assert.ok(P.SHAPE_FLAGS.ilRatio(0.49) && P.SHAPE_FLAGS.capPct(89.9) && P.SHAPE_FLAGS.ggOffsetMm(-3.1));
});

test('outlines: pieces of inferior longitudinal numbered by size, front on the right from the side and at the top from above', () => {
  const d = [10, 12, 8], a = new Int32Array(960), put = (l, [x0, x1], [y0, y1], [z0, z1]) => {
    for (let x = x0; x < x1; x++) for (let y = y0; y < y1; y++) for (let z = z0; z < z1; z++) a[(x * 12 + y) * 8 + z] = l;
  };
  put(1, [1, 9], [1, 11], [1, 7]); put(3, [1, 3], [8, 10], [2, 4]); put(3, [7, 9], [2, 8], [2, 4]);
  const [side, front, above] = P.outlines(a, d, [1, 2, 1]);
  assert.deepStrictEqual([side.view, front.view, above.view], ['side', 'front', 'above']);
  assert.deepStrictEqual([side.box, side.scale], [[1, 1, 10, 6], [2, 1]]);
  assert.deepStrictEqual(side.pieces.map(p => p.at), [[5, 5], [9, 5]]);
  assert.deepStrictEqual(front.pieces.map(p => p.at), [[8, 5], [2, 5]]);
  assert.deepStrictEqual(above.pieces.map(p => p.at), [[8, 7], [2, 3]]);
  assert.strictEqual(side.pieces[1].d.match(/M/g).length, 8, 'a 2 by 2 piece has 8 edges');
  assert.deepStrictEqual(P.outlines(new Int32Array(960), d, [1, 1, 1])[0].pieces, []);
});

test('rasOrder: a permuted and flipped copy comes back in order', () => {
  const [nx, ny, nz] = dims, D = [nz, nx, ny], Q = new Int32Array(L.length);
  for (let x = 0; x < nx; x++) for (let y = 0; y < ny; y++) for (let z = 0; z < nz; z++) {   // new axes: -z, x, -y
    Q[((nz - 1 - z) * nx + x) * ny + (ny - 1 - y)] = L[(x * ny + y) * nz + z];
  }
  const A = [[0, zooms[0], 0, 0], [0, 0, -zooms[1], (ny - 1) * zooms[1]], [-zooms[2], 0, 0, (nz - 1) * zooms[2]], [0, 0, 0, 1]];
  const o = P.rasOrder(D, [zooms[2], zooms[0], zooms[1]], A);
  assert.deepStrictEqual([o.dims, o.zooms, o.identity], [dims, zooms, false]);
  o.affine.forEach((r, k) => r.forEach((v, c) => assert.ok(Math.abs(v - (k === c ? (k < 3 ? zooms[k] : 1) : 0)) < 1e-9, 'affine')));
  assert.deepStrictEqual(P.toRas(Q, o), L);
  assert.ok(P.rasOrder(dims, zooms, [[1, 0, 0, 0], [0, 1, 0, 0], [0, 0, 1, 0], [0, 0, 0, 1]]).identity);
});

test('no midline from an empty label map; no genioglossus offset without a midline', () => {
  const eye = [[1, 0, 0, 0], [0, 1, 0, 0], [0, 0, 1, 0], [0, 0, 0, 1]];
  assert.strictEqual(P.midlinePlane(new Int32Array(27), [3, 3, 3], eye, 'tilt'), null);
  const c = P.shapeChecks(L, dims, eye, null);
  assert.strictEqual(c.ggOffsetMm, null);
  assert.ok(!P.SHAPE_FLAGS.ggOffsetMm(c.ggOffsetMm));
});
