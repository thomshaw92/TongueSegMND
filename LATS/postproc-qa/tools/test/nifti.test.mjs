// The NIfTI reader must reproduce the nibabel-written phantoms voxel for voxel.
import { test } from 'node:test';
import assert from 'node:assert';
import { readFileSync } from 'node:fs';
import { fileURLToPath } from 'node:url';
import { dirname, join } from 'node:path';
import { readNifti, sameAffine, writeNiftiLabels } from '../../web/js/nifti.js';

const G = join(dirname(fileURLToPath(import.meta.url)), '..', 'golden');
const nii = (n) => { const b = readFileSync(join(G, n)); return readNifti(b.buffer.slice(b.byteOffset, b.byteOffset + b.length)); };
const json = (n) => JSON.parse(readFileSync(join(G, n), 'utf8'));

// exact match: same dims and no differing voxel
const same = (got, want, name) => {
  assert.deepStrictEqual(got.dims, want.dims, `${name}: dims`);
  let diff = 0;
  for (let i = 0; i < want.data.length; i++) if (got.dataC[i] !== want.data[i]) diff++;
  assert.strictEqual(diff, 0, `${name}: ${diff} voxels differ`);
};

test('readNifti: uint8 label phantom', () => same(nii('phantom_label.nii'), json('phantom_label.json'), 'labels'));
test('readNifti: float32 image phantom', () => same(nii('phantom_image.nii'), json('phantom_image.json'), 'image'));
test('writeNiftiLabels -> readNifti round trip', () => {
  const lab = nii('phantom_label.nii');
  const bytes = writeNiftiLabels(lab.header, lab.dataC, lab.dims);
  same(readNifti(bytes.buffer), json('phantom_label.json'), 'round trip');
});
test('readNifti: qform-only affine (rotated, reflected) matches nibabel', () => {
  const got = nii('phantom_qform.nii').affine, want = json('phantom_qform.json').affine;
  want.forEach((r, i) => r.forEach((v, j) => assert.ok(Math.abs(got[i][j] - v) < 1e-5, `affine[${i}][${j}] ${got[i][j]} vs ${v}`)));
});
test('writeNiftiLabels refuses values outside uint8', () => {
  const lab = nii('phantom_label.nii');
  const d = Int32Array.from(lab.dataC); d[0] = 256;
  assert.throws(() => writeNiftiLabels(lab.header, d, lab.dims), /256/);
});
test('readNifti: no sform or qform gives nibabel\'s fallback affine; sameAffine', () => {
  const b = readFileSync(join(G, 'phantom_label.nii')), buf = b.buffer.slice(b.byteOffset, b.byteOffset + b.length);
  new DataView(buf).setInt16(252, 0, true); new DataView(buf).setInt16(254, 0, true);
  const got = readNifti(buf).affine;
  const want = [[-1, 0, 0, 10.5], [0, 0.800000011920929, 0, -10.000000149011612], [0, 0, 1.2000000476837158, -13.800000548362732], [0, 0, 0, 1]];
  assert.ok(sameAffine(got, want, 1e-9), JSON.stringify(got));
  assert.ok(!sameAffine(got, nii('phantom_label.nii').affine), 'differs from the sform');
});
