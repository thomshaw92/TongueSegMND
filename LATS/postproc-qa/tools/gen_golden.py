"""Write the images the NIfTI reader's tests need, saved by nibabel, to tools/golden/."""
import json
from pathlib import Path

import nibabel as nib
import numpy as np

OUT = Path(__file__).parent / "golden"
OUT.mkdir(exist_ok=True)
rng = np.random.default_rng(0)
lab = rng.integers(0, 5, (22, 26, 24), np.uint8)
for name, a in (("phantom_label", lab), ("phantom_image", rng.random(lab.shape, np.float32))):
    nib.save(nib.Nifti1Image(a, np.diag([1.0, 0.8, 1.2, 1.0])), OUT / f"{name}.nii")
    (OUT / f"{name}.json").write_text(json.dumps({"dims": a.shape, "data": a.ravel().tolist()}))
# qform only, rotated and reflected (qfac -1), to test the reader's quaternion affine
q = nib.Nifti1Image(lab, None)
q.set_qform(np.array([[0, 0, -1.2, 40.0], [1.0, 0, 0, 12.5], [0, 0.8, 0, -7.0], [0, 0, 0, 1]]), code=1)
q.set_sform(None, code=0)
nib.save(q, OUT / "phantom_qform.nii")
(OUT / "phantom_qform.json").write_text(json.dumps({"affine": q.get_qform().tolist()}))
