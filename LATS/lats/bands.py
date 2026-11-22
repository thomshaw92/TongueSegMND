"""Band profiles of Jacobian volume change along the tongue, from a finished multi-session LATS run."""
from __future__ import annotations

import argparse
import csv
import json
import sys
from pathlib import Path

import nibabel as nib
import numpy as np

from .utils.paths import jacobian_dir, manifest_path, sst_dir, stats_dir

AXES = {"ap": 1, "si": 2}
SIDES = {"both": None, "left": 1, "right": 2}


def _canonical(path):
    """Load an image in RAS orientation, returning (data, affine)."""
    img = nib.as_closest_canonical(nib.load(str(path)))
    return np.asarray(img.get_fdata()), img.affine


def _reported(path):
    """Read LATS's per-label Jacobian figures: {label_id: (name, jac_volume_mm3, mean_logjac)}."""
    rows = [line.split("\t") for line in Path(path).read_text().splitlines() if line.strip()]
    return {int(r[0]): (r[1], float(r[2]), float(r[3])) for r in rows}


def band_rows(out: Path, n: int = 10, axis: str = "ap") -> list[dict]:
    """Per timepoint, band, label and side: Jacobian volume and mean log-Jacobian."""
    out = Path(out)
    timepoints = json.loads(manifest_path(out).read_text())["timepoints"]
    if len(timepoints) < 2:
        raise ValueError(f"{out} is a single-session run; band profiles need a multi-session run")
    lat, affine = _canonical(sst_dir(out) / "sst_seg_lateralised.nii.gz")
    lat = np.rint(lat).astype(int)
    tongue = lat > 0
    muscle, side = lat[tongue] % 100, lat[tongue] // 100
    coord = nib.affines.apply_affine(affine, np.argwhere(tongue))[:, AXES[axis]]
    lo, hi = np.percentile(coord, [1, 99])
    position = np.clip((hi - coord) / (hi - lo), 0, 1)
    band = np.minimum((position * n).astype(int), n - 1)
    voxel_mm3 = abs(np.linalg.det(affine[:3, :3]))
    rows = []
    for tp in timepoints:
        tag = f"tp{tp['index']:02d}"
        jac, jac_affine = _canonical(jacobian_dir(out) / f"{tag}_jacobian.nii.gz")
        logjac, _ = _canonical(jacobian_dir(out) / f"{tag}_logjacobian.nii.gz")
        if jac.shape != lat.shape or not np.allclose(jac_affine, affine, atol=1e-4):
            raise ValueError(f"{out}: {tag} Jacobian and template labels are on different grids")
        jac, logjac = jac[tongue], logjac[tongue]
        reported = _reported(jacobian_dir(out) / f"{tag}_jacobian_volumes.txt")
        add_logjac = reported[0][2] - logjac.mean()
        scale_vol = np.exp(add_logjac)
        for label_id, (name, jac_total, logjac_mean) in sorted(reported.items()):
            in_label = np.ones(muscle.size, bool) if label_id == 0 else muscle == label_id
            if not np.isclose(jac[in_label].sum() * voxel_mm3 * scale_vol, jac_total, rtol=1e-5) or \
                    not np.isclose(logjac[in_label].mean() + add_logjac, logjac_mean, atol=2e-6):
                raise ValueError(f"{out}: the template labels do not reproduce LATS's own figures for {tag} "
                                 f"{name}; refusing to write bands from mismatched labels")
            for side_name, side_code in SIDES.items():
                m = in_label if side_code is None else in_label & (side == side_code)
                count = np.bincount(band[m], minlength=n)
                jac_sum = np.bincount(band[m], weights=jac[m], minlength=n)
                logjac_sum = np.bincount(band[m], weights=logjac[m], minlength=n)
                for b in np.flatnonzero(count):
                    rows.append({
                        "input": Path(tp["image"]).name, "timepoint": tp["index"], "band": int(b) + 1,
                        "position": round((b + 0.5) / n, 4), "label_id": label_id, "label": name,
                        "side": side_name,
                        "jac_volume_mm3": round(jac_sum[b] * voxel_mm3 * scale_vol, 4),
                        "mean_logjac": round(logjac_sum[b] / count[b] + add_logjac, 6),
                    })
    return rows


def main(argv=None) -> int:
    p = argparse.ArgumentParser(prog="python -m lats.bands", description=__doc__)
    p.add_argument("runs", nargs="+", type=Path, help="finished multi-session LATS output folders")
    p.add_argument("-n", "--bands", type=int, default=10, help="number of equal-width bands (default 10)")
    p.add_argument("--axis", choices=AXES, default="ap",
                   help="ap: tongue tip (0) to root (1), the default; si: top (0) to bottom (1)")
    args = p.parse_args(argv)
    failed = 0
    for out in args.runs:
        if not (stats_dir(out) / "volumes.csv").is_file():
            print(f"skipping {out}: no stats/volumes.csv", file=sys.stderr)
            continue
        try:
            rows = band_rows(out, args.bands, args.axis)
            path = stats_dir(out) / f"bands_{args.axis}{args.bands}.csv"
            with path.open("w", newline="") as f:
                writer = csv.DictWriter(f, fieldnames=list(rows[0]))
                writer.writeheader()
                writer.writerows(rows)
        except Exception as e:
            failed += 1
            print(f"{out}: {e}", file=sys.stderr)
            continue
        print(path)
    return 1 if failed else 0


if __name__ == "__main__":
    raise SystemExit(main())
