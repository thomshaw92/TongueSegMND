"""Automatic fixes of the template and session labels."""
from __future__ import annotations

import statistics

import numpy as np
from nipype.interfaces.utility import Function
from nipype.pipeline import engine as pe
from scipy import ndimage as ndi

from ..config import LatsConfig
from ..utils.paths import labels_dir, lateral_labels_dir, replace_file, sst_dir

VERTICAL, SUPLONG, INFLONG, GENIO = 1, 2, 3, 4
LABELS = (1, 2, 3, 4)
FACE = ndi.generate_binary_structure(3, 1)


def _shift(a, axis, step, edge):
    out = np.full_like(a, edge)
    src, dst = [slice(None)] * 3, [slice(None)] * 3
    src[axis], dst[axis] = (slice(0, -1), slice(1, None)) if step > 0 else (slice(1, None), slice(0, -1))
    out[tuple(dst)] = a[tuple(src)]
    return out


def fill(labels, holes, ban=-1, background=False):
    """Fill holes layer by layer with the most common label next to them. Ties go to the lowest label."""
    out, todo = labels.copy(), holes.copy()
    out[todo] = 0
    vals = np.unique(np.append(out[~todo], 0))
    while todo.any():
        votes = np.zeros(out.shape + (len(vals),), np.int16)
        for axis in range(3):
            for step in (1, -1):
                nb, undecided = _shift(out, axis, step, -1), _shift(todo, axis, step, True)
                ok = ~undecided & (nb >= (0 if background else 1)) & (nb != ban)
                votes += ok[..., None] & (nb[..., None] == vals)
        has = todo & (votes.sum(-1) > 0)
        if not has.any():
            break
        out[has] = vals[votes.argmax(-1)][has]
        todo &= ~has
    return out


def clip_suplong(lab):
    """Remove superior longitudinal below the highest vertical voxel of its column, or below the lowest vertical
    voxel anywhere. The muscles around take its place."""
    vert = lab == VERTICAL
    if not vert.any():
        return lab
    nz = lab.shape[2]
    z = np.arange(nz)
    top_v = np.where(vert.any(2), nz - 1 - np.argmax(vert[:, :, ::-1], axis=2), -1)
    below = (lab == SUPLONG) & ((z < top_v[..., None]) | (z < np.argwhere(vert)[:, 2].min()))
    return fill(lab, below, ban=SUPLONG)


def steep_columns(top, has, zooms, max_deg=60.0):
    """Columns where the top of the tongue is steeper than max_deg along x or y (the back and sides). The slope is
    the gentler of the steps to the two neighbouring columns."""
    lim, steep, t = np.tan(np.radians(max_deg)), np.zeros(has.shape, bool), top.astype(np.float64)
    for ax in (0, 1):
        n = has.shape[ax]
        lo = tuple(slice(0, n - 1) if a == ax else slice(None) for a in (0, 1))
        hi = tuple(slice(1, n) if a == ax else slice(None) for a in (0, 1))
        d = np.where(has[lo] & has[hi], np.abs(t[hi] - t[lo]) * zooms[2] / zooms[ax], np.nan)
        fwd, bwd = np.full(has.shape, np.nan), np.full(has.shape, np.nan)
        fwd[lo], bwd[hi] = d, d
        with np.errstate(invalid="ignore"):
            steep |= has & (np.fmin(fwd, bwd) > lim)
    return steep


def sl_cap(lab, zooms=(1.0, 1.0, 1.0)):
    """Put superior longitudinal over the whole top of the tongue, at its median thickness, wherever vertical or
    genioglossus is the top label. Columns steeper than 60 degrees are left alone."""
    fg = lab > 0
    top = lab.shape[2] - 1 - np.argmax(fg[:, :, ::-1], axis=2)
    tl = np.where(fg.any(2), np.take_along_axis(lab, top[..., None], 2)[..., 0], 0)
    cap = tl == SUPLONG
    if not cap.any():
        return lab
    other = (lab != SUPLONG) & (np.arange(lab.shape[2]) <= top[..., None])
    below = np.where(other.any(2), lab.shape[2] - 1 - np.argmax(other[:, :, ::-1], axis=2), -1)
    t = int(statistics.median_low((top - below)[cap]))
    out = lab.copy()
    vz = np.argwhere(lab == VERTICAL)[:, 2]
    floor = int(vz.min()) if vz.size else 0
    for x, y in zip(*np.nonzero(((tl == VERTICAL) | (tl == GENIO)) & ~steep_columns(top, fg.any(2), zooms))):
        col = out[x, y, max(top[x, y] - t + 1, floor):top[x, y] + 1]
        col[(col == VERTICAL) | (col == GENIO)] = SUPLONG
    return out


def sl_layer(lab, zooms, max_deg=60.0):
    """Make superior longitudinal an even layer under the top of the tongue, with the same volume as before and
    vertical below. The back and sides are left alone."""
    fg = lab > 0
    surf = fg & ~ndi.binary_erosion(fg, FACE, border_value=0)
    g = np.gradient(ndi.gaussian_filter(fg.astype(np.float64), [1.5 / z for z in zooms]), *zooms)
    up = surf & (lab == SUPLONG) & (-g[2] >= np.cos(np.radians(max_deg)) * np.sqrt(g[0] ** 2 + g[1] ** 2 + g[2] ** 2) + 1e-9)
    if not up.any():
        return lab
    depth = ndi.distance_transform_edt(~surf, sampling=zooms).astype(np.float32)
    zone = ((lab == VERTICAL) | (lab == SUPLONG)) & (ndi.distance_transform_edt(~up, sampling=zooms).astype(np.float32) <= depth + 1e-4)
    n = int((zone & (lab == SUPLONG)).sum())
    if not n:
        return lab
    out = lab.copy()
    out[zone] = VERTICAL
    out[zone & (depth <= np.partition(depth[zone], n - 1)[n - 1])] = SUPLONG
    return out


def genio_gap(lab, zooms, mm=4.0):
    """Turn genioglossus within mm of superior longitudinal into vertical."""
    sl = lab == SUPLONG
    if not sl.any():
        return lab
    near = ndi.distance_transform_edt(~sl, sampling=zooms).astype(np.float32) <= mm + 1e-3
    return np.where((lab == GENIO) & near, VERTICAL, lab).astype(lab.dtype)


def unhook(lab, zooms, k=1.25):
    """Turn vertical that hooks under genioglossus into genioglossus: voxels below the genioglossus of their column,
    deeper than k times the median depth of the border between the two, and closer to genioglossus than to the
    rest of vertical."""
    gg, sl = lab == GENIO, lab == SUPLONG
    edge = gg & ndi.binary_dilation(lab == VERTICAL, FACE)
    if not (edge.any() and sl.any()):
        return lab
    d = ndi.distance_transform_edt(~sl, sampling=zooms).astype(np.float32)
    low = gg.argmax(2)
    cand = (lab == VERTICAL) & (np.arange(lab.shape[2])[None, None, :] < low[..., None]) & (d > k * float(np.median(d[edge].astype(np.float64))) + 1e-3)
    rest = (lab == VERTICAL) & ~cand
    if not (cand.any() and rest.any()):
        return lab
    hook = cand & (ndi.distance_transform_edt(~gg, sampling=zooms).astype(np.float32) < ndi.distance_transform_edt(~rest, sampling=zooms).astype(np.float32) - 1e-3)
    return np.where(hook, GENIO, lab).astype(lab.dtype)


def smooth_muscles(lab, zooms, mm=1.0):
    """Smooth the borders between the muscles with a Gaussian (mm). The outline stays, and ties keep their label."""
    fg = lab > 0
    if not fg.any():
        return lab
    w = np.stack([ndi.gaussian_filter((lab == k).astype(np.float64), [mm / z for z in zooms]) for k in LABELS])
    best = np.asarray(LABELS, lab.dtype)[w.argmax(0)]
    own = np.take_along_axis(w, (np.clip(lab, 1, len(LABELS)) - 1)[None].astype(np.intp), 0)[0]
    return np.where(fg & (w.max(0) > own + 1e-9), best, lab).astype(lab.dtype)


def thin_suplong(lab, zooms, keep=0.9):
    """Keep the outer share (keep) of superior longitudinal by depth. Deeper voxels go to the nearest other muscle."""
    sl = lab == SUPLONG
    if not sl.any():
        return lab
    depth = ndi.distance_transform_edt(lab > 0, sampling=zooms).astype(np.float32)
    deep = sl & (depth > np.quantile(depth[sl], keep))
    out = fill(lab, deep, ban=SUPLONG)
    return fill(out, deep & (out == 0))


def band(image, mask, k=2.0):
    inner = ndi.binary_erosion(mask, FACE, iterations=2)
    v = image[inner if inner.sum() >= 50 else mask]
    med = float(np.median(v))
    sd = float(np.median(np.abs(v - med))) / 0.6745 + 1e-6
    return med - k * sd, med + k * sd


def trim(lab, image, label, lo, hi, layers):
    """Remove up to layers surface layers of one muscle where the intensity is outside [lo, hi]."""
    out, outside = lab.copy(), (image < lo) | (image > hi)
    for _ in range(layers):
        fg = out > 0
        kill = fg & ~ndi.binary_erosion(fg, FACE, border_value=0) & outside & (out == label)
        if not kill.any():
            break
        out[kill] = 0
    return out


def follow_dorsum(pre, post):
    """Stretch the labels from before the trim to the trimmed outline, column by column."""
    out = post.copy()
    for x, y in zip(*np.nonzero((pre > 0).any(2) & (post > 0).any(2))):
        p, q = np.nonzero(pre[x, y])[0], np.nonzero(post[x, y])[0]
        p0, p1, q0, q1 = int(p[0]), int(p[-1]), int(q[0]), int(q[-1])
        for z in range(q0, q1 + 1):
            if post[x, y, z]:
                zs = p0 + (int(np.floor((z - q0) * (p1 - p0) / (q1 - q0) + 0.5)) if q1 > q0 else 0)
                if pre[x, y, zs]:
                    out[x, y, z] = pre[x, y, zs]
    return out


def order_inflong(lab):
    """Remove inferior longitudinal above the lowest superior longitudinal voxel of its column, or in the top
    quarter of the tongue in its coronal slice. The neighbours take its place."""
    sl, z = lab == SUPLONG, np.arange(lab.shape[2])[None, None, :]
    low = np.where(sl.any(2), sl.argmax(2), lab.shape[2])
    fg = (lab > 0).any(0)
    top, bot = lab.shape[2] - 1 - np.argmax(fg[:, ::-1], 1), np.argmax(fg, 1)
    bad = (lab == INFLONG) & ((z > low[..., None]) | (z > (top - 0.25 * (top - bot))[None, :, None]))
    return fill(lab, bad, ban=INFLONG) if bad.any() else lab


def dark_cut(lab, image, k=3.0, floor=0.35):
    """Remove thick dark parts of the tongue that touch the outside. Parts centred in the lowest share (floor) of
    the tongue stay, because the base of genioglossus is darker."""
    fg = lab > 0
    if not fg.any():
        return lab
    dark = ndi.binary_opening(fg & (image < band(image, fg, k)[0]), FACE, iterations=2)
    cc, n = ndi.label(dark & ndi.binary_propagation(~fg, FACE, mask=dark | ~fg), FACE)
    z = np.nonzero(fg.any((0, 1)))[0]
    centre = np.array(ndi.mean(np.broadcast_to(np.arange(lab.shape[2]), lab.shape), cc, np.arange(1, n + 1)))
    cut = np.r_[False, centre >= z[0] + floor * (z[-1] - z[0])]
    return np.where(cut[cc], 0, lab).astype(lab.dtype)


def dark_share(lab, image, k=2.0):
    """Percent of the tongue that the dark cut would remove at k robust SDs."""
    fg = lab > 0
    return round(100.0 * float((fg & (dark_cut(lab, image, k) == 0)).sum()) / max(int(fg.sum()), 1), 2)


def smooth(lab, zooms, mm=2.0):
    """Smooth the outline by mm. Only removes voxels, so no voxel changes muscle."""
    keep = ndi.gaussian_filter((lab > 0).astype(np.float32), [mm / z for z in zooms]) >= 0.5
    return np.where(keep, lab, 0).astype(lab.dtype)


def drop_pieces(lab, zooms, labels=LABELS):
    """Give pieces smaller than a quarter of the muscle's largest piece to the labels around them (inferior
    longitudinal: pieces under 50 mm3)."""
    keep = np.zeros_like(lab)
    il_min = int(np.ceil(50.0 / float(np.prod(zooms))))
    for k in labels:
        cc, n = ndi.label(lab == k, FACE)
        if not n:
            continue
        sizes = np.bincount(cc.ravel())
        sizes[0] = 0
        ok = sizes >= (il_min if k % 100 == INFLONG else 0.25 * sizes.max())
        ok[0] = False
        keep[ok[cc]] = k
    return fill(keep, (lab > 0) & (keep == 0), background=True)


def one_piece(lab, zooms):
    """Keep the largest piece of vertical, superior longitudinal and genioglossus, and pieces of inferior
    longitudinal of at least 50 mm3. The rest goes to the muscles around."""
    keep = lab.copy()
    for k in LABELS:
        cc, n = ndi.label(lab == k, FACE)
        if n > 1:
            sizes = np.bincount(cc.ravel())[1:]
            stay = sizes * float(np.prod(zooms)) >= 50.0 if k == INFLONG else np.arange(n) == sizes.argmax()
            if stay.any():
                keep[~np.r_[True, stay][cc]] = 0
    holes = (lab > 0) & (keep == 0)
    return fill(keep, holes) if holes.any() else lab


def largest_piece(lab):
    cc, n = ndi.label(lab > 0, FACE)
    if n < 2:
        return lab
    return np.where(cc == np.bincount(cc.ravel())[1:].argmax() + 1, lab, 0).astype(lab.dtype)


def genio_rules(lab, zooms):
    """Remove genioglossus at the side or top of the tongue, more than 4 mm in front of vertical, more than 11 mm in
    front of superior longitudinal, or in front of both, per sagittal slice."""
    gg = lab == GENIO
    if not gg.any():
        return lab
    fg = lab > 0
    x, y, z = np.indices(lab.shape)
    mid = np.median(np.nonzero(fg)[0])

    def extent(mask, coord, axes, high):
        e = np.where(mask, coord, -np.inf if high else np.inf)
        e = e.max(axis=axes) if high else e.min(axis=axes)
        return np.where(np.isfinite(e), e, np.nan)

    with np.errstate(invalid="ignore"):
        right, left = extent(fg & ~gg & (x >= mid), x, (0, 2), True), extent(fg & ~gg & (x < mid), x, (0, 2), False)
        bad = (x >= mid) & ((x - right[None, :, None]) * zooms[0] > 0.5)
        bad |= (x < mid) & ((left[None, :, None] - x) * zooms[0] > 0.5)
        bad |= z > extent(lab == VERTICAL, z, (0, 2), True)[None, :, None]
        bad |= (y - extent(lab == VERTICAL, y, (1, 2), True)[:, None, None]) * zooms[1] > 4.0
        bad |= (y - extent(lab == SUPLONG, y, (1, 2), True)[:, None, None]) * zooms[1] > 11.0
        bad |= y > np.fmax(extent(lab == VERTICAL, y, (1, 2), True), extent(lab == SUPLONG, y, (1, 2), True))[:, None, None]
    bad &= gg
    if not bad.any():
        return lab
    out = np.where(bad, 0, lab).astype(lab.dtype)
    enclosed = bad & ndi.binary_fill_holes(out > 0)
    return fill(out, enclosed, ban=GENIO) if enclosed.any() else out


def shave_side(lab, labels=(VERTICAL, SUPLONG)):
    """Remove the outermost side voxel of vertical and superior longitudinal."""
    fg = lab > 0
    side = np.zeros_like(fg)
    side[1:-1] = fg[1:-1] & (~fg[:-2] | ~fg[2:])
    return np.where(side & np.isin(lab, labels), 0, lab).astype(lab.dtype)


def autofix(lab, image, zooms, sl_layers=2, il_layers=3, k=2.0, tongue_prob=None, prob_cut=0.0, dark_sd=3.0, shave=True,
            dark_image=None):
    """All fixes in order, on arrays in RAS order. Returns the labels and the voxels changed by each step. The dark
    cut uses dark_image if given, otherwise image."""
    changed = {}

    def step(name, new, old):
        changed[name] = int((new != old).sum())
        return new

    out = step("cap", sl_cap(lab, zooms), lab)
    out = step("thin", thin_suplong(out, zooms), out)
    out = step("clip", clip_suplong(out), out)
    # band measured before the cap
    out = step("trim", follow_dorsum(out, trim(out, image, SUPLONG, *band(image, lab == SUPLONG, k), sl_layers)), out)
    out = step("trim_il", trim(out, image, INFLONG, *band(image, out == INFLONG, k), il_layers), out)
    out = step("order", order_inflong(out), out)
    if dark_sd:
        out = step("dark", dark_cut(out, image if dark_image is None else dark_image, dark_sd), out)
    if prob_cut:
        some = np.where(tongue_prob > 0, out, 0)
        out = step("prob_cut", fill(some, (some > 0) & (tongue_prob < prob_cut), background=True), out)
        out = step("cap_after_cut", sl_cap(out, zooms), out)
    out = step("smooth", smooth(out, zooms), out)
    out = step("genio", genio_rules(out, zooms), out)
    if shave:
        out = step("shave", shave_side(out), out)
    out = step("pieces", drop_pieces(out, zooms), out)
    out = step("largest", largest_piece(out), out)
    out = step("order_again", order_inflong(out), out)
    out = step("cap_again", sl_cap(out, zooms), out)
    out = step("layer", sl_layer(out, zooms), out)
    out = step("smooth_muscles", smooth_muscles(out, zooms), out)
    out = step("genio_gap", genio_gap(out, zooms), out)
    out = step("unhook", unhook(out, zooms), out)
    out = step("clip_again", clip_suplong(out), out)
    out = step("cap_last", sl_cap(out, zooms), out)
    out = step("one_piece", one_piece(out, zooms), out)
    return out, changed


def _tongue_n4(image_path, labels, output_dir):
    """N4 inside the tongue."""
    import subprocess
    from pathlib import Path

    import nibabel as nib

    z = labels.header.get_zooms()[:3]
    mask = ndi.binary_dilation(np.asanyarray(labels.dataobj) > 0.5, FACE, iterations=max(1, round(5 / min(z))))
    mpath, opath = Path(output_dir) / "autofix_n4_mask.nii.gz", Path(output_dir) / "T_template0_tongueN4.nii.gz"
    nib.save(nib.Nifti1Image(mask.astype(np.uint8), labels.affine), str(mpath))
    replace_file(opath, lambda tmp: subprocess.run(
        ["N4BiasFieldCorrection", "-d", "3", "-i", str(image_path), "-x", str(mpath), "-o", str(tmp),
         "-s", "1", "-c", "[100x100x100x100,1e-7]", "-b", "[30]"], check=True, capture_output=True))
    img = np.asanyarray(nib.load(str(opath)).dataobj).astype(np.float32)
    mpath.unlink()
    return img


def _autofix(sst_labels, sst_image, output_dir, sl_layers=2, il_layers=3, k=2.0, probs="", prob_cut=0.0, dark_sd=3.0, shave=True,
             dark_on="n4"):
    import json
    from pathlib import Path

    import nibabel as nib
    import numpy as np
    from nibabel.orientations import apply_orientation, axcodes2ornt, io_orientation, ornt_transform

    from lats.nodes.autofix import _tongue_n4, autofix
    from lats.utils.paths import replace_file, replace_text

    Path(output_dir).mkdir(parents=True, exist_ok=True)
    li, ii = nib.load(sst_labels), nib.load(sst_image)
    if li.shape[:3] != ii.shape[:3]:
        raise ValueError(f"autofix: labels {li.shape} and template {ii.shape} differ")
    own, ras = io_orientation(li.affine), axcodes2ornt("RAS")
    lab = apply_orientation(np.rint(np.asanyarray(li.dataobj)).astype(np.int16), ornt_transform(own, ras))
    img = apply_orientation(_tongue_n4(sst_image, li, output_dir), ornt_transform(own, ras))
    zooms = np.zeros(3)
    zooms[own[:, 0].astype(int)] = li.header.get_zooms()[:3]
    tp = None
    if prob_cut:
        if not probs:
            raise ValueError("--prob-cut needs the segmenter's probabilities (sst_seg_probs.nii.gz)")
        p = np.asanyarray(nib.load(probs).dataobj)
        if p.shape[:3] != li.shape[:3]:
            raise ValueError(f"autofix: probabilities {p.shape} and labels {li.shape} differ")
        tongue = (p if p.ndim == 3 else 1 - p[..., 0]).astype(np.float32)  # 3D: tongue probability
        replace_file(Path(output_dir) / "sst_seg_tongue_prob.nii.gz", lambda tmp: nib.save(nib.Nifti1Image(tongue, li.affine), tmp))
        tp = apply_orientation(tongue, ornt_transform(own, ras))
    dark = apply_orientation(np.asanyarray(ii.dataobj).astype(np.float32), ornt_transform(io_orientation(ii.affine), ras)) \
        if dark_on == "template" else None
    out, changed = autofix(lab, img, zooms, sl_layers, il_layers, k, tp, prob_cut, dark_sd, shave, dark)
    hdr = li.header.copy()
    hdr.set_data_dtype(np.uint8)
    path = Path(output_dir) / "sst_seg_autofix.nii.gz"
    fixed = nib.Nifti1Image(apply_orientation(out, ornt_transform(ras, own)).astype(np.uint8), li.affine, hdr)
    replace_file(path, lambda tmp: nib.save(fixed, tmp))
    settings = {"sl_trim_layers": sl_layers, "il_trim_layers": il_layers, "trim_sd": k, "smooth_mm": 2.0, "smooth": "outline only", "sl_cap": "whole dorsum (vertical or genioglossus on top, surface under 60 degrees), again last", "sl_thin_keep": 0.9, "sl_clip": "none underneath vertical, per column", "sl_layer": "even depth under the upward-facing dorsum it covers (under 60 degrees), volume kept", "muscle_smooth_mm": 1.0, "genio_gap_mm": 4.0, "il_order": "none above superior longitudinal in its column or in the top quarter of its coronal slice, again before the last cap", "unhook_k": 1.25, "one_piece": "vertical, superior longitudinal, genioglossus; inferior longitudinal without pieces under 50 mm3; last", "prob_cut": prob_cut, "dark_sd": dark_sd, "dark_on": dark_on, "dark_floor": "pieces centred in the lowest 35% of the tongue's height stay", "side_shave": shave}
    replace_text(Path(output_dir) / "autofix.json", json.dumps({"settings": settings, "changed": changed}, indent=2) + "\n")
    return str(path)


def _fix_session(labels, lateral, timepoint_idx, labels_dir, lateral_dir):
    """Remove loose pieces from the labels of one session."""
    from pathlib import Path

    import nibabel as nib
    import numpy as np

    from lats.nodes.autofix import drop_pieces, largest_piece

    src = nib.load(labels)
    lab = np.rint(np.asanyarray(src.dataobj)).astype(np.int16)
    out = np.zeros_like(lab)
    if lab.any():
        idx = np.argwhere(lab > 0)
        box = tuple(slice(a, b) for a, b in zip(np.maximum(idx.min(0) - 8, 0), np.minimum(idx.max(0) + 9, lab.shape)))
        z, classes = src.header.get_zooms()[:3], [int(v) for v in np.unique(lab[box]) if v > 0]
        out[box] = largest_piece(drop_pieces(lab[box], z, labels=classes))
    hdr = src.header.copy()
    hdr.set_data_dtype(np.uint8)

    def save(arr, d):
        Path(d).mkdir(parents=True, exist_ok=True)
        p = Path(d) / f"tp{timepoint_idx:02d}.nii.gz"
        nib.save(nib.Nifti1Image(arr.astype(np.uint8), src.affine, hdr), str(p))
        return str(p)

    return save(out % 100 if lateral else out, labels_dir), (save(out, lateral_dir) if lateral else "")


def build_session_fix(config: LatsConfig, lateral: bool) -> pe.MapNode:
    node = pe.MapNode(Function(input_names=["labels", "lateral", "timepoint_idx", "labels_dir", "lateral_dir"],
                               output_names=["fixed_labels", "fixed_lateral"], function=_fix_session), name="session_fix",
                      iterfield=["labels", "timepoint_idx"])
    node.inputs.timepoint_idx, node.inputs.lateral = list(range(config.n_timepoints)), lateral
    node.inputs.labels_dir = str(labels_dir(config.output_prefix))
    node.inputs.lateral_dir = str(lateral_labels_dir(config.output_prefix))
    return node


def build_autofix(config: LatsConfig, name: str = "autofix", output_dir=None) -> pe.Node:
    node = pe.Node(Function(input_names=["sst_labels", "sst_image", "output_dir", "sl_layers", "il_layers", "k", "probs", "prob_cut", "dark_sd", "shave", "dark_on"],
                            output_names=["fixed_seg"], function=_autofix), name=name)
    node.inputs.output_dir = str(output_dir or sst_dir(config.output_prefix))
    node.inputs.sl_layers, node.inputs.il_layers, node.inputs.k = config.sl_trim_layers, config.il_trim_layers, config.trim_sd
    node.inputs.prob_cut, node.inputs.dark_sd, node.inputs.shave = config.prob_cut, config.dark_sd, config.side_shave
    node.inputs.dark_on = config.dark_on
    return node
