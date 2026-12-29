"""Tempered Bayes: the network's probabilities, tempered, times a prior from the registered atlases' votes."""
from __future__ import annotations

import numpy as np

TURNED = 25.0      # degrees between the network's and the atlases' muscles above which the atlases name the muscles


def tempered_bayes(probs, votes, temperature=1.5, eps=0.01):
    """probs: the network softmax [background, 1..K]; votes: per voxel, how many atlases gave each of those classes.

    q = probs^(1/T) x prior, prior = (votes + eps) normalised, then q normalised. Without votes the prior is uniform and
    the network decides. Returns (argmax labels, q).
    """
    net = np.clip(np.asarray(probs, np.float32), 0, None)
    net /= np.maximum(net.sum(-1, keepdims=True), 1e-9)
    prior = np.asarray(votes, np.float32) + eps
    prior /= prior.sum(-1, keepdims=True)
    q = net ** (1 / temperature) * prior
    q /= np.maximum(q.sum(-1, keepdims=True), 1e-12)
    return q.argmax(-1), q


def degrees_apart(labels, votes, affine, least=50):
    """Angle between the network's and the atlases' (most votes) line from the middle of superior longitudinal to the middle
    of genioglossus; NaN where either has under ``least`` voxels of one of the two, or both in one place."""
    def line(lab):
        sl, gg = np.argwhere(lab == 2), np.argwhere(lab == 4)
        if min(len(sl), len(gg)) < least:
            return np.full(3, np.nan)
        v = np.asarray(affine)[:3, :3] @ (np.median(gg, 0) - np.median(sl, 0))
        return v / (np.linalg.norm(v) or np.nan)
    return float(np.degrees(np.arccos(np.clip(line(labels) @ line(votes.argmax(-1)), -1, 1))))


def atlas_muscles(labels, tongue_prob, votes, affine, temperature=1.5, eps=0.01):
    """For a network that has the muscles turned round: the atlases alone name the muscles (most votes, or those of the
    nearest voxel with any). Tongue against background is tempered Bayes on the two. What the network calls inferior
    longitudinal or genioglossus above the tongue of most atlases gets tongue probability 0 but keeps a label, so that
    autofix drops it after the dark cut, not before. Returns (labels, q) like tempered_bayes."""
    from scipy import ndimage as ndi
    votes, tongue = np.asarray(votes), np.sum(votes[..., 1:], -1, dtype=np.float32)
    up = int(np.argmax(np.abs(affine[2, :3])))
    height = np.sign(affine[2, up]) * np.arange(tongue.shape[up]).reshape([-1 if a == up else 1 for a in range(3)])
    top = np.where(tongue > votes[..., 0], height, -np.inf).max(up, keepdims=True)
    above = np.isin(np.rint(labels), (3, 4)) & (height > top) & np.isfinite(top)
    p = np.clip(np.asarray(tongue_prob, np.float32), 0, 1)
    q = tempered_bayes(np.stack([1 - p, p], -1), np.stack([votes[..., 0], tongue], -1), temperature, eps)[1][..., 1]
    near = ndi.distance_transform_edt(tongue == 0, return_distances=False, return_indices=True)
    muscle = votes[..., 1:].argmax(-1)[tuple(near)] + 1
    labels, q = np.where(q > 0.5, muscle, 0), np.where(above, 0, q)
    out = np.where(np.arange(5) == muscle[..., None], q[..., None], 0)
    out[..., 0] = 1 - q
    return labels, out
