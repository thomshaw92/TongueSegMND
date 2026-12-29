"""Combine the network's probabilities with the votes of the registered atlases."""
from __future__ import annotations

import numpy as np

TURNED = 25.0  # above this angle (degrees) between network and atlases, the atlases name the muscles


def tempered_bayes(probs, votes, temperature=1.5, eps=0.01):
    """q = probs^(1/T) x (votes + eps), normalised. Without votes, the network decides.

    probs: network softmax, background first. votes: number of atlases per class. Returns (labels, q)."""
    net = np.clip(np.asarray(probs, np.float32), 0, None)
    net /= np.maximum(net.sum(-1, keepdims=True), 1e-9)
    prior = np.asarray(votes, np.float32) + eps
    prior /= prior.sum(-1, keepdims=True)
    q = net ** (1 / temperature) * prior
    q /= np.maximum(q.sum(-1, keepdims=True), 1e-12)
    return q.argmax(-1), q


def degrees_apart(labels, votes, affine, least=50):
    """Angle in degrees between the network and the atlases, of the line from the middle of superior longitudinal to
    the middle of genioglossus. NaN if either muscle has fewer than least voxels."""
    def line(lab):
        sl, gg = np.argwhere(lab == 2), np.argwhere(lab == 4)
        if min(len(sl), len(gg)) < least:
            return np.full(3, np.nan)
        v = np.asarray(affine)[:3, :3] @ (np.median(gg, 0) - np.median(sl, 0))
        return v / (np.linalg.norm(v) or np.nan)
    return float(np.degrees(np.arccos(np.clip(line(labels) @ line(votes.argmax(-1)), -1, 1))))


def atlas_muscles(labels, tongue_prob, votes, affine, temperature=1.5, eps=0.01):
    """Labels for a network that has the muscles turned round. The atlases name the muscles by most votes, and
    network and atlases still decide together what is tongue. Inferior longitudinal and genioglossus of the
    network above the tongue of most atlases get tongue probability 0. They keep their label, because autofix
    must drop them after the dark cut. Returns (labels, q)."""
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
