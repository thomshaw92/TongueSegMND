"""Tempered Bayes: the network's probabilities, tempered, times a prior from the registered atlases' votes."""
from __future__ import annotations

import numpy as np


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
