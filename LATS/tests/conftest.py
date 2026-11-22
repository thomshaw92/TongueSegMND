from __future__ import annotations

import os
import shutil

import pytest


@pytest.fixture
def ants(monkeypatch):
    """Skip without ANTs on PATH; fail instead when LATS_REQUIRE_ANTS=1. Seeds ANTs as the CLI does."""
    tools = ("antsApplyTransforms", "antsRegistrationSyN.sh", "CreateJacobianDeterminantImage")
    missing = [t for t in tools if shutil.which(t) is None]
    if missing:
        (pytest.fail if os.environ.get("LATS_REQUIRE_ANTS") == "1" else pytest.skip)(f"needs ANTs: {missing}")
    monkeypatch.setenv("ANTS_RANDOM_SEED", "1")
