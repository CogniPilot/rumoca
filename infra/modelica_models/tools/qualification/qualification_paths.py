"""Locate Modelica inputs when running qualification tools directly or through the CLI."""
from __future__ import annotations

import os
from pathlib import Path


def standard_pack() -> Path:
    configured = os.environ.get("MODELICA_MODELS_ROOT")
    roots = [Path(configured).expanduser()] if configured else []
    roots.extend([Path.cwd(), *Path.cwd().parents, Path(__file__).resolve().parents[4]])
    for root in roots:
        for pack in (root, root / "RumPakStd", root / "modelica/packs/RumPakStd"):
            if (pack / "Entities/package.mo").is_file() and (pack / "package.mo").is_file():
                return pack.resolve()
    raise RuntimeError("could not find RumPakStd in the source tree or MODELICA_MODELS_ROOT")