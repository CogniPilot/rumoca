# SPDX-License-Identifier: Apache-2.0
# Copyright 2026 CogniPilot Foundation.

"""Validate the external environment without importing JAX or opening a device."""

import hashlib
from importlib import metadata, util
from pathlib import Path
import runpy
import sys

# NablaPO 7519cca7 depends on the 1.0.5 PyPI release (8050a65). Later
# NablaEngine checkouts can report 1.0.5 with different contact math.
ENGINE_SOURCE = "8fb99467aa83fa5290c4a46f12834c1126562057066490c8a8c8667273411d61"


def package(name):
    module = util.find_spec(name)
    if not module or not module.origin:
        raise RuntimeError(f"missing {name}")
    return Path(module.origin).resolve().parent


def engine_hash(folder):
    digest = hashlib.sha256()
    for path in sorted(folder.rglob("*.py"), key=lambda p: p.as_posix().encode()):
        name = path.relative_to(folder.parent).as_posix()
        digest.update(f"{hashlib.sha256(path.read_bytes()).hexdigest()}  {name}\n".encode())
    return digest.hexdigest()


def check(po, menagerie):
    if sys.version_info[:2] != (3, 12):
        raise RuntimeError("NablaPO requires the tested Python 3.12 environment")
    print("Python", sys.version)
    requirements = (po / "requirements-lock.txt").read_text().splitlines()
    requirements += ["nablaengine==1.0.5", "warp-lang==1.18.0+cu12", "mujoco-warp==3.12.0"]
    for line in requirements:
        line = line.partition("#")[0].strip()
        if not line:
            continue
        name, expected = line.split("==")
        actual = metadata.version(name)
        if actual != expected:
            raise RuntimeError(f"{line} required, found {actual}")
        print(line)

    engine = engine_hash(package("nablaengine"))
    if engine != ENGINE_SOURCE:
        raise RuntimeError(f"NablaEngine differs from the 1.0.5 release ({engine})")
    print("NablaEngine source sha256", engine)
    warp = runpy.run_path(str(po / "src/nablapo/cli/setup_warp.py"))
    tree = warp["tree_hash"](package("mujoco_warp").parent)
    if tree != warp["expected_hash"]():
        raise RuntimeError(f"wrong patched MuJoCo Warp tree ({tree})")
    print("MuJoCo Warp source sha256", tree)
    manifest = po / "scripts/menagerie_unitree_g1.sha256"
    for line in manifest.read_text().splitlines():
        if line and not line.startswith("#"):
            expected, name = line.split(maxsplit=1)
            if hashlib.sha256((menagerie / name).read_bytes()).hexdigest() != expected:
                raise RuntimeError(f"wrong MuJoCo Menagerie file {name}")
    print("Unitree G1 manifest sha256", hashlib.sha256(manifest.read_bytes()).hexdigest())


if __name__ == "__main__":
    check(*map(Path, sys.argv[1:]))
