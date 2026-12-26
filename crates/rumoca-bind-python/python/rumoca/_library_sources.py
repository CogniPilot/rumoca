"""Download the standard libraries and open them as reusable source roots."""

from __future__ import annotations

import asyncio
from hashlib import sha256
import json
import os
from pathlib import Path, PurePosixPath
import sys
from tempfile import TemporaryDirectory
from zipfile import ZipFile

_DEFAULT_URL = "https://cognipilot.github.io/rumoca/labs/f16/public/library-sources/"
_LIBRARIES = {
    "Rumoca": ("Rumoca/package.mo",),
    "Modelica": ("Modelica/package.mo", "ModelicaServices/package.mo", "Complex.mo"),
}


async def _read(url: str) -> bytes:
    if sys.platform == "emscripten":
        from pyodide.http import pyfetch

        reply = await pyfetch(url)
        reply.raise_for_status()
        return await reply.bytes()

    def download() -> bytes:
        from urllib.request import urlopen

        with urlopen(url, timeout=60) as reply:
            return reply.read()

    return await asyncio.to_thread(download)


def _extract(archive: Path, destination: Path, markers: tuple[str, ...]) -> None:
    with TemporaryDirectory(dir=destination.parent) as directory:
        staged = Path(directory) / "library"
        staged.mkdir()
        with ZipFile(archive) as zipped:
            for entry in zipped.infolist():
                path = PurePosixPath(entry.filename)
                if path.is_absolute() or ".." in path.parts or "\\" in entry.filename:
                    raise ValueError(f"Unsafe library archive path {entry.filename!r}")
            zipped.extractall(staged)
        if not all((staged / marker).is_file() for marker in markers):
            raise ValueError("Library archive is missing its Modelica source roots")
        try:
            staged.rename(destination)
        except OSError:
            if not all((destination / marker).is_file() for marker in markers):
                raise


async def fetch_library(
    name: str,
    *,
    cache_dir: str | Path | None = None,
    base_url: str | None = None,
) -> str:
    """Fetch `Rumoca` or `Modelica` and return a source-root path for `Session`.

    Reuses the verified archive in the cache. Pyodide extracts it into its
    kernel filesystem. Call with `await` in Jupyter or `asyncio.run` in a script.
    """
    if name not in _LIBRARIES:
        raise ValueError(f"Unknown library {name!r}. Choose Rumoca or Modelica.")
    base = (base_url or os.environ.get("RUMOCA_LIBRARY_SOURCE_URL", _DEFAULT_URL)).rstrip("/") + "/"
    manifest = json.loads(await _read(base + "manifest.json"))
    digest = manifest[name]["sha256"]
    if len(digest) != 64 or any(character not in "0123456789abcdef" for character in digest):
        raise ValueError(f"Invalid hash for {name} in the library manifest")
    cache = Path(cache_dir or os.environ.get("RUMOCA_LIBRARY_CACHE", Path.home() / ".cache" / "rumoca"))
    cache.mkdir(parents=True, exist_ok=True)
    key = f"{name}-{digest}"
    archive = cache / (key + ".zip")
    root = (Path("/tmp/rumoca-library-sources") if sys.platform == "emscripten" else cache) / key
    root.parent.mkdir(parents=True, exist_ok=True)
    markers = _LIBRARIES[name]
    if all((root / marker).is_file() for marker in markers):
        return os.fspath(root)

    if not archive.is_file() or sha256(archive.read_bytes()).hexdigest() != digest:
        content = await _read(base + name + ".zip")
        if sha256(content).hexdigest() != digest:
            raise OSError(f"{name} archive does not match the published hash")
        with TemporaryDirectory(dir=cache) as directory:
            staged = Path(directory) / archive.name
            staged.write_bytes(content)
            staged.replace(archive)
    _extract(archive, root, markers)
    return os.fspath(root)
