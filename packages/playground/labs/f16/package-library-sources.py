"""Stage the full libraries for Python clients which request them."""

from hashlib import sha256
import json
from pathlib import Path
from sys import argv
from zipfile import ZIP_DEFLATED, ZipFile


def package(path: Path, sources: dict[str, Path]) -> dict[str, str | int]:
    with ZipFile(path, "w", compression=ZIP_DEFLATED) as archive:
        for name, source in sources.items():
            if source.is_file():
                archive.write(source, name)
                continue
            if not (source / "package.mo").is_file():
                raise FileNotFoundError(source / "package.mo")
            for entry in sorted(source.rglob("*")):
                if entry.is_file():
                    archive.write(entry, Path(name) / entry.relative_to(source))
    return {"sha256": sha256(path.read_bytes()).hexdigest(), "size": path.stat().st_size}


if __name__ == "__main__":
    output, rumoca, msl = map(Path, argv[1:])
    output.mkdir(parents=True, exist_ok=True)
    manifest = {
        "Rumoca": package(output / "Rumoca.zip", {
            "Rumoca": rumoca,
            "LICENSE": rumoca.parents[1] / "LICENSE",
            "NOTICE": rumoca.parents[1] / "NOTICE",
        }),
        "Modelica": package(output / "Modelica.zip", {
            "Modelica": msl,
            "ModelicaServices": msl.parent / "ModelicaServices 4.1.0",
            "Complex.mo": msl.parent / "Complex.mo",
            "LICENSE": msl.parent / "LICENSE",
        }),
    }
    (output / "manifest.json").write_text(json.dumps(manifest, indent=2) + "\n")
