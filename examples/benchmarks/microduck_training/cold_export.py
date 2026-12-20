"""Measure a Rumoca export with an empty cache and a new output directory."""

import argparse
from hashlib import file_digest
import json
from pathlib import Path
import shutil
import subprocess
import tempfile
from time import perf_counter


def digest(path):
    with path.open("rb") as stream:
        return file_digest(stream, "sha256").hexdigest()


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("source", type=Path)
    parser.add_argument("output", type=Path)
    parser.add_argument("--model", required=True)
    parser.add_argument("--compiler", default="rumoca")
    parser.add_argument("--target", default="cuda-ode")
    parser.add_argument("--source-root", type=Path, action="append", default=[])
    args = parser.parse_args()

    binary = shutil.which(args.compiler)
    if binary is None:
        parser.error(f"compiler not found: {args.compiler}")
    compiler = Path(binary).resolve()
    out = args.output.resolve()
    out.mkdir(parents=True)
    generated = out / "generated"
    with tempfile.TemporaryDirectory(prefix="cache-", dir=out) as cache_name:
        command = [
            str(compiler), "--cache-dir", cache_name, "compile", str(args.source.resolve()),
            "--model", args.model, "--target", args.target, "--output", str(generated),
        ]
        for root in args.source_root:
            command += ["--source-root", str(root.resolve())]
        with (out / "export.log").open("w") as log:
            start = perf_counter()
            process = subprocess.run(command, stdout=log, stderr=subprocess.STDOUT)
            wall = perf_counter() - start
    result = {
        "model": args.model,
        "target": args.target,
        "source_sha256": digest(args.source),
        "compiler_sha256": digest(compiler),
        "compiler_version": subprocess.check_output([str(compiler), "--version"], text=True).strip(),
        "cold_export_seconds": wall,
        "status": "complete" if process.returncode == 0 else "failed",
        "within_ten_seconds": process.returncode == 0 and wall <= 10.0,
    }
    report = json.dumps(result, indent=2)
    (out / "export.json").write_text(report + "\n")
    print(report)
    return process.returncode


if __name__ == "__main__":
    raise SystemExit(main())
