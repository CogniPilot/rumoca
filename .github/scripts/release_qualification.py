#!/usr/bin/env python3
"""Bind a current-run qualification receipt to a flat immutable release bundle.

The trusted producer is the qualify-release job after all required jobs have
succeeded. This is a consistency check, not a signature for externally supplied
receipts. Historical recovery needs an authenticated retained qualification and
is deliberately not a publication route through this current-run verifier.
"""
import argparse
import hashlib
import json
import math
import os
import subprocess
import tomllib
import zipfile
from xml.etree import ElementTree
import re
from pathlib import Path

MANIFEST = "SHA256SUMS"
RECEIPT = "qualification.json"
EVIDENCE = ("kani-summary.json", "coverage-ci-receipt.json")


def sha(path):
    with path.open("rb") as stream:
        return hashlib.file_digest(stream, "sha256").hexdigest()


def require(condition, explanation):
    if not condition:
        raise ValueError(explanation)


def git(*args):
    return subprocess.check_output(["git", *args], text=True).strip()


def source_file(path):
    # Compare to the tracked blob. A generated or stale local replacement
    # must not become a second authority for the source under review.
    result = Path(path)
    require(git("hash-object", path) == git("rev-parse", f"HEAD:{path}"), f"source mismatch: {path}")
    return result


def identity():
    values = {key: os.environ[key] for key in (
        "CI_SOURCE_SHA", "CI_WORKFLOW_SHA", "GITHUB_RUN_ID",
        "GITHUB_RUN_ATTEMPT", "GITHUB_EVENT_NAME", "GITHUB_REF",
    )}
    source = values["CI_SOURCE_SHA"]
    require(re.fullmatch(r"[0-9a-f]{40}", source) and git("rev-parse", "HEAD") == source,
            "source SHA does not match checkout")
    require(values["CI_WORKFLOW_SHA"] == source, "different workflow/source SHA")
    for key in ("GITHUB_RUN_ID", "GITHUB_RUN_ATTEMPT"):
        require(re.fullmatch("[1-9][0-9]*", values[key]), f"invalid {key}")
    cargo = tomllib.loads(source_file("Cargo.toml").read_text())["workspace"]
    py = tomllib.loads(source_file("crates/rumoca-bind-python/pyproject.toml").read_text())["project"]
    vs = json.loads(source_file("packages/vscode/package.json").read_text())
    version = cargo["package"]["version"]
    ref = values["GITHUB_REF"]
    require(values["GITHUB_EVENT_NAME"] == "push" and ref == "refs/tags/v" + version
            and git("rev-parse", ref + "^{commit}") == source, "tag/source/version mismatch")
    require(py["version"] == vs["version"] == version, "package versions disagree with release")
    values.update(tree=git("rev-parse", "HEAD^{tree}"), version=version)
    return values, cargo, py["name"], vs["name"]


def check_products(folder, files, version, python_name, extension):
    targets = {"linux-x64": "linux-x86_64", "linux-arm64": "linux-aarch64",
               "darwin-x64": "macos-x86_64", "darwin-arm64": "macos-aarch64",
               "win32-x64": "windows-x86_64.exe"}
    expected = {*EVIDENCE, "source-commit.txt", "THIRD_PARTY_NOTICES.md",
                f"rumoca-library-{version}.zip", f"rumoca-standard-{version}.zip",
                f"{python_name}-{version}.tar.gz"}
    for name in sorted(n for n in files if n.endswith(".vsix")):
        with zipfile.ZipFile(folder / name) as archive:
            descriptor = json.loads(archive.read("extension/package.json"))
            require((descriptor["name"], descriptor["version"]) == (extension, version), "VSIX identity")
            manifest = ElementTree.fromstring(archive.read("extension.vsixmanifest"))
            identity = manifest.find("./{*}Metadata/{*}Identity")
            platform = targets.pop(identity.attrib["TargetPlatform"], None)
            require(platform and identity.attrib["Version"] == version, "duplicate or wrong VSIX target")
            binary = "extension/bin/rumoca-lsp" + (".exe" if platform.endswith(".exe") else "")
            with archive.open(binary) as stream:
                require(hashlib.file_digest(stream, "sha256").hexdigest() == files[f"rumoca-lsp-{platform}"],
                        "VSIX server differs from staged LSP")
            expected.update((f"rumoca-{platform}", f"rumoca-lsp-{platform}", name))
    require(not targets, f"missing VSIX platforms: {targets}")
    for target in ("manylinux_2_28_x86_64", "manylinux_2_28_aarch64",
                   "macosx_[0-9]+_[0-9]+_x86_64", "macosx_[0-9]+_[0-9]+_arm64", "win_amd64"):
        prefix = re.escape(f"{python_name}-{version}-cp310-abi3-")
        matches = [n for n in files if re.fullmatch(prefix + target + r"\.whl", n)]
        require(len(matches) == 1, f"expected one ABI3 wheel for {target}: {matches}")
        expected.add(matches[0])
    require(set(files) == expected, f"release inventory difference: {set(files) ^ expected}")
    require(files["THIRD_PARTY_NOTICES.md"] == sha(source_file("infra/licenses/THIRD_PARTY_NOTICES.md")),
            "notice differs from source")


def npm_files(version):
    result = {}
    for variant, name in (("full-web", "@cognipilot/rumoca"), ("core", "@cognipilot/rumoca-core")):
        folder = Path("artifacts/wasm-package") / ("release-" + variant)
        pkg = json.loads((folder / "package.json").read_text())
        require((pkg["name"], pkg["version"]) == (name, version), f"wrong npm identity for {variant}")
        for name in ("rumoca_bind_wasm.js", "rumoca_bind_wasm_bg.wasm", "rumoca_bind_wasm.d.ts"):
            require(name in pkg["files"] and (folder / name).is_file() and (folder / name).stat().st_size > 0,
                    f"missing npm output for {variant}: {name}")
        for path in folder.rglob("*"):
            require(not path.is_symlink(), "unexpected symbolic link in npm artifact")
            if path.is_file():
                result[path.as_posix()] = sha(path)
    return result


def positive(value):
    return type(value) is int and value > 0


def verify_proofs(kani, current):
    manifest = source_file("infra/verification/kani-proofs.json")
    spec = json.loads(manifest.read_text())
    provenance = kani["source_provenance"]
    require(provenance["source_commit"] == current["CI_SOURCE_SHA"] and provenance["clean"] is True
            and provenance["tree"] == current["tree"] and provenance["manifest_sha256"] == sha(manifest)
            and provenance["ci_run_id"] == current["GITHUB_RUN_ID"]
            and provenance["ci_run_attempt"] == current["GITHUB_RUN_ATTEMPT"], "proof provenance")
    require(kani["schema_version"] == spec["schema_version"] == 3
            and kani["verifier"] == "kani" and kani["kani_version"] == spec["kani_version"]
            and kani["success"] is True and kani["cover_obligations_satisfied"] is True
            and kani["shard"] is None, "proof profile")
    proofs = {(q["package"], q["harness"]): q for q in spec["proofs"]}
    require(len(proofs) == len(spec["proofs"]) == len(kani["proofs"])
            == kani["manifest_proof_count"] == kani["proof_count"] > 0
            and sorted(kani["packages"]) == sorted({name for name, _ in proofs}), "proof inventory")
    for row in kani["proofs"]:
        claimed = proofs.pop((row["package"], row["harness"]), None)
        require(claimed is not None and row["success"] is True, "unexpected, duplicate or failed proof")
        require(all(row[field] == claimed[field] for field in ("source", "selection", "claims", "assumptions"))
                and row["declared_bound"] == claimed["bound"]
                and row["source_sha256"] == sha(source_file(claimed["source"])), "proof context")
        counts = [claimed["covers"], row["covers_total"], row["covers_satisfied"], row["expected_cover_obligations"]]
        require(all(positive(n) for n in counts) and len(set(counts)) == 1, "proof covers")
        seconds = row["elapsed_seconds"]
        require(row["elapsed_source"] == "kani_harness" and type(seconds) in (int, float)
                and math.isfinite(seconds) and seconds > 0, "proof timing")
    require(not proofs, "missing proofs")


def verify_coverage(receipt, current, cargo):
    require(receipt["schema"] == 1 and receipt["success"] is True and receipt["full_workspace"] is True
            and receipt["source_commit"] == current["CI_SOURCE_SHA"]
            and receipt["run_id"] == current["GITHUB_RUN_ID"] and receipt["run_attempt"] == current["GITHUB_RUN_ATTEMPT"]
            and receipt["event"] == current["GITHUB_EVENT_NAME"] and receipt["ref"] == current["GITHUB_REF"],
            "coverage provenance")
    folder = Path("artifacts/coverage-gate-measurement")
    for key, name in (("candidate_sha256", "trim-candidates.json"), ("summary_sha256", "workspace-summary.json"),
                      ("instrumentation_sha256", "coverage-instrumentation.json")):
        require(receipt[key] == sha(folder / name), f"coverage digest: {key}")
    # Delegate profile admission to the same Rust code used for promotion.
    # Only the receipt event policy differs between a main baseline and a tag.
    manifest = Path(__file__).resolve().parents[2] / "crates/xtask/Cargo.toml"
    subprocess.run(["cargo", "run", "--quiet", "--locked", "--manifest-path", str(manifest),
                    "--bin", "xtask", "--", "coverage", "verify-profile", str(folder),
                    current["CI_SOURCE_SHA"]], check=True)
    inventory = json.loads((folder / "coverage-instrumentation.json").read_text())
    scope = inventory["scope"]
    require(scope["source_commit"] == current["CI_SOURCE_SHA"] and scope["full_workspace"] is True
            and scope["summary_sha256"] == receipt["summary_sha256"]
            and scope["runbook_sha256"] == sha(folder / "coverage-commands.txt")
            and set(scope["packages"]) == set(cargo["members"]) and scope["host"] and scope["cfg"]
            and re.fullmatch("[a-f0-9]{64}", scope["full_sha256"]), "coverage scope")
    require(any(positive(row["executions"]) for row in inventory["measurements"]), "no executed functions")
    lines = json.loads((folder / "workspace-summary.json").read_text())["data"][0]["totals"]["lines"]
    require(positive(lines["count"]) and positive(lines["covered"]) and lines["covered"] <= lines["count"]
            and abs(lines["percent"] - 100 * lines["covered"] / lines["count"]) <= 1e-6, "coverage counts")


def inventory(folder):
    require(folder.is_dir() and not folder.is_symlink(), "invalid bundle directory")
    result = {}
    for path in folder.iterdir():
        require(path.is_file() and not path.is_symlink(), f"nonregular bundle member: {path.name}")
        require(re.fullmatch(r"[A-Za-z0-9_.+-]+", path.name) is not None, "invalid file name")
        if path.name not in (MANIFEST, RECEIPT):
            require(path.stat().st_size > 0, f"empty bundle member: {path.name}")
            result[path.name] = sha(path)
    return result


def check_manifest(folder, expected):
    actual = {}
    for line in (folder / MANIFEST).read_text().splitlines():
        match = re.fullmatch(r"([0-9a-f]{64})  ([A-Za-z0-9_.+-]+)", line)
        require(match is not None, "invalid manifest line")
        digest, name = match.groups()
        require(name not in actual, "duplicate manifest member")
        actual[name] = digest
    require(actual == expected, "manifest does not equal complete bundle inventory")


def qualification(folder):
    current, cargo, python_name, extension = identity()
    hashes = inventory(folder)
    check_manifest(folder, hashes)
    check_products(folder, hashes, current["version"], python_name, extension)
    require((folder / "source-commit.txt").read_text().strip() == current["CI_SOURCE_SHA"], "wrong bundle source")
    verify_proofs(json.loads((folder / EVIDENCE[0]).read_text()), current)
    verify_coverage(json.loads((folder / EVIDENCE[1]).read_text()), current, cargo)
    return {"schema_version": 2, "identity": current, "npm": npm_files(current["version"]),
            "manifest_sha256": sha(folder / MANIFEST), "files": hashes}


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("mode", choices=("seal", "verify"))
    parser.add_argument("bundle", type=Path)
    args = parser.parse_args()
    receipt = args.bundle / RECEIPT
    actual = qualification(args.bundle)
    if args.mode == "seal":
        with receipt.open("x") as stream:
            json.dump(actual, stream, sort_keys=True, indent=2)
            stream.write("\n")
    else:
        require(receipt.is_file() and not receipt.is_symlink(), "missing qualification receipt")
        require(sha(receipt) == os.environ["QUALIFICATION_SHA256"], "qualification digest differs from job output")
        require(json.loads(receipt.read_text()) == actual, "qualification receipt does not match current bundle and run")
    print(f"{args.mode}: exact qualified bundle ({len(actual['files'])} members)")


if __name__ == "__main__":
    main()
