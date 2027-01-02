"""Reproduce the Beta 2 discrepancy on the default GalecCounter.efmu (GAL-021)."""

import argparse
import hashlib
import importlib.metadata
import io
import json
import re
import subprocess
import sys
import tempfile
import xml.etree.ElementTree as ET
import zipfile
from pathlib import Path

# SHA-256 over sorted relative paths and file digests. The schema set includes
# all 44 distribution files, excluding Rumoca's own README.
SCHEMAS = "0da526281c492656f14e506dcc7f68f38b09ffeedbb819c2bcde49d174290461"
CHECKER = "72bbc6bb73cc56fecc2cf70f1e82aa628209001c14931b0dd1fa72d2467f4332"
ALG = "AlgorithmCode/GalecCounter.alg"
AC = "AlgorithmCode/manifest.xml"
PC = "ProductionCode/manifest.xml"
ROOT = "__content.xml"
XSD = {
    ROOT: "efmiContainerManifest.xsd",
    PC: "ProductionCode/efmiProductionCodeManifest.xsd",
    AC: "AlgorithmCode/efmiAlgorithmCodeManifest.xsd",
}
FUNCTIONS = [
    "InitializeConstants",
    "InitializeTunableParameters",
    "InitializeDependentParameters",
    "InitializeInputs",
    "InitializeStatesAndOutputs",
    "DoStep",
]
# Complete diagnostic multisets for the pinned older checker. Directory and
# expected-token order vary. Extra or missing diagnostics change the digest.
TRANSCRIPTS = {
    "original_efmu_extension_rejected": "e091fe398da8254e16d380a522df53092a5d2258c852b8dc97b55a424ace9d73",
    "renamed_fmu_missing_prefix": "28109f9a38d871ded5ecc0fe259f45c5282dd9e03e211eae98f3ec87b9f7e2ce",
    "prefixed_copy_ac_schema_and_block_samplePeriod_rejected": "d4821ae6d08524513443a809af8aec3e1f35d2f454b4882d6cb0ee0c882ba98a",
}


def require(condition, message):
    if not condition:
        raise ValueError(message)


def sha(data):
    return hashlib.sha256(data).hexdigest()


def tree_digest(files):
    return sha("".join(f"{n} {sha(b)}\n" for n, b in sorted(files.items())).encode())


def unpack(raw, work):
    with zipfile.ZipFile(io.BytesIO(raw)) as package:
        files = {name: package.read(name) for name in package.namelist()}
        require(len(files) == len(package.namelist()), "duplicate archive member")
    schemas = {
        name.removeprefix("schemas/"): data
        for name, data in files.items()
        if name.startswith("schemas/") and name != "schemas/README.md"
    }
    require(tree_digest(schemas) == SCHEMAS, "Beta 2 schema tree drift")
    members = {*XSD, ALG, "ProductionCode/.clang-format"}
    members.update(
        f"ProductionCode/{stem}.{ext}"
        for stem in ("GalecCounter", "rumoca_galec_kernels")
        for ext in ("h", "c")
    )
    require(
        {n for n in files if not n.startswith("schemas/")} == members,
        "unexpected GalecCounter member inventory",
    )
    for name, data in files.items():
        path = work / name
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_bytes(data)
    return files


def check_links(files):
    require(all(b"<!DOCTYPE" not in files[name] for name in XSD), "unexpected DTD")
    docs = {name: ET.fromstring(files[name]) for name in XSD}
    require(
        [f.get("name") for f in docs[AC].findall("Functions/Function")] == FUNCTIONS,
        "unexpected lifecycle",
    )
    ac, pc = docs[ROOT].findall("ModelRepresentation")
    for link, kind in [(ac, "AlgorithmCode"), (pc, "ProductionCode")]:
        require(
            link.get("kind") == link.get("name") == kind
            and link.get("manifest") == "manifest.xml",
            f"unexpected {kind} binding",
        )
    (origin,) = docs[PC].findall("ManifestReferences/ManifestReference")
    for link, target in [(ac, AC), (pc, PC), (origin, AC)]:
        require(
            link.get("manifestRefId") == docs[target].get("id")
            and link.get("checksum") == hashlib.sha1(files[target]).hexdigest(),
            f"manifest link mismatch: {target}",
        )
    for manifest in (AC, PC):
        folder = manifest.split("/")[0] + "/"
        expected = {n for n in files if n.startswith(folder) and n != manifest}
        for item in docs[manifest].findall("Files/File"):
            name = folder + item.attrib["name"]
            require(
                name in expected
                and item.get("path") == "./"
                and item.get("checksum") == hashlib.sha1(files[name]).hexdigest(),
                f"file link mismatch: {name}",
            )
            expected.remove(name)
        require(not expected, f"unreferenced files: {sorted(expected)}")


def validate(work, name, discrepancy=False):
    result = subprocess.run(
        ["xmllint", "--nonet", "--noout", "--schema", "schemas/" + XSD[name], name],
        cwd=work,
        text=True,
        capture_output=True,
        timeout=30,
        check=False,
    )
    status, text = 0, f"{name} validates\n"
    if discrepancy:
        status = 3
        text = (
            f"{AC}:15: element Function: Schemas validity error : "
            f"Element 'Function': This element is not expected.\n{AC} fails to validate\n"
        )
    require(
        (result.returncode, result.stdout, result.stderr) == (status, "", text),
        f"unexpected xmllint result for {name}: {result.returncode} {result.stderr}",
    )
    return {"exit": status, "validated": status == 0, "diagnostic": text.strip()}


def schemas_only(files, work):
    check_links(files)
    results = {name: validate(work, name, name == AC) for name in XSD}
    # Control for errors hidden behind the first rejection. Only the private
    # scratch copy is changed after all three official validations have run.
    path = work / "schemas" / XSD[AC]
    needle = b'minOccurs="3" maxOccurs="3"'
    raw = path.read_bytes()
    require(raw.count(needle) == 1, "unexpected cardinality declaration")
    path.write_bytes(raw.replace(needle, needle.replace(b"3", b"6")))
    return {
        "official_schemas": results,
        "six_function_control_only": validate(work, AC),
    }


def verify_transcript(mode, result, cwd):
    lines = sorted(
        line.strip().replace(str(cwd), "<work>")
        for line in result.stdout.splitlines()
        if line.strip()
    )
    digest = sha("\n".join(lines).encode())
    require(
        result.returncode == 1 and not result.stderr and digest == TRANSCRIPTS[mode],
        f"unexpected checker result for {mode}: {result.returncode} {digest}",
    )
    return {"exit": 1, "normalized_stdout_sha256": digest}


def compatibility(checker, raw, files, work):
    source = checker / "sources"
    scripts = {
        p.relative_to(source).as_posix(): p.read_bytes() for p in source.rglob("*.py")
    }
    require(tree_digest(scripts) == CHECKER, "checker source drift")
    for name, data in scripts.items():
        path = work / "checker" / name
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_bytes(data)
    script = work / "checker/eFMIComplianceChecker/main.py"
    with io.BytesIO() as buffer:
        with zipfile.ZipFile(buffer, "w") as out:
            for name, data in files.items():
                out.writestr(zipfile.ZipInfo("eFMU/" + name), data)
        wrapped = buffer.getvalue()
    report = {
        "version": "1.0.1",
        "commit": "edf33452ed0628bde1d8102c77b1030259ad5f57",
        "source_sha256": CHECKER,
        "dependencies": {
            n: importlib.metadata.version(n)
            for n in ("lxml", "lark-parser", "colorama")
        },
    }
    require(sys.version_info >= (3, 13, 9), "checker requires Python 3.13.9 or newer")
    require(
        report["dependencies"]
        == {"lxml": "6.2.1", "lark-parser": "0.12.0", "colorama": "0.4.6"},
        "checker dependency drift",
    )
    for index, (mode, payload) in enumerate(
        zip(TRANSCRIPTS, [raw, raw, wrapped], strict=True)
    ):
        cwd = work / str(index)
        cwd.mkdir()
        archive = cwd / ("GalecCounter.efmu" if index == 0 else "GalecCounter.fmu")
        archive.write_bytes(payload)
        result = subprocess.run(
            [sys.executable, "-B", "-E", "-s", script, archive],
            cwd=cwd,
            capture_output=True,
            text=True,
            timeout=60,
            check=False,
        )
        report[mode] = verify_transcript(mode, result, cwd) | {
            "input_sha256": sha(payload)
        }
    return report


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--package", required=True, type=Path)
    parser.add_argument("--checker", type=Path, help="Optional pinned 1.0.1 checkout")
    parser.add_argument("--report", required=True, type=Path)
    args = parser.parse_args()
    report = {
        "draft": "1.0.0 Beta 2",
        "conformance_established": False,
        "discrepancy_reproduced": False,
        "legacy_compatibility_only": None,
        "python": sys.version.split()[0],
    }
    with args.report.open("x") as output, tempfile.TemporaryDirectory() as tmp:
        work = Path(tmp).resolve()
        try:
            require(
                args.package.name == "GalecCounter.efmu", "expected GalecCounter.efmu"
            )
            raw = args.package.read_bytes()
            files = unpack(raw, work)
            version = subprocess.run(
                ["xmllint", "--version"],
                check=True,
                text=True,
                capture_output=True,
                timeout=10,
            )
            report.update(
                package_sha256=sha(raw),
                schema_tree_sha256=SCHEMAS,
                libxml=re.search(r"libxml version (\d+)", version.stderr)[1],
                member_sha256={
                    n: sha(files[n]) for n in (*XSD, ALG, "schemas/" + XSD[AC])
                },
            )
            report.update(schemas_only(files, work))
            if args.checker:
                report["legacy_compatibility_only"] = compatibility(
                    args.checker, raw, files, work
                )
            report["discrepancy_reproduced"] = True
        except Exception as error:
            report["error"] = str(error)
            raise
        finally:
            json.dump(report, output, indent=2, sort_keys=True)
            output.write("\n")
    print(
        f"Reproduced Beta 2 AC rejection. Conformance remains blocked. See {args.report}"
    )


if __name__ == "__main__":
    main()
