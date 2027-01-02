"""Offline contract controls. Uses real local Git, synthetic artifacts and receipts."""
import copy
import hashlib
import json
import os
from pathlib import Path
import shutil
import subprocess
import tempfile
import tomllib
import unittest
import zipfile

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / ".github/scripts/release_qualification.py"
WORKFLOW = (ROOT / ".github/workflows/ci.yml").read_text()
MANIFEST = "infra/verification/kani-proofs.json"


def digest(path):
    return hashlib.sha256(path.read_bytes()).hexdigest()


def emit(path, value):
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_text(json.dumps(value))
    return digest(path)


class Release(unittest.TestCase):
    def git(self, *args):
        return subprocess.check_output(["git", *args], cwd=self.root, text=True).strip()

    def setUp(self):
        scratch = tempfile.TemporaryDirectory()
        self.addCleanup(scratch.cleanup)
        self.root = Path(scratch.name)
        self.assets = self.root / "release-assets"
        self.assets.mkdir()
        self.manifest = json.loads((ROOT / MANIFEST).read_text())
        for name in ["Cargo.toml", "rust-toolchain.toml", "crates/rumoca-bind-python/pyproject.toml", "packages/vscode/package.json",
                     "infra/licenses/THIRD_PARTY_NOTICES.md", MANIFEST, *(p["source"] for p in self.manifest["proofs"])]:
            (self.root / name).parent.mkdir(parents=True, exist_ok=True)
            shutil.copyfile(ROOT / name, self.root / name)
        # Dependency-free crates preserve the workspace inventory while Cargo
        # independently resolves the coverage feature request in the fixture.
        self.cargo = tomllib.loads((self.root / "Cargo.toml").read_text())["workspace"]
        for member in self.cargo["members"]:
            package = self.root / member
            (package / "src").mkdir(parents=True, exist_ok=True)
            (package / "src/lib.rs").write_text("pub fn measured() {}\n")
            features = ("[features]\nnative-assignments=[]\nsim-rk45=[]\n"
                        if package.name == "rumoca-bind-wasm" else "")
            (package / "Cargo.toml").write_text(
                f'[package]\nname="{package.name}"\nversion="1.0.0"\nedition="2024"\n{features}')
        subprocess.run(["cargo", "generate-lockfile", "--offline", "--quiet"], cwd=self.root, check=True)
        self.git("init", "-q", "-b", "main")
        self.git("add", ".")
        self.git("-c", "user.name=fixture", "-c", "user.email=fixture@example.invalid", "commit", "-qm", "fixture")
        self.source = self.git("rev-parse", "HEAD")
        self.version = self.cargo["package"]["version"]
        self.git("-c", "user.name=fixture", "-c", "user.email=fixture@example.invalid", "tag", "-a", "-m",
                 "trigger", "v" + self.version)
        self.git("tag", "v999.0.0")
        self.env = dict(os.environ, CI_SOURCE_SHA=self.source, CI_WORKFLOW_SHA=self.source, GITHUB_RUN_ID="123",
                        GITHUB_RUN_ATTEMPT="1", GITHUB_EVENT_NAME="push", GITHUB_REF="refs/tags/v" + self.version,
                        GITHUB_OUTPUT=str(self.root / "output"), RUNNER_TEMP=str(self.root))
        self.products()
        self.proofs()
        self.coverage()
        self.refresh()

    def products(self):
        v = self.version
        (self.assets / "source-commit.txt").write_text(self.source + "\n")
        shutil.copy(self.root / "infra/licenses/THIRD_PARTY_NOTICES.md", self.assets)
        for name in [f"rumoca-{v}.tar.gz", f"rumoca-library-{v}.zip", f"rumoca-standard-{v}.zip"]:
            (self.assets / name).write_text(name)
        for platform, wheel, target in [
            ("linux-x86_64", "manylinux_2_28_x86_64", "linux-x64"),
            ("linux-aarch64", "manylinux_2_28_aarch64", "linux-arm64"),
            ("macos-x86_64", "macosx_11_0_x86_64", "darwin-x64"),
            ("macos-aarch64", "macosx_11_0_arm64", "darwin-arm64"),
            ("windows-x86_64.exe", "win_amd64", "win32-x64"),
        ]:
            for prefix in ("rumoca-", "rumoca-lsp-"):
                (self.assets / (prefix + platform)).write_text(prefix + platform)
            (self.assets / f"rumoca-{v}-cp310-abi3-{wheel}.whl").write_text(wheel)
            with zipfile.ZipFile(self.assets / f"rumoca-modelica-{target}-{v}.vsix", "w") as z:
                z.writestr("extension/package.json", json.dumps({"name": "rumoca-modelica", "version": v}))
                z.writestr("extension.vsixmanifest", f'<PackageManifest><Metadata><Identity TargetPlatform="{target}" Version="{v}"/></Metadata></PackageManifest>')
                z.writestr("extension/bin/rumoca-lsp" + (".exe" if target == "win32-x64" else ""), "rumoca-lsp-" + platform)
        for variant in ("full-web", "core"):
            folder = self.root / ("artifacts/wasm-package/release-" + variant)
            name = "@cognipilot/rumoca" + ("-core" if variant == "core" else "")
            files = ["rumoca_bind_wasm.js", "rumoca_bind_wasm_bg.wasm", "rumoca_bind_wasm.d.ts"]
            emit(folder / "package.json", dict(name=name, version=v, files=files))
            for file in files:
                (folder / file).write_text(variant)

    def proofs(self):
        rows = []
        for item in self.manifest["proofs"]:
            rows.append(dict(item, success=True, source_sha256=digest(self.root / item["source"]),
                             declared_bound=item["bound"], elapsed_seconds=1.25, elapsed_source="kani_harness",
                             covers_satisfied=item["covers"], covers_total=item["covers"],
                             expected_cover_obligations=item["covers"]))
        self.kani = dict(schema_version=3, success=True, verifier="kani", kani_version=self.manifest["kani_version"],
                         packages=sorted({q["package"] for q in rows}), cover_obligations_satisfied=True, shard=None,
                         source_provenance=dict(clean=True, source_commit=self.source, tree=self.git("rev-parse", "HEAD^{tree}"),
                                                manifest_sha256=digest(self.root / MANIFEST), ci_run_id="123", ci_run_attempt="1"),
                         proofs=rows, proof_count=len(rows), manifest_proof_count=len(rows))
        emit(self.assets / "kani-summary.json", self.kani)

    def coverage(self):
        d = self.root / "artifacts/coverage-gate-measurement"
        packages = dict.fromkeys(self.cargo["members"], [])
        features = ["native-assignments", "sim-rk45"]
        packages["crates/rumoca-bind-wasm"] = features
        candidates = emit(d / "trim-candidates.json", dict(
            candidates=[], packages=[dict(package=Path(path).name) for path in packages]))
        summary = emit(d / "workspace-summary.json", {"data": [{"totals": {"lines": dict(count=20, covered=10, percent=50)}}]})
        args = ["--features", ",".join("rumoca-bind-wasm/" + name for name in features)]
        (d / "coverage-commands.txt").write_text(
            "cargo llvm-cov clean --workspace\n"
            f"cargo llvm-cov --workspace --tests --no-report {' '.join(args)}\n"
            "cargo llvm-cov report --json --output-path target/llvm-cov/workspace-full.json\n"
            "cargo llvm-cov report --json --summary-only --output-path target/llvm-cov/workspace-summary.json\n")
        scope = dict(source_commit=self.source, full_workspace=True, packages=packages, feature_args=args,
                     cfg=["unix"], host="x86_64-unknown-linux-gnu", full_sha256="1"*64, summary_sha256=summary,
                     runbook_sha256=digest(d / "coverage-commands.txt"))
        row = dict(file="crates/rumoca-bind-wasm/src/lib.rs", line=1, column=1,
                   symbol="rumoca_bind_wasm::measured", executions=1)
        instrumentation = emit(d / "coverage-instrumentation.json", dict(scope=scope, measurements=[row]))
        self.receipt = dict(schema=1, success=True, full_workspace=True, source_commit=self.source, run_id="123",
                            run_attempt="1", event="push", ref=self.env["GITHUB_REF"], candidate_sha256=candidates,
                            summary_sha256=summary, instrumentation_sha256=instrumentation)
        emit(self.assets / "coverage-ci-receipt.json", self.receipt)

    def refresh(self):
        files = sorted(p for p in self.assets.iterdir() if p.name not in ("SHA256SUMS", "qualification.json"))
        (self.assets / "SHA256SUMS").write_text("".join(f"{digest(p)}  {p.name}\n" for p in files))

    def invoke(self, mode, accepted=False, **overrides):
        result = subprocess.run(["python3", SCRIPT, mode, self.assets], cwd=self.root,
                                env={**self.env, **overrides}, capture_output=True, text=True)
        self.assertEqual(result.returncode == 0, accepted, (mode, overrides, result.stderr))
        if accepted and mode == "seal":
            self.env["QUALIFICATION_SHA256"] = digest(self.assets / "qualification.json")
        return result.stderr

    def test_coverage_profile_is_checked_even_with_fresh_digests(self):
        d = self.root / "artifacts/coverage-gate-measurement"
        path = d / "coverage-instrumentation.json"
        for case, message in [
            ("feature_args", "missing field `feature_args`"),
            ("wrong arguments", "coverage profile evidence incomplete"),
            ("resolved features", "coverage feature resolution differs"),
            ("uppercase digest", "coverage profile evidence incomplete"),
            ("measurement", "missing field `file`"),
            ("runbook", "coverage runbook differs"),
            ("candidate packages", "complete package inventory"),
        ]:
            with self.subTest(case=case):
                self.coverage()
                inventory = json.loads(path.read_text())
                scope = inventory["scope"]
                if case == "feature_args":
                    del scope["feature_args"]
                elif case == "wrong arguments":
                    scope["feature_args"] = ["--all-features"]
                elif case == "resolved features":
                    scope["packages"]["crates/rumoca-bind-wasm"] = ["native-assignments"]
                elif case == "uppercase digest":
                    scope["full_sha256"] = "A" * 64
                elif case == "measurement":
                    inventory["measurements"] = [dict(executions=1)]
                elif case == "runbook":
                    commands = d / "coverage-commands.txt"
                    commands.write_text("cargo llvm-cov --workspace --tests\n")
                    scope["runbook_sha256"] = digest(commands)
                else:
                    self.receipt["candidate_sha256"] = emit(d / "trim-candidates.json", dict(packages=[]))
                self.receipt["instrumentation_sha256"] = emit(path, inventory)
                emit(self.assets / "coverage-ci-receipt.json", self.receipt)
                self.refresh()
                self.assertIn(message, self.invoke("seal"))
                self.assertFalse((self.assets / "qualification.json").exists())

    def test_real_annotated_trigger_and_other_tag(self):
        block = WORKFLOW.split("      - name: Detect v* tag for current commit\n")[1].split("      - name: Retain release")[0]
        script = block.split("        run: |\n")[1].replace("${{ inputs.recovery_release }}", "")
        def run(ref):
            return subprocess.run(["bash", "-ec", script], cwd=self.root, env=dict(self.env, GITHUB_REF=ref)).returncode
        self.assertEqual(run(self.env["GITHUB_REF"]), 0)
        self.assertEqual((self.root / "output").read_text(), f"is_release=true\ntag=v{self.version}\n")
        self.assertEqual(run("refs/heads/main"), 0)
        self.assertTrue((self.root / "output").read_text().endswith("is_release=true\ntag=\n"))
        self.git("-c", "user.name=fixture", "-c", "user.email=fixture@example.invalid", "commit", "--allow-empty", "-qm", "later")
        self.git("tag", "v998.0.0")
        self.assertNotEqual(run("refs/tags/v998.0.0"), 0)

    def test_exact_job_and_bundle(self):
        self.invoke("verify")
        self.invoke("seal", True)
        self.invoke("verify", True)
        self.invoke("seal")
        for key, value in dict(GITHUB_EVENT_NAME="workflow_dispatch", GITHUB_RUN_ATTEMPT="2", GITHUB_RUN_ID="124",
                               CI_SOURCE_SHA="b"*40, CI_WORKFLOW_SHA="b"*40, GITHUB_REF="refs/tags/v999.0.0",
                               QUALIFICATION_SHA256="0"*64).items():
            self.invoke("verify", **{key:value})
        for p in [next(self.assets.glob("*.vsix")), self.assets / "coverage-ci-receipt.json",
                  self.assets / "kani-summary.json", self.root / "artifacts/wasm-package/release-core/rumoca_bind_wasm_bg.wasm"]:
            original = p.read_bytes()
            p.write_bytes(b"changed")
            self.invoke("verify")
            p.write_bytes(original)
        (self.assets / "unexpected").write_bytes(b"extra")
        self.invoke("verify")

    def test_freshly_hashed_incomplete_products(self):
        for name in ["*.whl", "*.vsix", "*.tar.gz", "rumoca-linux-x86_64", "rumoca-standard-*.zip"]:
            path = next(self.assets.glob(name))
            original = path.read_bytes()
            path.unlink()
            self.refresh()
            self.invoke("seal")
            path.write_bytes(original)
        (self.assets / "rumoca-lsp-linux-x86_64").write_text("different")
        self.refresh()
        self.invoke("seal")

    def test_freshly_hashed_wrong_evidence(self):
        emit(self.assets / "coverage-ci-receipt.json", dict(self.receipt, source_commit="b"*40))
        self.refresh()
        self.invoke("seal")
        self.coverage()
        for change in [dict(proofs=[], proof_count=0, manifest_proof_count=0), dict(shard={"index":1,"count":2}),
                       dict(source_provenance=dict(self.kani["source_provenance"], tree="a"*40)),
                       dict(source_provenance=dict(self.kani["source_provenance"], ci_run_attempt="2"))]:
            emit(self.assets / "kani-summary.json", dict(self.kani, **change))
            self.refresh()
            self.invoke("seal")
        for change in [dict(harness="other"), dict(elapsed_seconds=-1), dict(source_sha256="0"*64),
                       dict(declared_bound={}), dict(assumptions=[]), dict(covers_satisfied=0), self.kani["proofs"][1]]:
            data = copy.deepcopy(self.kani)
            data["proofs"][0].update(change)
            emit(self.assets / "kani-summary.json", data)
            self.refresh()
            self.invoke("seal")


if __name__ == "__main__":
    unittest.main(verbosity=2)
