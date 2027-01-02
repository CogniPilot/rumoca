# SPDX-License-Identifier: Apache-2.0
"""Synthetic controls. No private inventory or analyzer installation needed."""

import io
import json
import tempfile
import unittest
from contextlib import redirect_stderr, redirect_stdout
from pathlib import Path
from unittest.mock import patch

import misra_allocation as alloc
import misra_assessment as m


def synthetic_ids():
    rows = {name: "required" for name in m.PARTIAL}
    for (kind, category), count in m.COUNTS.items():
        present = sum(
            key.startswith(kind + " ") and value == category
            for key, value in rows.items()
        )
        for _ in range(count - present):
            rows[f"{kind} 900.{len(rows) + 1}"] = category
    return rows


def populate(root):
    def write(path, text="fixture"):
        dest = root / path
        dest.parent.mkdir(exist_ok=True, parents=True)
        dest.write_text(text, encoding="utf-8")

    for path in (
        "Cargo.toml",
        "Cargo.lock",
        "rust-toolchain.toml",
        "infra/verification/misra_generator.py",
        "infra/verification/misra_allocation.py",
        "infra/verification/misra_assessment.py",
        "infra/verification/test_misra_assessment.py",
        "crates/rumoca-phase-codegen/src/templates/embedded-c-galec/symbols.jinja",
        "crates/rumoca-phase-codegen/src/codegen/solve_block_renderer.rs",
    ):
        write(path)
    for crate in m.CRATES:
        write(f"crates/{crate}/Cargo.toml")
        write(f"crates/{crate}/src/lib.rs")
    for folder in m.TESTS:
        write(f"{folder}/test.rs")
    for basis in m.PARTIAL.values():
        for name, needle in basis["source_refs"]:
            path = root / name
            write(
                name,
                (path.read_text(encoding="utf-8") if path.exists() else "")
                + needle
                + "\n",
            )

    # The allocator obligation runs against the actual shipped source bytes.
    # Only inventory, records and unrelated compiler fixtures are synthetic.
    for path in alloc.INPUTS:
        write(path, m.local_bytes(m.ROOT, path).decode())


class GeneratorScope(unittest.TestCase):
    def test_repository_scope_checks_bound_templates_without_private_inventory(self):
        scope = m.source_scope(m.ROOT)
        obligation = scope["allocation_obligation"]
        self.assertEqual(obligation["inputs"], sorted(alloc.INPUTS))
        self.assertTrue(alloc.INPUTS <= scope["source_sha256"].keys())
        self.assertTrue(obligation["outside_check"])


class Assessment(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        self.root = Path(tmp.name)
        populate(self.root)
        self.inventory = self.root / "synthetic.json"
        self.ledger = self.root / "ledger.json"
        self.records = self.root / "records.json"
        self.ids = synthetic_ids()
        self.inventory.write_text(json.dumps(self.ids), encoding="utf-8")
        self.pin = m.digest(m.canonical(self.ids))
        self.enterContext(patch.object(m, "INVENTORY_SHA256", self.pin))
        self.enterContext(patch.object(m, "ROOT", self.root))

    def cli(self, action, *opts):
        with redirect_stderr(io.StringIO()), redirect_stdout(io.StringIO()):
            return m.main(
                [
                    action,
                    "--inventory",
                    str(self.inventory),
                    "--edition",
                    m.EDITION,
                    "--inventory-sha256",
                    self.pin,
                    "--ledger",
                    str(self.ledger),
                    *opts,
                ]
            )

    def test_incomplete_all_id_replay_never_authorizes(self):
        self.assertEqual(self.cli("build"), 0)
        data = m.read_object(self.ledger)
        self.assertIs(data["release_authorized"], False)
        scope = data["scope"]
        self.assertEqual(scope["allocation_obligation"]["inputs"], sorted(alloc.INPUTS))
        self.assertTrue(alloc.INPUTS <= scope["source_sha256"].keys())
        for name in ("Rule 21.3", "Dir 4.12"):
            self.assertEqual(data["rows"][name]["status"], "open")
            self.assertTrue(data["rows"][name]["remaining_gaps"])
        self.assertEqual(data["status_counts"], {"open": 222, "non-current": 6})
        self.assertEqual(data["rows"].keys(), self.ids.keys())
        for name, row in data["rows"].items():
            if name in m.PARTIAL:
                self.assertTrue(row["generator_basis"]["argument"])
                self.assertTrue(row["remaining_gaps"])
            elif row["status"] == "open":
                self.assertEqual(row["generator_basis"]["applicability"], "unknown")
        self.assertEqual(self.cli("check"), 1)
        self.assertEqual(self.cli("build"), 2)  # no overwrite
        del data["rows"]["Rule 9.1"]
        self.ledger.write_text(json.dumps(data), encoding="utf-8")
        self.assertEqual(self.cli("check"), 2)

    def test_canonical_pin_rejects_duplicate_or_substituted_ids_and_wrong_edition(self):
        self.inventory.write_text(json.dumps(self.ids, indent=2), encoding="utf-8")
        self.assertEqual(self.cli("build"), 0)
        self.assertEqual(self.cli("check", "--edition", "older"), 2)
        self.inventory.write_text(
            '{"Rule 9.1":"required",' + json.dumps(self.ids)[1:], encoding="utf-8"
        )
        self.assertEqual(self.cli("check"), 2)
        self.ids["Rule 900.999"] = self.ids.pop("Rule 9.1")
        self.inventory.write_bytes(m.canonical(self.ids))
        self.assertEqual(
            self.cli("check", "--inventory-sha256", m.digest(m.canonical(self.ids))), 2
        )
        self.ids["Rule 900.999"] = "mandatory"
        self.inventory.write_bytes(m.canonical(self.ids))
        new_pin = m.digest(m.canonical(self.ids))
        with (
            patch.object(m, "INVENTORY_SHA256", new_pin),
            self.assertRaisesRegex(ValueError, "counts"),
        ):
            m.inventory(self.inventory, new_pin, m.EDITION)

    def test_source_runtime_and_control_drift_invalidates_replay(self):
        self.assertEqual(self.cli("build"), 0)
        files = [
            "crates/rumoca-phase-codegen/src/templates/galec-production/kernels.c.jinja",
            "crates/rumoca-phase-codegen/src/templates/embedded-c-galec/model.h.jinja",
            "crates/rumoca-phase-solve/src/lower/algorithm_block/definedness.rs",
            "crates/rumoca-ir-galec/tests/integration/validate.rs",
        ]
        for name in files:
            path = self.root / name
            original = path.read_bytes()
            path.write_bytes(original + b"change")
            self.assertEqual(self.cli("check"), 2)
            path.write_bytes(original)
        path.write_bytes(b"anchor removed")
        self.assertEqual(self.cli("build", "--ledger", str(self.root / "new.json")), 2)

    def test_records_need_a_review_guard_test_and_current_binding(self):
        self.assertEqual(self.cli("build"), 0)
        scope = m.read_object(self.ledger)["scope_sha256"]
        review = {
            "applicability": "applicable",
            "obligations": ["typed-substitution", "whole-program"],
            "rationale": "fixture",
            "domain": "local reads",
            "constructs": ["local reads"],
            "basis_dispositions": {},
            "argument": "fixture",
            "guard": "read guard",
            "negative_test": "refusal",
            "reviewer_id": "review-01",
            "gaps": [],
            "deviations": [],
            "evidence": [],
        }
        data = {"scope_sha256": scope, "rows": {"Rule 9.1": review}}
        opts = ["--records", str(self.records)]
        for kind in ("manual", "static", "negative-test"):
            gaps = m.review_gaps(review, self.root, "Rule 9.1")
            self.assertTrue(gaps)
            anchor = f"[Rule 9.1|{kind}|supporting]"
            content = f"{anchor} synthetic evidence".encode()
            (self.root / kind).write_bytes(content)
            review["evidence"].append(
                {
                    "kind": kind,
                    "path": kind,
                    "sha256": m.digest(content),
                    "locator": anchor,
                    "result": "supporting",
                }
            )
        # Evidence for one local cannot dispose of all reachable constructs.
        self.assertTrue(m.review_gaps(review, self.root, "Rule 9.1"))
        basis = m.PARTIAL["Rule 9.1"]
        review["constructs"] = list(basis["constructs"])
        self.assertTrue(m.review_gaps(review, self.root, "Rule 9.1"))
        review["basis_dispositions"] = dict.fromkeys(basis["gaps"], "unbound note")
        self.assertTrue(m.review_gaps(review, self.root, "Rule 9.1"))
        review["basis_dispositions"] = dict.fromkeys(
            basis["gaps"], review["evidence"][0]["locator"]
        )
        self.assertFalse(m.review_gaps(review, self.root, "Rule 9.1"))
        with self.assertRaisesRegex(ValueError, "locator"):
            m.review_gaps(review, self.root, "Rule 8.6")
        for result in ("adverse", "unknown", "supporting"):
            link = review["evidence"][1]
            link["result"] = result
            with self.assertRaisesRegex(ValueError, "locator"):
                m.review_gaps(review, self.root, "Rule 9.1")
            link["locator"] = f"[Rule 9.1|static|{result}]"
            content = (link["locator"] + " synthetic evidence").encode()
            (self.root / "static").write_bytes(content)
            link["sha256"] = m.digest(content)
            self.assertEqual(
                bool(m.review_gaps(review, self.root, "Rule 9.1")),
                result != "supporting",
            )
        self.records.write_bytes(m.canonical(data))
        ledger = self.root / "reviewed.json"
        self.assertEqual(self.cli("build", *opts, "--ledger", str(ledger)), 0)
        self.assertEqual(m.read_object(ledger)["status_counts"]["open"], 221)
        self.assertEqual(self.cli("check", *opts, "--ledger", str(ledger)), 1)
        review["deviations"] = ["pending"]
        self.assertTrue(m.review_gaps(review, self.root, "Rule 9.1"))
        (self.root / "manual").write_bytes(b"stale")
        self.assertEqual(self.cli("check", *opts, "--ledger", str(ledger)), 2)
        data["scope_sha256"] = "0" * 64
        self.records.write_bytes(m.canonical(data))
        self.assertEqual(self.cli("check", *opts, "--ledger", str(ledger)), 2)

    def test_rejects_allocator_spellings_and_substitution_escapes(self):
        files = {p: m.local_bytes(self.root, p).decode() for p in alloc.INPUTS}
        for key in ("kernels.h.jinja", "kernels.c.jinja", "model.c.jinja"):
            name = alloc.EMBEDDED + key
            for bad in (
                "void *p = malloc(1);",
                "p = (calloc)(2, 1);",
                "void (*release)(void *) = free;",
                "p = aligned_alloc(8, 16);",
                "p = alloca(12);",
                "#define RESIZE realloc",
                "ma{# hidden #}lloc(1);",
                "ma\\\nlloc(1);",
                "ma??/\nlloc(1);",
                "#define CAT(x,y) x ## y",
                "#define CAT(x,y) x %:%: y",
                "{{ arbitrary_callback }}(1);",
                "{{ 'ma' ~ 'lloc' }}(1);",
            ):
                with (
                    self.subTest(key=key, bad=bad),
                    self.assertRaisesRegex(ValueError, "allocator obligation"),
                ):
                    alloc.allocation_obligation({**files, name: files[name] + bad})

    def test_refuses_unbounded_or_word_joining_kernel_substitutions(self):
        source = m.local_bytes(self.root, alloc.EMBEDDED + "kernels.h.jinja").decode()
        for bad in (
            "{% for count in [0] %}nothing;{% endfor %}",
            "{% for count in [1, 2] %}lloc();ma{% endfor %}",
            "{% for element in range(count) %}x;{% endfor %}",
            "{{ element }}",
            "{% for count in arbitrary %}x;{% endfor %}",
            "{% if flag %}ma{% endif %}lloc(1);",
            "{{ count",
        ):
            with self.subTest(bad=bad), self.assertRaises(ValueError):
                alloc.kernel(source + bad)
        with self.assertRaises(ValueError):
            alloc.kernel(source.replace("0x" + alloc.VERSION, "prefix" + alloc.VERSION))

    def test_inheritance_routing_and_wrapper_domain_are_checked_before_recording(self):
        files = {p: m.local_bytes(self.root, p).decode() for p in alloc.INPUTS}
        for name, old, new in (
            (
                alloc.EMBEDDED + "model.c.jinja",
                "{{ c_model }}_initialize_constants(self)",
                "{{ c_model }}(self)",
            ),
            (alloc.PRODUCTION + "kernels.c.jinja", "galec-kernels", "foreign"),
            (alloc.PRODUCTION + "kernels.h.jinja", "-#}", "-#}{{ another }}"),
            (alloc.EMBEDDED + "target.toml", "galec-kernels.c.jinja", "foreign"),
            (alloc.PRODUCTION + "target.toml", "kernels.h.jinja", "foreign"),
        ):
            changed = files[name].replace(old, new)
            self.assertNotEqual(changed, files[name])
            path = self.root / name
            path.write_text(changed, encoding="utf-8")
            self.assertEqual(self.cli("build"), 2)
            self.assertFalse(self.ledger.exists())
            path.write_text(files[name], encoding="utf-8")

    def test_evidence_cannot_escape_or_disappear(self):
        for path in ("../outside", str(self.inventory), "missing"):
            with self.assertRaises(ValueError):
                m.local_bytes(self.root, path)
        with self.assertRaises(ValueError):
            m.check_links(
                self.root, [{"kind": "manual", "path": "missing"}], "Rule 9.1"
            )


if __name__ == "__main__":
    unittest.main()
