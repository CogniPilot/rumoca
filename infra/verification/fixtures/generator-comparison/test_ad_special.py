"""Negative controls for binary32 host replay and retained artifact identity."""

import hashlib
import json
import tempfile
import unittest
from pathlib import Path

import ad_special as replay


def pair(x=0, status=0, recovery=replay.RECOVERY):
    return replay.OUTPUT.pack(x, *([0] * 12), status) + replay.OUTPUT.pack(*recovery)


class SpecialReplay(unittest.TestCase):
    def test_ci_requires_two_ordered_distinct_plans(self):
        a = {
            "inline_policy": "none",
            "representatives": [],
            "solve_blake3": "a",
            "benchmark_inputs_sha256": {"entry": "a"},
        }
        b = dict(
            a,
            inline_policy="all",
            representatives=[0, 1, 2, 3, 4, 5, 6, 7, 2, 3, 4],
            solve_blake3="b",
        )
        replay.require_schedules(a, b)
        for pair in [
            (a, a),
            (b, a),
            (a, dict(b, solve_blake3="a")),
            (a, dict(b, benchmark_inputs_sha256={})),
        ]:
            with self.assertRaises(ValueError):
                replay.require_schedules(*pair)

    def test_original_input_digest(self):
        data = replay.corpus(replay.WORDS)
        self.assertEqual(
            hashlib.sha256(data).hexdigest(),
            "aeb5477893536082cf57e8233599e108ef5eee6cf7367d92d3ae4e62c26344ae",
        )
        self.assertEqual(len(replay.corpus(replay.WORDS + replay.EXTRA)), 10976 * 32)

    def test_qnan_representation_alone_still_fails(self):
        a = pair(0x7FC00000)
        for y, kind in [
            (0xFFC00000, "qnan_sign"),
            (0x7FC00001, "qnan_payload"),
            (0xFFFFFFFF, "qnan_sign_payload"),
        ]:
            with self.subTest(kind=kind):
                r = replay.compare(bytes(64), a, pair(y))
                self.assertFalse(r["passed"])
                self.assertTrue(r["exact_except_quiet_nan_representation"])
                self.assertEqual(r["issue_counts"], {kind: 1})
                self.assertEqual(r["issues"][0]["after"], f"{y:08x}")
        self.assertTrue(replay.compare(bytes(64), a, a)["passed"])

    def test_non_nan_bits_and_nan_class(self):
        for x, y in [
            (0, 0x80000000),
            (0, 1),
            (0x7F800000, 0xFF800000),
            (0x7FC00000, 0x7F800000),
            (0xFF800001, 0xFFC00001),
        ]:
            with self.subTest(x=x, y=y):
                r = replay.compare(bytes(64), pair(x), pair(y))
                self.assertFalse(r["passed"])
                self.assertFalse(r["exact_except_quiet_nan_representation"])

    def test_common_failures(self):
        bad = list(replay.RECOVERY)
        bad[0] = 0x80000000
        for stream, kind in [
            (pair(0x7F800001), "nonquiet_nan"),
            (pair(status=0x80000000), "unexpected_status"),
            (pair(recovery=bad), "incorrect_recovery"),
        ]:
            r = replay.compare(bytes(64), stream, stream)
            self.assertTrue(r["bit_exact"])
            self.assertFalse(r["passed"])
            self.assertEqual(r["issue_counts"], {kind: 1})

    def test_truncated_or_unpaired(self):
        streams = [
            (bytes(64), pair(), pair()[:-1]),
            (bytes(32), pair()[:56], pair()[:56]),
            (bytes(63), pair(), pair()),
            (bytes(63) + b"x", pair(), pair()),
        ]
        for args in streams:
            with self.assertRaises(ValueError):
                replay.compare(*args)

    def test_wrong_object(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            product = root / "rumoca"
            names = [
                replay.EXPANDED,
                replay.ALGORITHM,
                *[
                    f"{replay.PC}/{name}.{ext}"
                    for name in ("MatchedAD", "rumoca_galec_kernels")
                    for ext in ("c", "h")
                ],
            ]
            for name in [*names, *replay.OBJECTS, "source/MatchedAD.mo"]:
                path = product / name
                path.parent.mkdir(parents=True, exist_ok=True)
                path.write_bytes((replay.HERE / "ad/MatchedAD.mo").read_bytes())
            sha = replay.digest(path)
            data = {
                "sources": dict.fromkeys(names, sha),
                "host": {"object_sha256": dict.fromkeys(replay.OBJECTS, sha)},
                "solve_blake3": "test",
            }
            report = {
                "passed": True,
                "results": {"rumoca": data},
                "compilers": ["cc"],
                "host_target": "host",
                "common_options": replay.COMMON,
                "sha256": {"MatchedAD.mo": sha},
                "repository_commit": "test",
                "repository_dirty": False,
            }
            (root / "report.json").write_text(json.dumps(report))
            replay.artifact(root, "cc", "host")
            (product / "host0.o").write_bytes(b"stale")
            with self.assertRaisesRegex(ValueError, "host0.o"):
                replay.artifact(root, "cc", "host")
