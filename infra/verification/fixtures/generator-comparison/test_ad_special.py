"""Negative controls for binary32 host replay and retained artifact identity."""

import hashlib
import json
import tempfile
import unittest
from pathlib import Path

import ad_special as replay


def pair(x=0, status=0, recovery=replay.RECOVERY):
    first = replay.OUTPUT.pack(x, *replay.RECOVERY[1:-1], status)
    return first + replay.OUTPUT.pack(*recovery)


QUIET = 0x7FC00000
ALL_NAN = replay.INPUT.pack(*([QUIET] * 8)) + bytes(32)


def nan_pair(index=0, word=QUIET):
    values = [QUIET] * 13
    values[index] = word
    return replay.OUTPUT.pack(*values, 0) + replay.OUTPUT.pack(*replay.RECOVERY)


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
        a = nan_pair()
        for y, kind in [
            (0xFFC00000, "qnan_sign"),
            (0x7FC00001, "qnan_payload"),
            (0xFFFFFFFF, "qnan_sign_payload"),
        ]:
            with self.subTest(kind=kind):
                r = replay.compare(ALL_NAN, a, nan_pair(word=y))
                self.assertFalse(r["passed"])
                self.assertTrue(r["exact_except_quiet_nan_representation"])
                self.assertEqual(r["issue_counts"], {kind: 1})
                self.assertEqual(r["issues"][0]["after"], f"{y:08x}")
        self.assertTrue(replay.compare(ALL_NAN, a, a)["passed"])

    def test_identical_missing_or_nonquiet_results_fail_both_gates(self):
        for i in range(13):
            for word, kind in [
                (0, "missing_quiet_nan"),
                (0xFF800000, "missing_quiet_nan"),
                (0x7F800001, "nonquiet_nan"),
            ]:
                with self.subTest(i=i, word=word):
                    bad = nan_pair(i, word)
                    result = replay.compare(ALL_NAN, bad, bad)
                    self.assertTrue(result["bit_exact"])
                    self.assertFalse(result["passed"])
                    self.assertFalse(result["exact_except_quiet_nan_representation"])
                    self.assertEqual(result["issue_counts"], {kind: 1})

    def test_zero_basis_times_infinity_requires_quiet_nan(self):
        # x = (+Inf, -1, +1), zero direction and seed. Product-rule terms
        # retain 0 * Inf even where the real-arithmetic Jacobian is finite.
        inf, one, neg = 0x7F800000, 0x3F800000, 0xBF800000
        inputs = replay.INPUT.pack(inf, neg, one, 0, 0, 0, 0, 0) + bytes(32)
        values = [0xFF800000] * 2 + [QUIET, inf, QUIET, neg, one, neg]
        values.extend([QUIET, 0, QUIET, QUIET, QUIET, 0])
        recovery = replay.OUTPUT.pack(*replay.RECOVERY)
        ok = replay.OUTPUT.pack(*values) + recovery
        result = replay.compare(inputs, ok, ok)
        self.assertTrue(result["passed"])
        self.assertEqual(result["required_quiet_nan_words"], 6)
        values[2] = neg
        bad = replay.OUTPUT.pack(*values) + recovery
        result = replay.compare(inputs, bad, bad)
        self.assertFalse(result["exact_except_quiet_nan_representation"])
        self.assertEqual(result["issue_counts"], {"missing_quiet_nan": 1})

    def test_signaling_input_is_never_quieted_by_the_host_oracle(self):
        row = replay.INPUT.pack(0xFF800001, 0, 0, 0, 0, 0, 0, 0)
        with self.assertRaisesRegex(ValueError, "signaling NaN input"):
            replay.compare(row + bytes(32), pair(), pair())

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
            (pair(0x80000000), "reference_bits"),
            (pair(0x7F800000), "reference_bits"),
            (pair(QUIET), "reference_bits"),
            (pair(status=0x80000000), "unexpected_status"),
            (pair(recovery=bad), "incorrect_recovery"),
        ]:
            r = replay.compare(bytes(64), stream, stream)
            self.assertTrue(r["bit_exact"])
            self.assertFalse(r["passed"])
            self.assertFalse(r["exact_except_quiet_nan_representation"])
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
