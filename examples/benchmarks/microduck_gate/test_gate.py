import json
from pathlib import Path
import struct
import subprocess
import sys
import tempfile
import unittest


class GateTest(unittest.TestCase):
    def run_gate(self, backend, root):
        return subprocess.run(
            [sys.executable, Path(__file__).with_name("gate.py"), backend, root],
            capture_output=True,
            check=False,
        )

    def test_cpu_requires_both_scenes_to_win(self):
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            contact = {"pairs": 12, "median_rumoca_over_reference": 0.9}
            report = {
                "same_process_vs_mujoco": {"cpu": contact},
                "free_motion_same_process_vs_mujoco": {
                    "cpu": {"pairs": 12, "median_rumoca_over_reference": 0.8},
                },
            }
            for contact_ratio, expected_status in ((0.9, 0), (1.0, 1), (1.1, 1)):
                contact["median_rumoca_over_reference"] = contact_ratio
                (root / "summary.json").write_text(json.dumps(report))
                result = self.run_gate("cpu", directory)
                self.assertEqual(result.returncode, expected_status, result.stderr)

    def test_gpu_checks_parity_and_all_pairs(self):
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            trace = struct.pack("<1032f", *[0.0] * 1032)
            for scene in ("free", "contact"):
                case = root / scene
                case.mkdir()
                for trial in range(1, 6):
                    (case / f"rumoca-{trial}.f32").write_bytes(trace)
                    (case / f"warp-{trial}.f32").write_bytes(trace)
                    (case / f"rumoca-{trial}.tsv").write_text("0\t8.0\n" * 10)
                    (case / f"warp-{trial}.log").write_text(json.dumps({
                        "worlds": 1024, "steps": 24,
                        "timings_us": [10.0] * 10,
                        "contacts": [1024 if scene == "contact" else 0] * 24,
                    }))
            result = self.run_gate("gpu", directory)
            self.assertEqual(result.returncode, 0, result.stderr)
            path = root / "contact" / "rumoca-5.f32"
            path.write_bytes(struct.pack("<f", 1.0) + trace[4:])
            self.assertIn(b"trajectory mismatch", self.run_gate("gpu", directory).stderr)
            path.unlink()
            self.assertNotEqual(self.run_gate("gpu", directory).returncode, 0)


if __name__ == "__main__":
    unittest.main()
