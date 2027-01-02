"""Position balance and output integrity of derivative host timings."""

import subprocess
import tempfile
import unittest
from pathlib import Path
from unittest.mock import patch

from ad import rotation


class RotationTests(unittest.TestCase):
    def test_each_position_and_both_directions(self):
        names = ["rumoca", "analytic", "casadi-sx", "casadi-mx", "symforce"]
        orders = list(rotation.orders(names))
        self.assertEqual(len(orders), 2 * len(names))
        self.assertIn(names[::-1], orders)
        for column in zip(*orders, strict=True):
            self.assertCountEqual(column, names * 2)

    def test_changed_output_probe_or_incomplete_timing_stops_comparison(self):
        with tempfile.TemporaryDirectory() as tmp:
            folder = Path(tmp)
            (folder / "nan.bin").write_bytes(b"probe")
            (folder / "outputs.bin").write_bytes(b"outputs")
            (folder / "ns_per_call.txt").write_text("nan 0 9\n")
            with patch.object(rotation.subprocess, "run") as run:
                for data, logs in [
                    (b"probeoutputs", b"nan 0 9\n1 2\n"),
                    (b"probeoutputs", b"nan 1 9\n1 2\n3 4\n"),
                    (b"otheroutputs", b"nan 0 9\n1 2\n3 4\n"),
                ]:
                    run.return_value = subprocess.CompletedProcess([], 0, data, logs)
                    with self.assertRaises(ValueError):
                        rotation.repeat(folder, b"inputs", 2)
