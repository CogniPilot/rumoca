# SPDX-License-Identifier: Apache-2.0
# Copyright 2026 CogniPilot Foundation.
"""Exercise the installed native extension through the public API."""

import tempfile
import unittest
from pathlib import Path

import rumoca

CRATES = Path(__file__).resolve().parents[2]


class RobotImportTest(unittest.TestCase):
    def test_articulated_arms(self):
        for kind, ext in [("mjcf", "xml"), ("sdf", "sdf"), ("hcdf", "hcdf")]:
            with self.subTest(kind=kind), tempfile.TemporaryDirectory() as tmp:
                src = CRATES / f"rumoca-import-{kind}" / "tests" / "fixtures" / f"arm.{ext}"
                importer = getattr(rumoca, f"import_{kind}")
                pkg = importer(src, name="Arm", within="Lab.Robots", strict=True)
                self.assertIsInstance(pkg, rumoca.RobotImport)
                self.assertEqual(pkg.name, "Arm")
                self.assertTrue(pkg.complete, pkg.findings)
                self.assertFalse(pkg.has_errors)
                self.assertEqual(pkg.command_joints, [] if kind == "hcdf" else ["elbow"])
                self.assertEqual(pkg.sensor_channels, [])
                self.assertTrue(pkg.source.startswith("within Lab.Robots;"))
                self.assertIn("Rumoca.MultiBodyLie.FloatingTree", pkg.source)
                self.assertIn("Rumoca.Simulation.Robotics.FloatingEntity", pkg.source)
                self.assertIn("offset={{0.0,0.0,0.25}}", pkg.source)
                self.assertIn("fixedBase=true", pkg.source)
                self.assertIn("shapes=1,pairs=0", pkg.source)
                self.assertEqual(pkg.glb[:4], b"glTF")
                self.assertEqual(pkg.thumbnail[8:12], b"WEBP")
                directory = Path(tmp) / pkg.name
                path = pkg.write(directory)
                self.assertEqual(path, directory / "package.mo")
                self.assertEqual(path.read_text(), pkg.source)
                assets = directory / "Resources" / "Visualization"
                self.assertEqual((assets / "preview.webp").read_bytes(), pkg.thumbnail)
                self.assertEqual((assets / "Arm.glb").read_bytes(), pkg.glb)
                self.assertTrue((directory / "import-report.json").is_file())
                with self.assertRaises(OSError):
                    pkg.write(directory)

    def test_findings_are_typed_and_actionable(self):
        with tempfile.TemporaryDirectory() as tmp:
            src = Path(tmp) / "arm.sdf"
            data = (CRATES / "rumoca-import-sdf" / "tests" / "fixtures" / "arm.sdf").read_text()
            src.write_text(data.replace("JointPositionController", "UnknownDevice"))
            pkg = rumoca.import_sdf(src)
            self.assertFalse(pkg.complete)
            issue = next(f for f in pkg.findings if f.level == "warning")
            self.assertIsInstance(issue, rumoca.ImportFinding)
            self.assertTrue(issue.repair)
            self.assertIn(issue.code, repr(issue))
            with self.assertRaisesRegex(ValueError, "Import needs attention"):
                rumoca.import_sdf(str(src), strict=True)
            with self.assertRaisesRegex(ValueError, "package name"):
                rumoca.import_sdf(src, name="A; end A;")


if __name__ == "__main__":
    unittest.main()
