"""Offline coverage for the archived navigation and signal trace importers."""

import unittest
from decimal import Decimal
from io import StringIO
from pathlib import Path
from tempfile import TemporaryDirectory

from tools.build_signal_cycle import signal_cycle
from tools.prepare_gps_example import WEEK, prepare, select


def gps_record(prn, sent, *, health=0):
    """One fixed-width RINEX record at the start of GPS week one."""
    def fields(*values):
        return "".join(f"{value!s:>19}" for value in values)

    return [
        f"G{prn:02d} 1980 01 13 00 00 00" + fields("1.25D-05", 0, 0),
        "    " + fields(0, 0, 0, 0),
        "    " + fields(0, "0.01", 0, 5153),
        "    " + fields(0, 0, 0, 0),
        "    " + fields(0, 0, 0, 0),
        "    " + fields(0, 0, 1),
        "    " + fields(0, health, 0),
        "    " + fields(sent),
    ]


class ReferenceNavigationTests(unittest.TestCase):
    header = ["     3.05   NAVIGATION DATA", "END OF HEADER"]

    def test_week_boundary_and_channel_order(self):
        lines = self.header + gps_record(9, "") + gps_record(4, WEEK - 10)
        lines += gps_record(4, WEEK - 1, health=1) + gps_record(4, 1)
        with TemporaryDirectory() as directory:
            source = Path(directory, "orbits.rnx")
            source.write_text("\n".join(lines), encoding="utf-8")
            output = source.with_name("ReferenceNavigation.mo")
            prepare(source, "1980-01-13T00:00:00", Decimal(60), output)
            nav = output.read_text(encoding="utf-8")
            receiver = source.with_name("ReferenceReceiver.mo").read_text(encoding="utf-8")

        self.assertEqual(nav.count("GpsEphemeris("), 2)
        self.assertLess(nav.index("prn=4,"), nav.index("healthy=false"))
        self.assertLess(nav.index("healthy=false"), nav.index("prn=9,"))
        self.assertIn("af0=0.0000125,", nav)
        self.assertIn("navigation[1,:] = gps04.navigation;", receiver)
        self.assertIn("navigation[2,:] = gps09.navigation;", receiver)

    def test_full_replay_must_fit_the_broadcast_interval(self):
        record = self.header + gps_record(4, 0)
        self.assertEqual(len(select(record, WEEK, 7200)), 1)
        with self.assertRaisesRegex(ValueError, "No GPS records"):
            select(record, WEEK, 7201)
        with self.assertRaisesRegex(ValueError, "line 3"):
            select(record[:-1], WEEK, 60)


class SignalCycleTests(unittest.TestCase):
    trace = """time,northSouth,eastWest,cycleTime
0,3,1,0
0.9999999,3,1,1
1.0000001,1,3,1
2,3,1,0
3,1,3,1
4,3,1,0
"""

    def test_committed_state_wins_at_a_transition(self):
        self.assertEqual(signal_cycle(StringIO(self.trace)), {
            "period": 2, "phases": [[0, "Green", "Red"], [1, "Red", "Green"]],
        })

    def test_conflicts_and_nonrepeating_phases_are_rejected(self):
        for row, problem in [("3,3,3,1", "CSV line 6"), ("3,1,2,1", "phases differ")]:
            with self.subTest(row=row), self.assertRaisesRegex(ValueError, problem):
                signal_cycle(StringIO(self.trace.replace("3,1,3,1", row)))
