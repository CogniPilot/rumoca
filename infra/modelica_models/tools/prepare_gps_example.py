"""Build the Modelica reference constellation from a RINEX 3 navigation file."""

import argparse
import math
import re
from datetime import datetime
from decimal import Decimal, InvalidOperation
from pathlib import Path

WEEK = 604800
GPS_EPOCH = datetime(1980, 1, 6)


def gps_seconds(date):
    # RINEX GPS navigation records already use GPS calendar time.
    return int((date - GPS_EPOCH).total_seconds())


def record(lines):
    """Decode one eight-line GPS record and resolve its transmission week."""
    prn = int(lines[0][1:3])
    clock = datetime.strptime(lines[0][4:23], "%Y %m %d %H %M %S")

    def field(row, column, default=None):
        start = (23 if row == 0 else 4) + column * 19
        text = lines[row][start:start + 19].strip()
        if not text and default is not None:
            return default
        value = Decimal(text.upper().replace("D", "E"))
        if not value.is_finite():
            raise ValueError("Non-finite GPS field")
        return value

    week, health = field(5, 2), field(6, 1)
    toe, sqrt_a, eccentricity = field(3, 0), field(2, 3), field(2, 1)
    if not (1 <= prn <= 32 and week >= 0 and week == int(week) and health == int(health)
            and sqrt_a > 0 and 0 <= eccentricity < Decimal("0.5")):
        raise ValueError("Invalid satellite or orbit")
    fit_hours = field(7, 1, 4)
    nav = dict(
        prn=prn, week=int(week), toe=toe, toc=gps_seconds(clock) - int(week) * WEEK,
        fitHalfSpan=(fit_hours if fit_hours > 0 else 4) * 1800,
        sqrtA=sqrt_a, e=eccentricity, meanAnomaly0=field(1, 3), meanMotionCorrection=field(1, 2),
        argumentOfPerigee=field(4, 2), ascendingNode0=field(3, 2), ascendingNodeRate=field(4, 3),
        inclination0=field(4, 0), inclinationRate=field(5, 0),
        latitudeCos=field(2, 0), latitudeSin=field(2, 2), radiusCos=field(4, 1), radiusSin=field(1, 1),
        inclinationCos=field(3, 1), inclinationSin=field(3, 3),
        af0=field(0, 0), af1=field(0, 1), af2=field(0, 2), groupDelay=field(6, 2), healthy=health == 0,
    )
    orbit = int(week) * WEEK + toe
    tow = field(7, 0, -1)
    # Merged archives may omit transmission time. In that case the reference
    # epoch must also have occurred by the beginning of the replay.
    sent = orbit
    if 0 <= tow < 2 * WEEK:
        sent = tow + WEEK * math.floor((orbit - tow + WEEK // 2) / WEEK)
    return nav, orbit, sent


def select(lines, start, duration):
    end = next((i for i, line in enumerate(lines) if "END OF HEADER" in line), None)
    if end is None or not re.match(r"\s*3\.", lines[0]):
        raise ValueError("Expected a RINEX 3 navigation file")
    latest = {}
    for i in range(end + 1, len(lines)):
        if not re.match(r"G\d\d ", lines[i]):
            continue
        try:
            nav, orbit, sent = record(lines[i:i + 8])
        except (ValueError, IndexError, InvalidOperation) as error:
            raise ValueError(f"Invalid GPS navigation record at line {i + 1}") from error
        span = nav["fitHalfSpan"]
        if sent > start or start < orbit - span or start + duration > orbit + span:
            continue
        prn = nav["prn"]
        if prn not in latest or (sent, orbit) > latest[prn][:2]:
            latest[prn] = sent, orbit, nav
    if not latest:
        raise ValueError("No GPS records cover the requested scenario")
    return [latest[prn][2] for prn in sorted(latest)]


def literal(value):
    if isinstance(value, Decimal):
        value = int(value) if value == int(value) else value.normalize()
    return str(value).lower()


def prepare(source, epoch, duration, output):
    if not duration.is_finite() or duration <= 0:
        raise ValueError("Duration must be finite and positive")
    start = gps_seconds(datetime.strptime(epoch, "%Y-%m-%dT%H:%M:%S"))
    week, tow = divmod(start, WEEK)
    records = select(source.read_text(encoding="utf-8").splitlines(), start, duration)
    ephemerides, channels, observations = [], [], []
    for index, nav in enumerate(records, 1):
        fields = ",\n      ".join(f"{key}={literal(value)}" for key, value in nav.items())
        ephemerides.append(f"    GpsEphemeris({fields})")
        channel = f"gps{nav['prn']:02d}"
        channels.append(f"""  GpsL1Satellite {channel}(
    nav=ReferenceNavigation.nav[{index}],week=week,startTow=startTow,
    enuRotation=enuRotation,antennaEcef=antennaEcef,antennaEnu=antennaEnu,
    nSurfaces=nSurfaces,surfaces=surfaces,samplePeriod=samplePeriod,
    elevationMask=elevationMask,receiverSensitivity=receiverSensitivity,receiverClockBias=receiverClockBias);""")
        observations.append(f"  navigation[{index},:] = {channel}.navigation;")
    output.write_text(f"""within Rumoca.GNSS.Examples;
package ReferenceNavigation "Archived GPS LNAV data for {epoch} GPS time"
  constant Integer week = {week};
  constant Real startTow(unit="s") = {tow};
  constant Integer nSatellites = {len(records)};
  constant GpsEphemeris nav[nSatellites] = {{
""" + ",\n".join(ephemerides) + "\n  };\nend ReferenceNavigation;\n", encoding="utf-8")
    output.with_name("ReferenceReceiver.mo").write_text("""within Rumoca.GNSS.Examples;
block ReferenceReceiver "GPS receiver for the archived broadcast constellation"
  extends UrbanGpsReceiver(week=ReferenceNavigation.week,startTow=ReferenceNavigation.startTow);
  output Real navigation[ReferenceNavigation.nSatellites,5];
""" + "\n".join(channels + ["equation"] + observations + ["end ReferenceReceiver;", ""]), encoding="utf-8")


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("source", type=Path, help="RINEX 3 navigation file")
    parser.add_argument("epoch", help="GPS calendar time YYYY-MM-DDThh:mm:ss")
    parser.add_argument("duration", type=Decimal, help="Scenario duration in seconds")
    parser.add_argument("output", type=Path, help="Path to ReferenceNavigation.mo")
    args = parser.parse_args()
    prepare(args.source, args.epoch, args.duration, args.output)
