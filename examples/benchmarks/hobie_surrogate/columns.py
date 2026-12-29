"""Measurements from the placed Hobie. Keep the input and state time axes separate."""

from itertools import product

STEP = 1.0 / 60
COMMANDS = """
sceneWindEast sceneWindNorth sceneSeaState helm winch autopilot vang downhaul outhaul
sailVortexLattice deckManual jibManual tackAssist crewManual traveler lead jib halyard
foreAft outboard showCrew
""".split()
PANEL = """
speed course heel apparent angle rudder payout contact activeSailAerodynamics crewX crewY
crewAcross actualMainCar actualJibCar workingJib mainLoad mainTrim jibTrim mainDrive
jibDrive portJib starboardJib crewVisible
""".split()
STATE = """
east north heading surge sway yawRate heave vertical rollRate pitch pitchRate
mastRotation mastRotationRate mainCar travelerLine travelerVelocity jibSheet
jibWorkingSide ballastZ mainClewOffset trimRate[1] trimRate[2] linePaid[1] linePaid[2]
linePaid[3] windEast windNorth currentEast currentNorth waveHeight orbitalEast
orbitalNorth orbitalUp forestayTension jibHalyardTension mastRake mastBend boomElevation
mainBlockClearance jibBlockClearance[1] jibBlockClearance[2] jibAssistSide rightingSide
vaneRate targetX targetY helmTarget jibTrimTarget travelerTension sheetWindSide awx awy
crewSide crewPitch crewHeel cupSpeedChange vaneTravel
""".split()
RIG = """
rigContactVertices:64:3 mainBlockPins:2:3 jibSheetPins:5:3 standingPaths:4:3:3
sheetRotation:2:3:3 mastStations:8:3 bodyLoad:4:3 sailFluidForce:2:3 sailFluidMoment:2:3
sheetForce:3:3 hydroSectionWater:2:12 sailTail:2:6:3 sheetYaw:3 mainGooseneck:3
foilArm:4:3 sectionVolume:2:6
""".split()
INSPECTION = """
pressureJump:42 strength:9 windSpeed:2 waterSpeed:2
""".split()


def expand(fields, prefix):
    for field in fields:
        name, *dimensions = field.split(":")
        axes = [range(1, int(n) + 1) for n in dimensions]
        for index in product(*axes):
            subscript = "[" + ",".join(map(str, index)) + "]" if index else ""
            yield prefix + name + subscript


OBSERVED = [
    *PANEL,
    *expand(STATE + RIG, "system.plant."),
    *expand(INSPECTION, "system."),
]
