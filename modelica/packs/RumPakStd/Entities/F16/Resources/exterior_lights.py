"""Lens geometry for the F-16's position, strobe, and ground lights."""
from airframe_mesh import material, rod


def exterior_lights(body, links):
    red = material("Red position lens", (0.52, 0.016, 0.012), roughness=0.22)
    green = material("Green position lens", (0.012, 0.43, 0.12), roughness=0.22)
    white = material("Clear lamp lens", (0.66, 0.68, 0.62), roughness=0.20)
    housing = material("Lamp housing", (0.13, 0.14, 0.16), roughness=0.65)
    rod("InletPositionLeft", (3.15, 0.62, -0.54), (3.15, 0.698, -0.54), 0.048, red, body)
    rod("InletPositionRight", (3.15, -0.62, -0.54), (3.15, -0.698, -0.54), 0.048, green, body)
    rod("TailPosition", (-7.89, 0, 3.57), (-7.96, 0, 3.57), 0.039, white, body)
    rod("TailStrobe", (-7.15, 0, 3.63), (-7.15, 0, 3.72), 0.052, white, body)
    door = links["NoseGearDoor"]
    for name, y, radius in [("LandingLamp", 0.04, 0.078), ("TaxiLamp", -0.13, 0.061)]:
        rod(name + " housing", (3.15, y, -1.10), (3.245, y, -1.10), radius * 1.12, housing, door)
        rod(name, (3.246, y, -1.10), (3.253, y, -1.10), radius, white, door)
