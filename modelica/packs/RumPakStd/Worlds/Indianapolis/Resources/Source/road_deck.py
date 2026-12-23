"""Bake the Bates Street pilot bridge in the IndyGIS world frame."""

import json
import math

import numpy as np
from PIL import Image


class RoadDeck:
    def __init__(self, source, terrain):
        authored = json.loads((source / "road-deck.json").read_text())
        self.start = np.asarray(authored["start"])
        self.end = np.asarray(authored["end"])
        span = self.end - self.start
        self.distance = float(np.linalg.norm(span))
        self.direction = span / self.distance
        self.normal = np.array((-self.direction[1], self.direction[0]))
        self.half_width = authored["halfWidth"]
        self.replaced_ids = set(authored["sourceCenterlineIds"])
        self.aerial_tile = tuple(authored["aerialTile"])
        self.aerial_path = source / authored["aerial"]["file"]

        # Preserve exact joins with the existing ground at either end.
        divisions = math.ceil(self.distance / 2)
        self.stations = np.linspace(0, 1, divisions + 1)
        ground_start = terrain.height(*self.start)
        ground_end = terrain.height(*self.end)
        ground = ground_start + self.stations * (ground_end - ground_start)
        profile_at, profile_weight = np.asarray(authored["shape"]).T
        blend = np.interp(self.stations, profile_at, profile_weight)
        blend = blend * blend * (3 - 2 * blend)
        self.elevations = np.round(ground + blend * (authored["deckHeight"] - ground), 4)

    def position(self, index, lateral, rise=0):
        x, north = self.start + (self.end - self.start) * self.stations[index] + lateral * self.normal
        return float(x), float(self.elevations[index] + rise), float(-north)

    def elevation(self, east, north):
        portion = np.dot((east, north) - self.start, self.direction) / self.distance
        return float(np.interp(portion, self.stations, self.elevations))

    def modelica(self, destination):
        levels = ",".join(f"{height:.4f}" for height in self.elevations)
        destination.write_text(f'''within RumPakStd.Worlds.Indianapolis;
package RoadDeckData "Bates Street deck generated from Resources/Source/road-deck.json"
  constant Real start[2]={{{self.start[0]},{self.start[1]}}};
  constant Real direction[2]={{{self.direction[0]:.13f},{self.direction[1]:.13f}}};
  constant Real distance={self.distance:.10f};
  constant Real halfWidth={self.half_width};
  constant Real elevation[{len(self.elevations)}]={{{levels}}};
end RoadDeckData;
''')

    def draw(self, scene):
        for segment in range(len(self.stations) - 1):
            def strip(material, left, right, rise):
                scene.quad(material, [self.position(segment, left, rise),
                                     self.position(segment + 1, left, rise),
                                     self.position(segment + 1, right, rise),
                                     self.position(segment, right, rise)])
            strip("Asphalt", -self.half_width, self.half_width, 0)
            for side in (-1, 1):
                edge = side * self.half_width
                shoulder = edge + side * 1.1
                strip("Walks", edge, shoulder, .09)
                strip("Concrete", shoulder, shoulder + side * .22, .3)
                scene.quad("Concrete", [self.position(segment, shoulder, .3),
                                        self.position(segment + 1, shoulder, .3),
                                        self.position(segment + 1, shoulder, -.72),
                                        self.position(segment, shoulder, -.72)])
            # The lower route sees the complete underside of the span.
            strip("Concrete", -self.half_width - 1.1, self.half_width + 1.1, -.72)
            if segment % 6 in (0, 1):
                strip("Centerline", -.085, .085, .015)

    def aerial(self):
        pixels = np.asarray(Image.open(self.aerial_path).convert("RGB"), dtype=float)
        height, width = pixels.shape[:2]
        x, y = np.arange(width), np.arange(height)
        edge = np.minimum(np.minimum(x, width - 1 - x)[None, :],
                          np.minimum(y, height - 1 - y)[:, None])
        alpha = np.clip(edge / 32, 0, 1)[:, :, None]
        return Image.fromarray(np.round(pixels * alpha + np.array([112, 130, 105]) * (1 - alpha)).astype("uint8"))
