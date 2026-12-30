# SPDX-License-Identifier: Apache-2.0
"""Local Lab host for geographic sessions. Only source rasters and vectors persist."""
import argparse
import functools
import gzip
import hashlib
import http.server
import json
import math
import logging
from pathlib import Path
import subprocess
import tempfile
import threading
import urllib.parse

import crossings
from airports import Airports
from blocks import Blocks
from greenery import Greenery
from places import Places
from rails import Rails
from streets import Streets
from water import Water
from earth_map import EarthMap
from geographic_site import WORLD, geographic_catalog

GROUND = 4096
BLOCK = 1024
LOCKS = [threading.Lock() for _ in range(64)]


def encoded(obj):
    return json.dumps(obj, allow_nan=False, separators=(',', ':')).encode()


def cached(count):
    """Coalesce concurrent reads of the geometry and its contact data."""
    def decorate(fn):
        locks = [threading.Lock() for _ in range(64)]
        lookup = functools.lru_cache(count)(fn)

        @functools.wraps(fn)
        def get(owner, *args):
            with locks[hash(args) % len(locks)]:
                return lookup(owner, *args)
        return get
    return decorate


class Earth:
    def __init__(self, site, cache, terrain):
        self.site, self.cache, self.terrain = site, cache, terrain
        self.airports = Airports(cache)
        self.assets = site / 'library/models' / WORLD
        self.blocks = Blocks(cache)
        self.greenery = Greenery(cache, terrain)
        self.places = Places(cache)
        self.streets = Streets(cache)
        self.rails = Rails(cache, terrain)
        self.water = Water(cache)
        self.map = EarthMap(cache)
        self.origins = {}
        self.extracts = {}
        self.jobs = threading.BoundedSemaphore(5)

    def build(self, task, origin, **fields):
        args = [self.terrain, task, '--latitude', str(origin['latitude']),
                '--longitude', str(origin['longitude'])]
        for name, value in fields.items():
            if value is True:
                args.append('--' + name.replace('_', '-'))
            elif value is not None:
                args.extend(['--' + name, str(value)])
        with self.jobs:
            subprocess.run(args, check=True, timeout=95)

    def locate(self, query):
        code = query.get('airport', '').strip()
        if code:
            lat, lon, elevation, osm = self.airports.resolve(code)
            result = dict(latitude=lat, longitude=lon, elevation=elevation,
                          source=hashlib.sha256(osm.read_bytes()).hexdigest())
        else:
            lat, lon = float(query['lat']), float(query['lon'])
            if not (-85 < lat < 85 and -180 < lon < 180):
                raise ValueError('Enter a location inside the Mercator tile grid')
            result = dict(latitude=lat, longitude=lon)
        key = hashlib.sha256(encoded(result)).hexdigest()
        with LOCKS[hash(key) % len(LOCKS)]:
            if key in self.origins:
                return self.origins[key]
            if code:
                path = self.cache / (key + '.json')
                self.build('aerodrome', result, input=osm, index_only=True, output=path)
                self.extracts[key] = osm
                result['departures'] = json.loads(path.read_bytes())
                if not result['departures']:
                    raise ValueError('No usable runway. Choose a different airport or coordinates.')
            result['key'] = key
            self.origins[key] = result
            if not code:
                try:
                    data = json.loads(self.ground(key, 0, 0)['grid'])
                    result['elevation'] = max(0, data['heights'][0])
                except Exception:
                    self.origins.pop(key, None)
                    raise
        return result

    @cached(64)
    def field_codes(self, key, x, z, padding=0):
        origin = self.origins[key]
        departure = self.extracts[key].name.split('.')[0] if key in self.extracts else None
        codes = self.airports.nearby(origin['latitude'], origin['longitude'],
                                      x*GROUND-padding, z*GROUND-padding, GROUND+2*padding)
        return tuple(code for code in codes if code != departure)

    @cached(48)
    def airfield(self, key, code):
        # Project axes once into the flight chart, including strips whose
        # thresholds and reference point fall in different terrain cells.
        try:
            _, _, level, source = self.airports.passing(code)
            with tempfile.TemporaryDirectory() as folder:
                out = Path(folder) / 'axes.json'
                self.build('aerodrome', self.origins[key], input=source, index_only=True, output=out)
                axes = [dict(row, elevation=level) for row in json.loads(out.read_bytes())]
                return source, level, axes
        except (ValueError, OSError, subprocess.SubprocessError) as error:
            logging.warning("Skipping unavailable runway data for %s (%s)", code, error)
            return None

    @cached(64)
    def airfield_grid(self, key, x, z):
        strips, fields, sources = [], [], []
        # The departure is at the chart origin. Limit its grading and building
        # extract to the same halo as any other field.
        if key in self.extracts and -2 <= x < 2 and -2 <= z < 2:
            strips.extend(self.origins[key].get('departures', ()))
            sources.append(self.extracts[key])
        try:
            owned = self.field_codes(key, x, z)
            # Include long runways and their shoulders across cell boundaries.
            for code in self.field_codes(key, x, z, 6144):
                airport = self.airfield(key, code)
                if airport and airport[2]:
                    sources.append(airport[0])
                    strips.extend(airport[2])
                    if code in owned:
                        fields.append(code)
        except (ValueError, OSError) as error:
            logging.warning("Nearby airports unavailable (%s)", error)
        return strips, fields, tuple(p for p in sources if p.name.endswith('.osm.json'))

    def block_airfields(self, key, x, z):
        return self.airfield_grid(key, x * BLOCK // GROUND, z * BLOCK // GROUND)

    @cached(5)
    def pavement(self, key, code=None):
        origin = self.origins[key]
        if code is None:
            source, level = self.extracts[key], origin['elevation']
        else:
            field = self.airfield(key, code)
            if not field:
                raise ValueError('No mapped runway')
            source, level, _ = field
        with tempfile.TemporaryDirectory() as folder:
            out = Path(folder) / 'airport.glb'
            self.build('aerodrome', origin, input=source, elevation=level, output=out)
            return out.read_bytes()

    @cached(64)
    def ground(self, key, x, z):
        origin = self.origins[key]
        with tempfile.TemporaryDirectory() as folder:
            out = Path(folder) / 'ground.glb'
            strips, fields, _ = self.airfield_grid(key, x, z)
            runway = Path(folder) / 'departures.json' if strips else None
            if runway:
                runway.write_bytes(encoded(strips))
            coast = Path(folder) / 'water'
            banks = []
            inland = Path(folder) / 'banks'
            coast.write_bytes(self.water.read(origin['latitude'], origin['longitude'],
                                              x * GROUND, z * GROUND, GROUND, banks))
            inland.write_bytes(encoded(banks))
            self.build('cell', origin, cache=self.cache, water=coast, inland=inland, west=x*GROUND, south=z*GROUND,
                       span=GROUND, output=out, departures=runway, elevation=origin.get('elevation'))
            grid = json.loads(out.with_suffix('.json').read_bytes())
            grid['airfields'] = fields
            return {'grid': encoded(grid), 'ground': out.read_bytes()}

    def raster(self, key, x, z):
        west, south = x*BLOCK, z*BLOCK
        grid = self.elevation_grid(key, west//GROUND, south//GROUND)
        step = int(grid['step'])
        side = BLOCK//step+1
        start = ((south % GROUND)//step)*grid['side'] + (west % GROUND)//step
        heights = [grid['heights'][start+j*grid['side']+i] for j in range(side) for i in range(side)]
        return dict(west=west, south=south, side=side, heights=heights, step=step)

    @cached(12)
    def elevation_grid(self, key, x, z):
        return json.loads(self.ground(key, x, z)['grid'])

    def abutment(self, key, east, north):
        # Send only the four vertices around a bridge end, including when
        # it lies across a page boundary. Rust samples the same DEM diagonal.
        south = -north
        grid = self.elevation_grid(key, math.floor(east/GROUND), math.floor(south/GROUND))
        step, side = grid['step'], grid['side']
        x = min(side-2, math.floor((east-grid['west'])/step))
        z = min(side-2, math.floor((south-grid['south'])/step))
        index = z*side + x
        return dict(west=grid['west']+step*x, south=grid['south']+step*z, step=step, side=2,
                    heights=[grid['heights'][index+i] for i in (0, 1, side, side+1)])

    @cached(72)
    def roads(self, key, x, z):
        origin = self.origins[key]
        lat, lon = origin['latitude'], origin['longitude']
        path = self.streets.read(lat, lon, x*BLOCK, z*BLOCK, BLOCK)
        data = json.loads(path.read_bytes())
        local = crossings.projector(origin)
        for way in data['elements']:
            tags, points = way['tags'], way['geometry']
            if tags.get('bridge') == 'yes' and len(points) >= 2 and tags.get('highway') not in (
                    'footway', 'cycleway', 'pedestrian', 'path'):
                way['abutments'] = [self.abutment(key, *local(p)) for p in (points[0], points[-1])]
        return encoded(dict(latitude=lat, longitude=lon, map=data, grid=self.raster(key, x, z)))

    @cached(48)
    def buildings(self, key, x, z):
        origin = self.origins[key]
        west, south = x*BLOCK, z*BLOCK
        data = self.blocks.read(origin['latitude'], origin['longitude'], west, south, BLOCK,
                                airport=self.block_airfields(key, x, z)[2])
        with tempfile.TemporaryDirectory() as folder:
            root = Path(folder)
            (root/'raster').write_bytes(encoded(self.raster(key, x, z)))
            self.build('parcels', origin, input=data, heights=root/'raster', output=root/'buildings',
                       obstacles=root/'boxes', signs=root/'signs', weights=self.assets/'district-model.json')
            return {name: (root/name).read_bytes() for name in ('buildings', 'boxes', 'signs')}

    @cached(1)
    def fleet(self):
        return subprocess.check_output([self.terrain, 'fleet'], timeout=30)

    @cached(20)
    def vegetation(self, key, x, z):
        strips, _, _ = self.block_airfields(key, x, z)
        local = dict(self.origins[key], departures=strips)
        page = self.streets.read(local["latitude"], local["longitude"], x*BLOCK, z*BLOCK, BLOCK)
        return self.greenery.read(local, self.raster(key, x, z), BLOCK, json.loads(page.read_bytes()))

    @cached(8)
    def railway(self, key, x, z):
        return self.rails.read(self.origins[key], self.raster(key, x, z), BLOCK,
                               lambda: self.buildings(key, x, z)['boxes'])

    @cached(20)
    def bridges(self, key, x, z):
        origin = self.origins[key]
        streets = self.streets.read(origin['latitude'], origin['longitude'], x*BLOCK, z*BLOCK, BLOCK)
        ways = json.loads(streets.read_bytes())['elements']
        lines = list(crossings.paths(origin, ways, x, z, BLOCK))
        if not lines:
            return b''
        grids = [self.elevation_grid(key, i, j)
                 for i, j in crossings.terrain_cells(lines, GROUND)]
        with self.jobs:
            return subprocess.check_output([self.terrain, 'crossings'],
                                           input=encoded(dict(grids=grids, paths=lines)), timeout=30)

    @cached(24)
    def ambience(self, key, x, z):
        origin = self.origins[key]
        halo = 224
        area = (origin['latitude'], origin['longitude'], x*BLOCK-halo, z*BLOCK-halo, BLOCK+2*halo)
        buildings = self.blocks.read(*area, airport=self.block_airfields(key, x, z)[2])
        roads = self.streets.read(*area)
        with tempfile.TemporaryDirectory() as folder:
            root = Path(folder)
            (root/'raster').write_bytes(encoded(self.raster(key, x, z)))
            self.build('ambience', origin, buildings=buildings, roads=roads,
                       heights=root/'raster', output=root/'ambience')
            return (root/'ambience').read_bytes()

    @cached(12)
    def activity(self, key, x, z):
        origin = self.origins[key]
        roads = json.loads(self.roads(key, x, z))
        frontage = self.buildings(key, x, z)["buildings"]
        with tempfile.TemporaryDirectory() as folder:
            root = Path(folder)
            (root/'parcels').write_bytes(frontage)
            (root/'grid').write_bytes(encoded(roads['grid']))
            (root/'roads').write_bytes(encoded(roads['map']))
            self.build("streets", origin, input=root/'roads', heights=root/'grid',
                       activity=root/'parcels', output=root/'activity')
            return (root/'activity').read_bytes()

    def catalog(self):
        return encoded(geographic_catalog(json.loads((self.site / 'library/catalog.json').read_bytes())))

    def fetch(self, kind, query):
        if kind == 'fleet':
            return self.fleet()
        if kind == 'saplings':
            return self.greenery.models()
        if kind == 'map':
            return encoded(self.map.read(int(query['z']), int(query['x']), int(query['y'])))
        if kind == 'places':
            return encoded(self.places.search(query.get('q', '')[:120]))
        if kind == 'search':
            return encoded(self.airports.search(query.get('q', '')[:120]))
        if kind == 'origin':
            return encoded(dict(self.locate(query), groundSpan=GROUND, blockSpan=BLOCK))
        key = query['key']
        if key not in self.origins:
            raise ValueError('Reload to restore the flight origin')
        if kind == 'airport' and 'code' not in query and key in self.extracts:
            return self.pavement(key)
        x, z = int(query['x']), int(query['z'])
        if abs(x)>40000 or abs(z)>40000:
            raise ValueError('Invalid cell')
        if kind == 'airport':
            code = query.get('code')
            if code not in self.field_codes(key, x, z):
                raise ValueError('Airport outside cell')
            return self.pavement(key, code)
        if kind == 'rails':
            return self.railway(key, x, z)
        if kind == 'crossings':
            return self.bridges(key, x, z)
        if kind == 'greenery':
            return self.vegetation(key, x, z)
        if kind == 'ambience':
            return self.ambience(key, x, z)
        if kind == 'activity':
            return self.activity(key, x, z)
        if kind == 'roads':
            return self.roads(key, x, z)
        if kind in ('grid', 'ground'):
            return self.ground(key, x, z)[kind]
        if kind in ('boxes', 'buildings', 'signs'):
            return self.buildings(key, x, z)[kind]
        raise ValueError('Unknown layer')


class Lab(http.server.SimpleHTTPRequestHandler):
    def end_headers(self):
        self.send_header('Cross-Origin-Opener-Policy', 'same-origin')
        self.send_header('Cross-Origin-Embedder-Policy', 'credentialless')
        super().end_headers()

    def do_GET(self):
        url = urllib.parse.urlparse(self.path)
        catalog = url.path == '/library/catalog.json'
        if not catalog and not url.path.startswith('/sim/earth/'):
            return super().do_GET()
        layer = url.path.rsplit('/', 1)[-1]
        try:
            options = dict(urllib.parse.parse_qsl(url.query, max_num_fields=12))
            data = self.server.earth.catalog() if catalog else self.server.earth.fetch(layer, options)
        except (KeyError, ValueError, OSError, subprocess.SubprocessError) as error:
            self.send_error(422, 'Unable to load geographic source', str(error))
            return
        zipped = 'gzip' in self.headers.get('Accept-Encoding', '') and len(data)>2048
        if zipped:
            data = gzip.compress(data, compresslevel=3, mtime=0)
        self.send_response(200)
        if zipped:
            self.send_header('Content-Encoding', 'gzip')
        self.send_header('Content-Type', 'model/gltf-binary' if layer in ('airport', 'ground', 'fleet', 'saplings', 'signs', 'crossings', 'rails') else 'application/json')
        self.send_header('Content-Length', str(len(data)))
        self.send_header('Cache-Control', 'no-store' if catalog or layer == 'origin' else 'private, max-age=300')
        self.end_headers()
        try:
            self.wfile.write(data)
        except (BrokenPipeError, ConnectionResetError):
            pass


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    for name in ('site', 'cache', 'terrain'):
        parser.add_argument('--'+name, type=Path, required=True)
    parser.add_argument('--port', type=int, default=48632)
    args = parser.parse_args()
    args.cache.mkdir(exist_ok=True, parents=True)
    handler = functools.partial(Lab, directory=str(args.site))
    with http.server.ThreadingHTTPServer(('127.0.0.1', args.port), handler) as host:
        host.earth = Earth(args.site, args.cache, args.terrain)
        host.serve_forever()


if __name__ == '__main__':
    main()
