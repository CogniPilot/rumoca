# SPDX-License-Identifier: Apache-2.0
"""Stage only the library and simulator for a NeuralEarth-capable Lab host.

Run geographic_site.py SOURCE DESTINATION on a built site with NeuralEarth
assets and sessions. Point neural_earth.py at the new site. This deliberately
excludes separate terrain demos and site-root shortcuts into retired surveys.
"""
import argparse
import json
import os
from pathlib import Path
import re
import shutil

WORLD = 'RumPakCities.Worlds.NeuralEarth.World'
CATALOG = Path('library/catalog.json')
MODELS = Path('library/models')
SESSIONS = Path('sim/sessions')


def geographic_catalog(items):
    pack = Path(__file__).resolve().parents[3] / 'modelica/packs'
    metadata = json.loads((pack / 'RumPakCities/Worlds/NeuralEarth/model.json').read_bytes())
    entry = dict(id=WORLD, model=WORLD, environment=WORLD, kind='Worlds', key='NeuralEarth',
                 resources=[], variants=[], systems={}, components=[])
    entry.update(metadata)
    entry['credits'] = [
        dict(text='NASA Blue Marble and Black Marble', url='https://science.nasa.gov/earth/earth-observatory/earth-at-night/maps/'),
        dict(text='Place search © GeoNames (indexed)', url='https://www.geonames.org/'),
        dict(text='CC BY 4.0', url='https://creativecommons.org/licenses/by/4.0/'),
        dict(text='OurAirports', url='https://ourairports.com/data/'),
        dict(text='OpenFreeMap', url='https://openfreemap.org/'),
        dict(text='© OpenMapTiles', url='https://openmaptiles.org/'),
        dict(text='© OpenStreetMap contributors', url='https://www.openstreetmap.org/copyright'),
        dict(text='Trees estimated from Meta and WRI CHMv2 (2026), source imagery © 2016 Vantor',
             url='https://registry.opendata.aws/dataforgood-fb-forestsv2/'),
        dict(text='CC BY 4.0', url='https://creativecommons.org/licenses/by/4.0/'),
        dict(text='Mapzen Terrain Tiles', url='https://registry.opendata.aws/terrain-tiles/')]
    retired = set(entry.get('replaces', [])) | {WORLD}
    return [item for item in items if item['id'] not in retired
            and not item.get('preview', {}).get('terrainId')] + [entry]


def session_files(source, index, worlds):
    """Follow the surviving references, including shared images and Wasm programs."""
    rows = [p for p in index['placements'] if p['world'] in worlds]
    if not any(p['world'] == WORLD for p in rows):
        raise ValueError('Prepare NeuralEarth sessions before staging')
    version = index['version']
    if not re.fullmatch('[a-f0-9]{16}', version):
        raise ValueError('Invalid session runtime version')
    for name in ('rumoca_lab.js', 'rumoca_lab_bg.wasm'):
        if not (source / SESSIONS / version / name).is_file():
            raise ValueError(f'Missing session runtime {version}/{name}')
    files = set()
    for row in rows:
        for ref, suffix in [(row, '.rumsim'), (row.get('browser'), '.programs')]:
            if not ref:
                continue
            digest = ref['sha256']
            if not re.fullmatch('[a-f0-9]{64}', digest):
                raise ValueError('Invalid session digest')
            path = SESSIONS / (digest + suffix)
            if (source / path).stat().st_size != ref['bytes']:
                raise ValueError(f'Incorrect byte count for {path}')
            files.add(path)
    return {**index, 'placements': rows}, files


def pack_files(source, retired, hosts, updated, skip):
    """A separately staged world pack owns one folder. Keep shared packs intact."""
    index = Path('sim/packs.json')
    listed = json.loads((source / index).read_bytes()) if (source / index).is_file() else []
    removed = set()
    for key in set(listed) | hosts:
        if not re.fullmatch('[a-z0-9-]+', key):
            raise ValueError('Invalid staged world pack ID')
        folder = Path('sim') / key
        manifest = source / folder / 'pack.json'
        if (source / folder).is_symlink() or manifest.is_symlink():
            raise ValueError('Unexpected symbolic link in staged world pack')
        if manifest.is_file():
            entries = json.loads(manifest.read_bytes()).get('worlds', [])
            if not entries or not all(row.get('model', '').removeprefix('RumPakStd.') in retired
                                      for row in entries):
                continue
        elif key not in hosts:
            continue
        removed.add(key)
        skip.add(folder)
    if (source / index).is_file():
        updated[index] = [key for key in listed if key not in removed]


def host_files(source, worlds, retired, updated, skip):
    """Drop only host pages and feature flags that belong to retired worlds."""
    sites = Path('sim/earth-sites.json')
    if (source / sites).is_file():
        table = json.loads((source / sites).read_bytes())
        updated[sites] = {model: site for model, site in table.items() if model in worlds}
    hosts = Path('sim/world-hosts.json')
    table = json.loads((source / hosts).read_bytes()) if (source / hosts).is_file() else {}
    retained = {k: v for k, v in table.items() if v['model'] in worlds}
    if (source / hosts).is_file():
        updated[hosts] = retained
    active = list(retained.values())
    retired_packs = set()
    launcher = Path('sim/launcher.json')
    if (source / launcher).is_file():
        updated[launcher] = json.loads((source / launcher).read_bytes())
    for key in table.keys() - retained.keys():
        host = table[key]
        skip.add(Path('sim/runtime') / key)
        page, flag = host.get('page'), host.get('feature')
        if host.get('manifest') == f'./{key}/pack.json':
            retired_packs.add(key)
        elif page and not any(h.get('page') == page for h in active):
            skip.add(Path('sim') / page)
        if flag and not any(h.get('feature') == flag for h in active):
            updated.get(launcher, {}).pop(flag, None)
    pack_files(source, retired, retired_packs, updated, skip)


def plan(source):
    original = json.loads((source / CATALOG).read_bytes())
    catalog = geographic_catalog(original)
    worlds = {item['model'] for item in catalog if item['kind'] == 'Worlds'}
    retired = {item['id'] for item in original} - {item['id'] for item in catalog}
    # A partially trimmed input can retain folders even after its catalog changed.
    retired.update(next(item for item in catalog if item['id'] == WORLD).get('replaces', []))
    skip = {MODELS / key for key in retired}
    for name in ('district-model.json', 'city_builder.js', 'city_builder_bg.wasm'):
        if not (source / MODELS / WORLD / name).is_file():
            raise ValueError(f'Missing NeuralEarth asset {name}')
    session_index = SESSIONS / 'index.json'
    index, files = session_files(source, json.loads((source / session_index).read_bytes()), worlds)
    updated = {CATALOG: catalog, session_index: index}
    host_files(source, worlds, retired, updated, skip)
    keep = files | {session_index, SESSIONS / index['version']}
    skip.update(p.relative_to(source) for p in (source / SESSIONS).iterdir()
                if p.relative_to(source) not in keep)
    return updated, skip, files


def stage(source, destination, link=False):
    source = source.resolve(strict=True)
    if destination.is_symlink() or destination.exists() or source in destination.resolve().parents:
        raise ValueError('Choose a new destination outside the source site')
    updated, skip, images = plan(source)

    def ignore(folder, names):
        parent = Path(folder).relative_to(source)
        omitted = []
        for name in names:
            path = parent / name
            if path in updated or path in skip:
                omitted.append(name)
            elif (source / path).is_symlink():
                raise ValueError(f'Unexpected symbolic link {path} in built site')
        return omitted

    def copy(src, dst):
        path = Path(src).relative_to(source)
        speech = path.parent == Path('sim/assets/speech') and re.fullmatch(r'[a-f0-9]{64}\.bin', path.name)
        if link and (path in images or speech):
            os.link(src, dst)
        else:
            shutil.copy2(src, dst)

    destination.mkdir()
    try:
        for subtree in ('library', 'sim'):
            if (source / subtree).is_symlink():
                raise ValueError(f'Expected a built {subtree} directory')
            shutil.copytree(source / subtree, destination / subtree, ignore=ignore, copy_function=copy)
        for path, content in updated.items():
            (destination / path).write_text(json.dumps(content, separators=(',', ':'), allow_nan=False))
    except BaseException:
        shutil.rmtree(destination)
        raise


if __name__ == '__main__':
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('source', type=Path)
    parser.add_argument('destination', type=Path)
    parser.add_argument('--link', action='store_true',
                        help='Hardlink only immutable, hash-named sessions and speech data on the same filesystem')
    args = parser.parse_args()
    stage(args.source, args.destination, args.link)
