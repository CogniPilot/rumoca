# SPDX-License-Identifier: Apache-2.0
"""Check the geographic publication against an offline, mixed-version Lab site."""
import json
from pathlib import Path
import tempfile
import unittest

from geographic_site import CATALOG, MODELS, SESSIONS, WORLD, geographic_catalog, stage


def write(path, value):
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_bytes(value if isinstance(value, bytes) else json.dumps(value).encode())


def read(path):
    return json.loads(path.read_bytes())


def world(name):
    model = 'RumPakStd.' + name if name.startswith('Worlds.') else name
    return dict(id=name, model=model, kind='Worlds')


class GeographicSite(unittest.TestCase):
    def setUp(self):
        scratch = tempfile.TemporaryDirectory()
        self.addCleanup(scratch.cleanup)
        self.dest = Path(scratch.name) / 'out'
        self.source = src = Path(scratch.name) / 'site'
        self.standard = world('Worlds.PurdueAirport.World')
        self.survey = dict(world('Extra.Worlds.Small.World'), preview={'terrainId': 'snapshot'})
        self.active = world('Worlds.Ocean.World')
        self.globe = world(WORLD)
        self.original = [self.active, self.standard, self.survey, self.globe]
        write(src / CATALOG, self.original)
        for row in self.original:
            write(src / MODELS / row['id'] / 'scene.glb.gz', b'scene')
        for file in ('city_builder.js', 'city_builder_bg.wasm', 'district-model.json'):
            write(src / MODELS / WORLD / file, b'earth')
        write(src / MODELS / 'Entities.Extra' / 'shared.glb.gz', b'entity')
        write(src / 'sim/earth-sites.json', {row['model']: {} for row in self.original})
        write(src / 'sim/world-hosts.json', {
            'airport': dict(model=self.standard['model'], feature='test', page='./airport.html'),
            'ocean': dict(model=self.active['model'], page='./ocean.html')})
        write(src / 'sim/launcher.json', dict(test=True, sessions=True))
        write(src / 'sim/runtime/airport/manifest.json', {})
        write(src / 'sim/airport.html', b'old')
        write(src / 'concept/terrain/large.bin', b'old')
        self.version = 'f' * 16
        self.rows = [dict(world=w['model'], sha256=h * 64, bytes=5)
                     for w, h in zip(self.original, 'aabc')]
        self.rows[2]['browser'] = self.rows[3]['browser'] = dict(sha256='d' * 64, bytes=5)
        write(src / SESSIONS / 'index.json', dict(version=self.version, placements=self.rows))
        for char in 'abce':
            write(src / SESSIONS / (char * 64 + '.rumsim'), b'image')
        write(src / SESSIONS / ('d' * 64 + '.programs'), b'cache')
        for version in [self.version, '1' * 16]:
            write(src / SESSIONS / version / 'rumoca_lab.js', b'js')
            write(src / SESSIONS / version / 'rumoca_lab_bg.wasm', b'wasm')

    def test_prune_by_model_keep_shared_assets_and_player(self):
        stage(self.source, self.dest)
        catalog = read(self.dest / CATALOG)
        self.assertEqual([entry['id'] for entry in catalog], [self.active['id'], WORLD])
        self.assertEqual(catalog, geographic_catalog(catalog))
        self.assertEqual(read(self.dest / SESSIONS / 'index.json'),
                         dict(version=self.version, placements=[self.rows[0], self.rows[3]]))
        self.assertEqual(set(read(self.dest / 'sim/world-hosts.json')), {'ocean'})
        self.assertEqual(set(read(self.dest / 'sim/earth-sites.json')), {self.active['model'], WORLD})
        self.assertEqual(read(self.dest / 'sim/launcher.json'), {'sessions': True})
        for path in (MODELS / self.survey['id'], MODELS / self.standard['id'],
                     SESSIONS / ('1' * 16), SESSIONS / ('b' * 64 + '.rumsim'),
                     SESSIONS / ('e' * 64 + '.rumsim'), 'sim/airport.html', 'sim/runtime/airport', 'concept'):
            self.assertFalse((self.dest / path).exists(), path)
            self.assertTrue((self.source / path).exists(), path)
        for path in (MODELS / 'Entities.Extra/shared.glb.gz', MODELS / WORLD / 'city_builder.js',
                     SESSIONS / ('a' * 64 + '.rumsim'), SESSIONS / ('d' * 64 + '.programs'),
                     SESSIONS / self.version / 'rumoca_lab.js'):
            self.assertEqual((self.dest / path).read_bytes(), (self.source / path).read_bytes())
            self.assertFalse((self.dest / path).samefile(self.source / path))

    def test_link_never_shares_mutable_entries(self):
        stage(self.source, self.dest, link=True)
        for path in (CATALOG, SESSIONS / 'index.json', SESSIONS / self.version / 'rumoca_lab.js',
                     MODELS / WORLD / 'city_builder_bg.wasm', 'sim/launcher.json'):
            self.assertFalse((self.dest / path).samefile(self.source / path))
        for path in (SESSIONS / ('a' * 64 + '.rumsim'), SESSIONS / ('d' * 64 + '.programs')):
            self.assertTrue((self.dest / path).samefile(self.source / path))
        self.assertEqual(read(self.source / CATALOG), self.original)

    def test_park_and_optional_drive_retire_with_their_pack_and_sessions(self):
        drive = world('Worlds.CoastalDrive.World')
        park = world('Worlds.McAllisterPark.World')
        write(self.source / CATALOG, self.original + [park, drive])
        index = read(self.source / SESSIONS / 'index.json')
        for row in [drive, park]:
            write(self.source / MODELS / row['id'] / 'preview.webp', b'old')
            index['placements'].append(dict(world=row['model'], sha256='e' * 64, bytes=5))
        write(self.source / SESSIONS / 'index.json', index)
        sim = self.source / 'sim'
        hosts = read(sim / 'world-hosts.json')
        hosts['coastal-drive'] = dict(model=drive['model'], page='./coastal-drive/index.html',
                                      manifest='./coastal-drive/pack.json', feature='coastal')
        write(sim / 'world-hosts.json', hosts)
        write(sim / 'launcher.json', dict(sessions=True, coastal=True))
        write(sim / 'packs.json', ['coastal-drive', 'other'])
        write(sim / 'coastal-drive/pack.json', dict(worlds=[drive]))
        write(sim / 'coastal-drive/index.html', b'old')
        write(sim / 'coastal-drive/runtime/road.wasm', b'old')
        write(sim / 'other/pack.json', dict(worlds=[self.active]))
        stage(self.source, self.dest)
        self.assertEqual(read(self.dest / 'sim/packs.json'), ['other'])
        self.assertEqual(read(self.dest / 'sim/launcher.json'), {'sessions': True})
        self.assertTrue((self.dest / 'sim/other/pack.json').is_file())
        self.assertFalse((self.dest / 'sim/coastal-drive').exists())
        self.assertTrue((sim / 'coastal-drive/runtime/road.wasm').is_file())
        self.assertEqual(read(self.dest / SESSIONS / 'index.json')['placements'],
                         [self.rows[0], self.rows[3]])
        for row in [drive, park]:
            self.assertFalse((self.dest / MODELS / row['id']).exists())

    def test_already_filtered_catalog_removes_leftovers_but_keeps_shared_packs(self):
        drive = world('Worlds.CoastalDrive.World')
        write(self.source / CATALOG, geographic_catalog(self.original))
        write(self.source / MODELS / drive['id'] / 'preview.webp', b'old')
        write(self.source / 'sim/packs.json', ['shared', 'roads'])
        write(self.source / 'sim/roads/pack.json', dict(worlds=[drive]))
        write(self.source / 'sim/shared/pack.json', dict(worlds=[drive, self.active]))
        stage(self.source, self.dest)
        self.assertEqual(read(self.dest / 'sim/packs.json'), ['shared'])
        self.assertTrue((self.dest / 'sim/shared/pack.json').is_file())
        self.assertFalse((self.dest / 'sim/roads').exists())
        self.assertFalse((self.dest / MODELS / drive['id']).exists())

    def test_existing_and_nested_outputs_are_untouched(self):
        write(self.dest / 'keep', b'keep')
        for path in (self.dest, self.source / 'subsite', self.source):
            with self.assertRaises(ValueError):
                stage(self.source, path)
        self.assertEqual((self.dest / 'keep').read_bytes(), b'keep')
        self.assertFalse((self.source / 'subsite').exists())

    def test_broken_pack_does_not_publish(self):
        write(self.source / SESSIONS / ('a' * 64 + '.rumsim'), b'truncated')
        with self.assertRaisesRegex(ValueError, 'byte count'):
            stage(self.source, self.dest)
        self.assertFalse(self.dest.exists())

    def test_symlink_rolls_back_new_tree(self):
        (self.source / 'sim/alias').symlink_to(self.source / CATALOG)
        with self.assertRaisesRegex(ValueError, 'symbolic link'):
            stage(self.source, self.dest)
        self.assertFalse(self.dest.exists())
