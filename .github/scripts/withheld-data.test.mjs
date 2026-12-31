import assert from 'node:assert/strict';
import { execFileSync } from 'node:child_process';
import { createHash } from 'node:crypto';
import { readFileSync } from 'node:fs';
import { join } from 'node:path';
import { fileURLToPath } from 'node:url';
import test from 'node:test';
import { withheldNames as NAMES } from '../../packages/lab/withheld-data.mjs';
import { published } from '../../packages/lab/site.mjs';

// Data from the ONR Tumblehome workshop downloads (IIHR's measured records and open-water curves,
// the hull IGES and the W2025 propeller CAD) is not redistributed: those downloads state no terms
// of reuse. This row refuses it anywhere in docs/, modelica/ or packages/, by file name, by the text that
// carried it, and by the bytes of every file removed for it. The same names are refused in
// packages/ and in the published site, whatever supplies its files (packages/lab/withheld-data.mjs).

const repo = fileURLToPath(new URL('../../', import.meta.url));


// Text that marked the data inside a file: the open-water file's name, the plant's provenance
// comments, and the IIHR values at J = 0.8 and J = 0.1 as they were transcribed.
const TEXT = [
  /Open_Water_EFD/, /fitted to SIMMAN/i, /from the IGES/i, /IIHR[_ ]?(KT|KQ|eta|measurement)/i,
  /0\.35075/, /0\.0909149/, /\.601538/, /\.146444/,
];

// SHA-256 of each file removed with the workshop data: the propeller study's renders of the W2025
// blade and its tables against IIHR's measurement, and the preview drawn from the IGES strips.
const REMOVED = new Map([
  ['9681973e42c6ed4502236afe420ac5ea5fc02fa17b1454eeb357901b85686f02', 'propeller-mesh-exterior.png'],
  ['87f8483c50150c828e7b17867a56e39aab8dd9de46121ab5602e9765e6a604a6', 'propeller-mesh-section.png'],
  ['92fc2eb5fbdf14140a79d5d5a71b9d8f53db83524d3c3fb1b75e57a2e0cca604', 'propeller-mesh-walls.png'],
  ['e4e1c4ace80dc7f714962a8b416095620a2810ccd392bc14097c41726e12d5f3', 'propeller-thrust-frontier.png'],
  ['3807e52e79b8645a502afea5bb9773a3847ecba1a60eedea2d119967e312138e', 'propeller-thrust-refinement.png'],
  ['4ac173aa95b841d997940e3500be960c2daecedfa3aa7099bbbf003d3f7269ac', 'propeller-mesh-flow.csv'],
  ['5b53977a7944d2b47a8a4127fa222a401d7e4c2f68b67c922a0e8b2eafd97a6f', 'propeller-mesh-results.csv'],
  ['53edaf49a6a9dbff26c40cbdc09dea6daa595fea7ff5f433f5900bdcf8c5feec', 'propeller-mesh-seeded.csv'],
  ['578c1eff9eea08985a3317292fd11251f4e6cd53e5a59f42f2d92c19792ce44e', 'propeller-mesh-wake.csv'],
  ['5b264416ebb6b226066f95d4ca5bdafd4e023c8719ee93ae216969c79ef4d223', 'IGES-strip OnrTumblehome preview.webp'],
]);

// What in `files` ({path, bytes}) carries withheld data, one line per finding.
export function withheld(files, removed = REMOVED) {
  const found = [];
  for (const { path, bytes } of files) {
    for (const name of NAMES) if (name.test(path)) found.push(path + ': a withheld file name (' + name + ')');
    const digest = createHash('sha256').update(bytes).digest('hex');
    if (removed.has(digest)) found.push(path + ': the removed ' + removed.get(digest));
    if (bytes.includes(0)) continue;
    const text = bytes.toString('utf8');
    for (const mark of TEXT) if (mark.test(text)) found.push(path + ': withheld text (' + mark + ')');
  }
  return found;
}

// Every tracked regular file (mode 100644 or 100755): submodules and links carry no bytes here.
const tracked = () => execFileSync('git', ['ls-files', '-s', '-z', '--', 'docs', 'modelica', 'packages'], { cwd: repo, encoding: 'utf8' })
  .split('\0').filter(line => /^1006[0-9]{2} /.test(line)).map(line => line.slice(line.indexOf('\t') + 1))
  .map(path => ({ path, bytes: readFileSync(join(repo, path)) }));

test('no workshop data is in docs/, modelica/ or packages/', () => {
  assert.deepEqual(withheld(tracked()), []);
});

test('the row refuses each kind of withheld data', () => {
  const file = (path, body) => ({ path, bytes: Buffer.isBuffer(body) ? body : Buffer.from(body) });
  const cases = [
    file('docs/x/Case3.12-000_EFD.dat', '0 0'),
    file('modelica/X/Resources/onrt_wo_gap.igs', 'IGES'),
    file('docs/x/onrt-port-blade.stl', 'solid'),
    file('modelica/X/Plant.mo', '// IIHR Open_Water_EFD.dat\n'),
    file('modelica/X/Plant.mo', 'parameter Real span=.1 "from the IGES";'),
    file('docs/x/study.md', '| IIHR measurement | 0.3508 |'),
    file('docs/x/flow.csv', 'run,IIHR_KT\nA,0.35075179\n'),
  ];
  for (const one of cases) assert.equal(withheld([one]).length > 0, true, one.path + ' was not refused');
  const sha = createHash('sha256').update('blade render').digest('hex');
  assert.deepEqual(withheld([file('docs/x/renamed.png', 'blade render')], new Map([[sha, 'render']])), ['docs/x/renamed.png: the removed render']);
  assert.equal(REMOVED.size, 10);
  assert.deepEqual(withheld([file('docs/x/fine.md', 'The ONR Tumblehome, L = 3.147 m (Wang et al., 2016).')]), []);
});

test('the published site refuses every workshop file name, whatever folder supplies it', () => {
  const paths = [
    'assets/onrt/Case3.12-000_EFD.dat', 'assets/onrt/ONRT_1.1-2_EFD.dat', 'assets/onrt/open-water.json',
    'assets/x/Open_Water_EFD.dat', 'assets/x/propeller_IIHR.csv', 'assets/x/onrt_wo_gap.igs',
    'assets/x/hull.iges', 'assets/x/onrt-port-blade.stl', 'assets/x/tumblehome.glb',
  ];
  for (const path of paths) assert.ok(NAMES.some(name => name.test(path)), path + ' is not a workshop name');
  assert.deepEqual(paths.filter(published), []);
});

test('the published site refuses the sounds without recorded terms, and only those', () => {
  const sounds = ['diver-exhale.mp3', 'hull-entry-1.mp3', 'hull-entry-2.mp3'].map(name => 'assets/audio/' + name);
  assert.deepEqual(sounds.filter(published), []);
  assert.equal(withheld([{ path: 'modelica/X/Resources/Audio/hull-entry-1.opus', bytes: Buffer.from([0]) }]).length, 1);
  const cleared = ['hobie-hull-impact.wav', 'gull-1.mp3', 'piccard-engine.flac'].map(name => 'assets/audio/' + name);
  assert.deepEqual(cleared.filter(path => !published(path)), []);
});

test('the published site keeps the records of the models that train in open water, and only those', () => {
  const records = ['HarborTraffic', 'MantaRay', 'ScubaDiver'].map(name => 'fmi3/' + name + 'OpenWater.json');
  assert.deepEqual(records.filter(path => !published(path)), []);
  const refused = [
    'fmi3/PropellerOpenWater.json', 'fmi3/MantaRayOpenWater.csv', 'assets/onrt/MantaRayOpenWater.json',
    'assets/x/fmi3/MantaRayOpenWater.json',
  ];
  assert.deepEqual(refused.filter(published), []);
});
