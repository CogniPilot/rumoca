import assert from 'node:assert/strict';
import { execFile } from 'node:child_process';
import { createHash } from 'node:crypto';
import { mkdirSync, mkdtempSync, readFileSync, readdirSync, rmSync, truncateSync, writeFileSync } from 'node:fs';
import { createServer } from 'node:http';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { gunzipSync, gzipSync } from 'node:zlib';
import { fileURLToPath } from 'node:url';
import test from 'node:test';
import { address, files, headersFile, origin, served } from '../../packages/asset-site/site.mjs';

const repo = fileURLToPath(new URL('../../', import.meta.url));
const ci = readFileSync(join(repo, '.github/workflows/ci.yml'), 'utf8');
const run = (script, ...args) => new Promise(done => execFile(process.execPath, [join(repo, 'packages/asset-site', script), ...args],
  (error, stdout, stderr) => done({ code: error?.code ?? 0, text: stdout + stderr })));

// The built folder, and a local host for it that serves each file with the
// given headers, or with a change applied to the answer.
async function built(serve, use) {
  const out = join(mkdtempSync(join(tmpdir(), 'rumoca-asset-site-')), 'dist');
  assert.equal((await run('build.mjs', out)).code, 0);
  const server = createServer((request, response) => {
    const path = request.url.slice(1);
    let body;
    try { body = readFileSync(join(out, path)); } catch { response.writeHead(404).end(); return; }
    const answer = serve({ path, body, headers: { ...served } });
    response.writeHead(200, answer.headers).end(answer.body);
  });
  await new Promise(done => server.listen(0, '127.0.0.1', done));
  try {
    return await use(out, 'http://127.0.0.1:' + server.address().port);
  } finally {
    server.close();
    rmSync(join(out, '..'), { recursive: true, force: true });
  }
}

test('the asset site is built at addresses that name each file\'s bytes, with the rule file for its headers', async () => {
  await built(answer => answer, async out => {
    const manifest = JSON.parse(readFileSync(out + '.manifest.json', 'utf8'));
    assert.deepEqual(manifest, files.map(file => ({ path: address(file.bytes, file.name), bytes: file.bytes.length })));
    for (const { path } of manifest) {
      const digest = createHash('sha256').update(readFileSync(join(out, path))).digest('hex');
      assert.ok(path.startsWith(digest.slice(0, 16) + '/'), path);
    }
    assert.equal(readFileSync(join(out, '_headers'), 'utf8'), headersFile);
    assert.equal(headersFile, '/*\n  Access-Control-Allow-Origin: *\n  Cache-Control: public, max-age=31556952, immutable\n');
    assert.deepEqual(readdirSync(out, { recursive: true }).filter(name => !name.includes('/')).sort(),
      ['_headers', ...new Set(manifest.map(file => file.path.split('/')[0]))].sort());
  });
  assert.throws(() => address(Buffer.from('x'), '../x'), /is named with/);
});

test('the check passes on a host that serves the files as a page needs them, and names what is wrong otherwise', async () => {
  const outcome = serve => built(serve, (out, host) => run('check.mjs', out + '.manifest.json', host, '0'));
  const good = await outcome(answer => answer);
  assert.equal(good.code, 0, good.text);
  assert.match(good.text, /serves 1 file with access-control-allow-origin: \* and cache-control: public, max-age=31556952, immutable/);

  const without = name => answer => { delete answer.headers[name]; return answer; };
  const cases = [
    [without('access-control-allow-origin'), /is served with access-control-allow-origin: \(none\), not \*/],
    [answer => { answer.headers['cache-control'] = 'public, max-age=0, must-revalidate'; return answer; },
      /is served with cache-control: public, max-age=0, must-revalidate, not public, max-age=31556952, immutable/],
    [answer => { answer.body = Buffer.from('rumoca asset sitE\n'); return answer; }, /is not the file its address names/],
    [answer => { answer.body = Buffer.concat([answer.body, Buffer.from('more')]); return answer; }, /is 22 bytes, not 18/],
  ];
  for (const [serve, message] of cases) {
    const bad = await outcome(serve);
    assert.notEqual(bad.code, 0, bad.text);
    assert.match(bad.text, message);
  }
  // A file the host does not have.
  const missing = await built(answer => answer, async (out, host) => {
    rmSync(join(out, JSON.parse(readFileSync(out + '.manifest.json', 'utf8'))[0].path));
    return run('check.mjs', out + '.manifest.json', host, '0');
  });
  assert.notEqual(missing.code, 0);
  assert.match(missing.text, /answered 404/);
});

test('the Cloudflare job publishes the same artifact as GitHub Pages', () => {
  const job = ci.split('\n  deploy-cloudflare:\n')[1].split('\n  playground:\n')[0];
  assert.match(job, /github\.event_name == 'push'/);
  assert.match(job, /needs: \[detect-release-tag, build-wasm, qualify-release\]/);
  assert.match(job, /group: deploy-cloudflare\n      cancel-in-progress: false/);
  assert.match(job, /"\$main_sha" != "\$CI_SOURCE_SHA"/);
  assert.match(job, /name: github-pages\n/);
  assert.match(job, /tar -xf "\$RUNNER_TEMP\/pages-artifact\/artifact.tar"/);
  assert.match(job, /wrangler deploy --config wrangler-mirror\.jsonc --assets "\$RUNNER_TEMP\/cloudflare-site"/);
  assert.match(job, /check-worlds-open\.mjs https:\/\/rumoca-site\.jgoppert\.workers\.dev\//);
  assert.doesNotMatch(job, /needs: \[[^\]]*deploy-pages/);
  assert.equal(ci.split('secrets.CLOUDFLARE_API_TOKEN').length, 2);
});

test('the Cloudflare mirror preserves the site layout and checks asset limits', async () => {
  const root = mkdtempSync(join(tmpdir(), 'rumoca-mirror-'));
  try {
    const missing = await run('prepare-mirror.mjs', root);
    assert.notEqual(missing.code, 0);
    assert.match(missing.text, /missing index\.html/);

    for (const folder of ['', 'sim', 'library', 'user-guide', 'user-guide/nested', 'dev-guide']) {
      const destination = join(root, folder);
      mkdirSync(destination, {recursive: true});
      writeFileSync(join(destination, 'index.html'), folder);
    }
    const button = '<button id="startupRetry" type="button" hidden>Reload simulator</button>';
    const world = join(root, 'sim', 'ocean.html');
    const indy = join(root, 'sim', 'indianapolis.html');
    const model = join(root, 'sim', 'ocean.mjs');
    writeFileSync(model, 'export const name = "Ocean";');
    writeFileSync(world, button);
    writeFileSync(indy, button);
    const oversizedFile = join(root, 'oversized.wasm');
    writeFileSync(oversizedFile, '');
    truncateSync(oversizedFile, 25 * 1024 * 1024 + 1);
    const second = join(root, 'sim', 'second.bin');
    writeFileSync(second, '');
    truncateSync(second, 25 * 1024 * 1024 + 2);
    // A pull request's site build and the deployment refuse the same files, all of them.
    for (const script of ['prepare-mirror.mjs', 'check-file-sizes.mjs']) {
      const oversized = await run(script, root);
      assert.notEqual(oversized.code, 0);
      assert.match(oversized.text, /larger than 25 MiB: oversized\.wasm \(26214401 bytes\), sim\/second\.bin \(26214402 bytes\)/);
    }
    const siteStep = ci.split('Stage optional packs and measure the GitHub Pages site')[1].split('- name:')[0];
    assert.match(siteStep, /check-file-sizes\.mjs gh-pages "\$RUNNER_TEMP\/cloudflare-packs"/);
    truncateSync(oversizedFile, 25 * 1024 * 1024);
    rmSync(second);
    assert.equal((await run('check-file-sizes.mjs', root)).code, 0, 'a file of exactly the limit is served');
    rmSync(oversizedFile);

    const prepared = await run('prepare-mirror.mjs', root);
    assert.equal(prepared.code, 0, prepared.text);
    const rules = readFileSync(join(root, '_redirects'), 'utf8').split('\n');
    assert.ok(rules.includes('/ /index.html 200'));
    assert.ok(rules.includes('/sim /sim/ 308'));
    assert.ok(rules.includes('/sim/ /sim/index.html 200'));
    assert.ok(rules.includes('/user-guide/nested/ /user-guide/nested/index.html 200'));
    assert.ok(rules.every(rule => !rule.includes('ocean.html')));
    assert.equal(readFileSync(model, 'utf8'), 'export const name = "Ocean";');
    assert.match(readFileSync(world, 'utf8'), /https:\/\/cognipilot.github.io\/rumoca\/sim\/ocean.html/);
    assert.match(readFileSync(indy, 'utf8'), /href="https:\/\/cognipilot.github.io\/rumoca\/sim\/"/);
    assert.match(readFileSync(join(root, '404.html'), 'utf8'), /Open GitHub Pages backup/);
    const config = JSON.parse(readFileSync(join(repo, 'packages/asset-site/wrangler-mirror.jsonc'), 'utf8'));
    assert.equal(config.assets.html_handling, 'none');
  } finally {
    rmSync(root, {recursive: true, force: true});
  }
});

test('an optional pack can be removed from the base and restored beside it', async () => {
  const root = mkdtempSync(join(tmpdir(), 'rumoca-site-packs-'));
  const site = join(root, 'site');
  const overlay = join(root, 'optional');
  const standardModel = 'Worlds.City.World';
  const citiesModel = 'RumPakCities.Worlds.Indianapolis.World';
  const sampleTile = `library/models/${citiesModel}/tile.glb.gz`;
  const reference = 'library/ref/' + 'a'.repeat(40) + '.json';
  const sourcePaths = [
    'modelica/Rumoca/package.mo',
    'modelica/packs/RumPakStd/Worlds/City/World.mo',
    'modelica/packs/RumPakStd/Worlds/Indianapolis/World.mo',
    'modelica/packs/RumPakCities/Worlds/Indianapolis/World.mo',
  ];
  const source = index => reference.slice(0,-5)+'/'+sourcePaths[index];
  const documentation = sourcePaths.map(path=>({path,description:'Modelica help'}));
  const optionalDocs = 'library/documentation/RumPakCities.Worlds.Indianapolis.json.gz';
  const catalog = [
    {id: standardModel, model: 'RumPakStd.' + standardModel},
    {id: citiesModel, model: citiesModel},
  ];
  try {
    const original = {
      'library/catalog.json': JSON.stringify(catalog),
      [reference]: JSON.stringify(sourcePaths),
      [source(0)]: 'package Rumoca end Rumoca;',
      [source(1)]: 'model World end World;',
      [source(2)]: 'model World end World;',
      [source(3)]: 'model World end World;',
      'library/documentation/index.json.gz': gzipSync(JSON.stringify(documentation)),
      'library/documentation/catalog.json': '[{"model":"Rumoca.Simulation.Systems"}]',
      'library/main-reference/index.json.gz': gzipSync(JSON.stringify(documentation)),
      [optionalDocs]: gzipSync(JSON.stringify(documentation.slice(-1))),
      [`library/models/${standardModel}/model.json`]: '{}',
      [sampleTile]: 'mesh',
      'sim/indianapolis.html': 'Indianapolis',
      'sim/runtime/indianapolis/manifest.json': '{}',
    };
    for (const [path, contents] of Object.entries(original)) {
      mkdirSync(join(site, path, '..'), {recursive: true});
      writeFileSync(join(site, path), contents);
    }
    const split = await run('split-site-packs.mjs', site, overlay);
    assert.equal(split.code, 0, split.text);
    assert.deepEqual(JSON.parse(readFileSync(join(site, 'library/catalog.json'))), catalog.slice(0, 1));
    assert.deepEqual(JSON.parse(readFileSync(join(site, reference))), sourcePaths.slice(0, 2));
    for (const directory of ['documentation','main-reference']) {
      assert.deepEqual(JSON.parse(gunzipSync(readFileSync(join(site,'library',directory,'index.json.gz')))),documentation.slice(0,2));
    }
    for (const path of [source(0),source(1),'library/documentation/catalog.json']) {
      assert.equal(readFileSync(join(site,path),'utf8'),original[path]);
    }
    for (const path of [source(2),source(3),optionalDocs,sampleTile,'sim/indianapolis.html','sim/runtime/indianapolis/manifest.json']) {
      assert.throws(() => readFileSync(join(site, path)), {code: 'ENOENT'});
    }
    const {cpSync} = await import('node:fs');
    cpSync(overlay, site, {recursive: true});
    for (const [path, contents] of Object.entries(original)) {
      assert.deepEqual(readFileSync(join(site, path)), Buffer.from(contents), path);
    }
  } finally {
    rmSync(root, {recursive: true, force: true});
  }
});

test('every library file the asset manifest names is there, with its bytes, digest, sums line and attribution', async () => {
  const { loadManifest, resourceProblems } = await import('../../packages/asset-site/resources.mjs');
  const manifest = loadManifest();
  const resources = manifest.entries.filter(entry => entry.home === 'resources');
  assert.ok(resources.length > 0);
  assert.deepEqual(resourceProblems(manifest), []);
  // The library ships what a model reads; the site holds only generated outputs.
  for (const entry of resources) assert.match(entry.path, /^modelica\//, entry.name);
  assert.deepEqual(manifest.entries.filter(entry => entry.home === 'site' && entry.kind !== 'generated'), []);
});

test('the resources check names each way a library file can be wrong', async () => {
  const { resourceProblems } = await import('../../packages/asset-site/resources.mjs');
  const root = mkdtempSync(join(tmpdir(), 'rumoca-asset-resources-'));
  try {
    const { mkdirSync, writeFileSync } = await import('node:fs');
    mkdirSync(join(root, 'lib/w'), { recursive: true });
    const bytes = Buffer.from('mesh');
    const sha256 = createHash('sha256').update(bytes).digest('hex');
    writeFileSync(join(root, 'lib/w/a.glb'), bytes);
    writeFileSync(join(root, 'lib/ATTRIBUTION.md'), 'credit');
    writeFileSync(join(root, 'lib/SHA256SUMS'), sha256 + '  w/a.glb\n');
    const entry = { name: 'w/a.glb', home: 'resources', path: 'lib/w/a.glb', sha256, bytes: 4, license: 'CC-BY-4.0', attribution: 'lib/ATTRIBUTION.md' };
    const problems = change => resourceProblems({ entries: [{ ...entry, ...change }] }, root);
    assert.deepEqual(problems({}), []);
    assert.match(problems({ path: 'lib/w/b.glb' }).join(), /w\/a\.glb: lib\/w\/b\.glb is missing from the library/);
    assert.match(problems({ sha256: '0'.repeat(64) }).join(), /has SHA-256 [0-9a-f]{64}, not 0{64}/);
    assert.match(problems({ bytes: 5 }).join(), /is 4 bytes, not 5/);
    assert.match(problems({ license: undefined }).join(), /names no license/);
    assert.match(problems({ attribution: 'lib/w/NOTICE.md' }).join(), /its attribution lib\/w\/NOTICE\.md is missing/);
    writeFileSync(join(root, 'lib/SHA256SUMS'), '');
    assert.match(problems({}).join(), /lib\/SHA256SUMS does not list [0-9a-f]{64}  w\/a\.glb/);
    rmSync(join(root, 'lib/SHA256SUMS'));
    assert.match(problems({}).join(), /lib\/SHA256SUMS is missing/);
  } finally {
    rmSync(root, { recursive: true, force: true });
  }
});
