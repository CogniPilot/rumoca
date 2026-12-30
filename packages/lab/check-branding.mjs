import {readFile} from 'node:fs/promises';
import assert from 'node:assert/strict';

const [trial] = process.argv.slice(2);
if (!trial) throw new Error('Usage: node packages/lab/check-branding.mjs SIM_URL');
const base = new URL(trial);
const pages = ['.', 'index.html', 'ocean.html', 'onrt.html', 'wreck-mesh.html', 'wreck-volume.html', 'fw/index.html', 'sitl/index.html'];
// The model basin's page is part of /sim with the files it loads. Its propeller page, that page's flow
// fields, the measured trial records and the wind tunnel are not.
const basin = ['assets/onrt/geometry.bin', 'assets/onrt/parts.json', 'assets/onrt/wake.json',
  'assets/onrt/materials/epoxy-diff.webp', 'assets/onrt/rumoca-logo-color.svg'];
const unpublished = ['assets/onrt/Case3.12-000_EFD.dat', 'assets/onrt/ONRT_1.1-2_EFD.dat', 'onrt-propeller.html', 'yru-tunnel.html', 'yru-tunnel.mjs', 'generated/yru-geometry.mjs', 'assets/onrt/open-water.json', 'assets/onrt/port-surface.bin.gz',
  'assets/onrt/startup-rumoca/turn-velocity.bin.gz', 'assets/onrt/blade-normal/turn-velocity.bin', 'assets/yru-tunnel/'];
const modules = ['ocean-entry.mjs', 'wreck-volume.mjs', 'fleet-repository-catalog.mjs', 'setup.mjs'];

async function get(path) {
  const response = await fetch(new URL(path, base));
  assert.ok(response.ok, path + ' returned ' + response.status);
  return response;
}

for (const path of [...pages, ...modules]) {
  const response = await get(path);
  const text = await response.text();
  assert.ok(!/Ocean Web|Back to ocean_web|<title>ocean_web/i.test(text), path + ' still exposes the old name');
  if (pages.includes(path)) {
    assert.match(text, /<title>[^<]*Rumoca Lab[^<]*<\/title>/, path + ' must identify Rumoca Lab');
    const icon = /<link rel="icon" href="([^"]+)"/.exec(text)?.[1];
    assert.ok(icon, path + ' must declare its tab icon');
    assert.equal(new URL(icon, new URL(path, base)).href, new URL('rumoca-tab.svg', base).href);
  }
  if (path === '.' || path === 'index.html') {
    assert.match(text, /<title>Empty World · Rumoca Lab<\/title>/);
    assert.match(text, /rel="manifest"/);
  }
  if (path === 'ocean.html') {
    assert.match(text, /<title>Rumoca Lab<\/title>/);
    assert.match(text, /<option value="ocean">Open ocean<\/option>/);
    assert.match(text, /rel="manifest"/);
  }
  if (path === 'setup.mjs') assert.match(text, /RumocaLabScenario\.mo/);
  if (path === 'onrt.html') {
    assert.match(text, /<title>ONR Tumblehome · Rumoca Lab<\/title>/);
    assert.ok(!text.includes('onrt-propeller.html'), 'the basin page links to no page that is not published');
  }
}
for (const path of basin) await get(path);
for (const path of unpublished) {
  assert.equal((await fetch(new URL(path, base))).status, 404, path + ' is not published');
}
const tab = await get('rumoca-tab.svg');
assert.deepEqual(Buffer.from(await tab.arrayBuffer()), await readFile(new URL('./viewer/rumoca-tab.svg', import.meta.url)));
const manifest = await (await get('manifest.webmanifest')).json();
assert.equal(manifest.icons[0].src, './favicon.svg?rumoca');
const icon = await get(manifest.icons[0].src);
assert.deepEqual(Buffer.from(await icon.arrayBuffer()), await readFile(new URL('../../assets/brand/rumoca.svg', import.meta.url)));
assert.equal(manifest.name, 'Rumoca Lab');
assert.equal(manifest.short_name, 'Rumoca Lab');
console.log('Rumoca Lab branding passed for the viewer pages, runtime messages, scenario filename and manifest.');
