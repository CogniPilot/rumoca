import assert from 'node:assert/strict';

const [trial] = process.argv.slice(2);
if (!trial) throw new Error('Usage: node packages/sim/check-branding.mjs SIM_URL');
const base = new URL(trial);
const pages = ['.', 'index.html', 'wreck-mesh.html', 'wreck-volume.html', 'fw/index.html', 'sitl/index.html'];
// The model basin and the wind tunnel are not part of /sim.
const unpublished = ['onrt.html', 'onrt-propeller.html', 'yru-tunnel.html', 'assets/onrt/open-water.json', 'assets/yru-tunnel/'];
const modules = ['sailing-live.mjs', 'wreck-volume.mjs', 'fleet-repository-catalog.mjs', 'setup.mjs'];

async function get(path) {
  const response = await fetch(new URL(path, base));
  assert.ok(response.ok, path + ' returned ' + response.status);
  return response;
}

for (const path of [...pages, ...modules]) {
  const response = await get(path);
  const text = await response.text();
  assert.ok(!/Ocean Web|Back to ocean_web|<title>ocean_web/i.test(text), path + ' still exposes the old name');
  if (path === '.' || path === 'index.html') {
    assert.match(text, /<title>Rumoca Sim<\/title>/);
    assert.match(text, /<option value="ocean">Open ocean<\/option>/);
    assert.match(text, /rel="manifest"/);
  }
  if (path === 'setup.mjs') assert.match(text, /RumocaSimScenario\.mo/);
}
for (const path of unpublished) {
  assert.equal((await fetch(new URL(path, base))).status, 404, path + ' is not published');
}
const manifest = await (await get('manifest.webmanifest')).json();
assert.equal(manifest.name, 'Rumoca Sim');
assert.equal(manifest.short_name, 'Rumoca Sim');
console.log('Rumoca Sim branding passed for the viewer pages, runtime messages, scenario filename and manifest.');
