import {createHash} from 'node:crypto';
import {readFile} from 'node:fs/promises';
import {origin as publishedOrigin, served} from './site.mjs';

// Fetches every file of a manifest from the asset site as a page of another
// origin would, and fails unless each is there, is the file the address names,
// and is served with the headers a page needs. A deployment takes a moment to
// reach the host's edge, so a file that is not there yet is asked for again.
const [manifestPath, origin = publishedOrigin, wait = '90'] = process.argv.slice(2);
if (!manifestPath || !/^\d+$/.test(wait)) throw new Error('Usage: node packages/asset-site/check.mjs MANIFEST [ORIGIN] [SECONDS_TO_WAIT]');
const manifest = JSON.parse(await readFile(manifestPath, 'utf8'));
const deadline = Date.now() + Number(wait) * 1000;

async function problem({path, bytes}) {
  const response = await fetch(new URL(path, origin + '/'), {headers: {Origin: 'https://cognipilot.github.io'}})
    .catch(error => ({failed: error.cause?.code ?? error.message}));
  if (response.failed) return 'could not be fetched (' + response.failed + ')';
  if (!response.ok) return 'answered ' + response.status;
  const body = Buffer.from(await response.arrayBuffer());
  if (body.length !== bytes) return 'is ' + body.length + ' bytes, not ' + bytes;
  if (!path.startsWith(createHash('sha256').update(body).digest('hex').slice(0, 16) + '/')) return 'is not the file its address names';
  for (const [name, value] of Object.entries(served)) {
    if (response.headers.get(name) !== value) return 'is served with ' + name + ': ' + (response.headers.get(name) ?? '(none)') + ', not ' + value;
  }
  return null;
}

for (const file of manifest) {
  let found = await problem(file);
  // Only absence is worth waiting for; a wrong header or wrong bytes is wrong now.
  while (found && /^(answered 404|could not be fetched)/.test(found) && Date.now() < deadline) {
    await new Promise(done => setTimeout(done, 5000));
    found = await problem(file);
  }
  if (found) throw new Error(new URL(file.path, origin + '/').href + ' ' + found + '.');
}
console.log('Asset site at ' + origin + ' serves ' + manifest.length + ' file' + (manifest.length === 1 ? '' : 's')
  + ' with ' + Object.entries(served).map(([name, value]) => name + ': ' + value).join(' and ') + '.');
