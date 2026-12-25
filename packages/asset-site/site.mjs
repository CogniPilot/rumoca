import {createHash} from 'node:crypto';
import {readdir, stat} from 'node:fs/promises';
import {join, relative, resolve, sep} from 'node:path';

// The asset site: a second host for files of the published site that are too
// heavy for GitHub Pages, whose whole site may not exceed 1 GB. Every file is
// published at an address that carries a digest of its bytes, so an address
// never changes what it serves and a browser may keep it for good.

// Where the site is served. A page of the published site fetches from here.
export const origin = 'https://rumoca-assets.jgoppert.workers.dev';

// The address of a file within the site: the first 16 hex digits of its
// SHA-256, then its name.
export function address(bytes, name) {
  if (!/^[\w.-]+$/.test(name)) throw new Error('An asset is named with letters, digits, dot, dash and underscore: ' + name);
  return createHash('sha256').update(bytes).digest('hex').slice(0, 16) + '/' + name;
}

// What every file is served with: any page may fetch it, and it never changes.
export const served = Object.freeze({
  'access-control-allow-origin': '*',
  'cache-control': 'public, max-age=31556952, immutable',
});

// The host's rule file that sets those headers on every address.
export const headersFile = '/*\n  Access-Control-Allow-Origin: ' + served['access-control-allow-origin']
  + '\n  Cache-Control: ' + served['cache-control'] + '\n';

// The host's limit on one file.
export const largestFile = 25 * 1024 * 1024;

// Refuses folders that hold a file over that limit, naming every one.
export async function refuseOversized(...folders) {
  const oversized = [];
  for (const folder of folders) {
    const root = resolve(folder);
    for (const entry of await readdir(root, {recursive: true, withFileTypes: true})) {
      if (!entry.isFile()) continue;
      const path = join(entry.parentPath, entry.name), {size} = await stat(path);
      if (size > largestFile) oversized.push(relative(root, path).split(sep).join('/') + ' (' + size + ' bytes)');
    }
  }
  if (oversized.length) throw new Error('Cloudflare cannot serve a static file larger than 25 MiB: ' + oversized.sort().join(', '));
}

// The files of the site. For now one, which proves the deployment: the
// account, the address and the headers.
export const files = Object.freeze([
  {name: 'probe.txt', bytes: Buffer.from('rumoca asset site\n')},
]);
