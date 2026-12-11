import {readdir, stat} from 'node:fs/promises';
import {join, resolve} from 'node:path';

// Measures a folder that is about to be published as the static site, and
// fails when it is over its budget. GitHub Pages publishes at most 1 GB; the
// budget stops short of that, so a site which only just fits is not published.
const budget = 950e6;
const [sitePath] = process.argv.slice(2);
if (!sitePath) throw new Error('Usage: node packages/sim/site-size.mjs SITE_FOLDER');
const root = resolve(sitePath);
const parts = new Map();
for (const entry of await readdir(root, {recursive: true, withFileTypes: true})) {
  if (!entry.isFile()) continue;
  const full = join(entry.parentPath, entry.name);
  const part = full.slice(root.length + 1).split('/').length > 1 ? full.slice(root.length + 1).split('/')[0] + '/' : '(files at the top)';
  parts.set(part, (parts.get(part) ?? 0) + (await stat(full)).size);
}
const megabytes = bytes => (bytes / 1e6).toFixed(1) + ' MB';
const whole = [...parts.values()].reduce((sum, bytes) => sum + bytes, 0);
console.log('Site: ' + megabytes(whole) + ' of a ' + megabytes(budget) + ' budget. '
  + [...parts].sort((a, b) => b[1] - a[1]).map(([part, bytes]) => part + ' ' + megabytes(bytes)).join(', ') + '.');
if (whole > budget) {
  throw new Error('The site is ' + megabytes(whole - budget) + ' over its budget. Publish less, or the host will refuse it.');
}
