import {createHash} from 'node:crypto';
import {readFileSync} from 'node:fs';
import {dirname, join, relative} from 'node:path';
import {fileURLToPath} from 'node:url';

// The asset manifest's `resources` entries: files the library ships (meshes a
// model reads), each pinned by its SHA-256 and carrying its attribution. Only
// generated outputs of the library are served from the asset site itself.
const repo = fileURLToPath(new URL('../../', import.meta.url));

function read(root, path) {
  try { return readFileSync(join(root, path)); } catch { return null; }
}

// Everything wrong with the manifest's library files, each named; empty when
// every file is there with the bytes it names, listed in its folder's
// SHA256SUMS, and beside the attribution its entry points to.
export function resourceProblems(manifest, root = repo) {
  const problems = [];
  const sums = new Map();
  for (const entry of manifest.entries.filter(entry => entry.home === 'resources')) {
    const bytes = read(root, entry.path);
    if (!bytes) { problems.push(entry.name + ': ' + entry.path + ' is missing from the library'); continue; }
    const digest = createHash('sha256').update(bytes).digest('hex');
    if (digest !== entry.sha256) problems.push(entry.name + ': ' + entry.path + ' has SHA-256 ' + digest + ', not ' + entry.sha256);
    if (bytes.length !== entry.bytes) problems.push(entry.name + ': ' + entry.path + ' is ' + bytes.length + ' bytes, not ' + entry.bytes);
    if (!entry.license) problems.push(entry.name + ': names no license');
    const attribution = entry.attribution && read(root, entry.attribution);
    if (!attribution) problems.push(entry.name + ': its attribution ' + (entry.attribution ?? '(none named)') + ' is missing');
    else if (dirname(relative(dirname(entry.attribution), entry.path)).startsWith('..'))
      problems.push(entry.name + ': ' + entry.path + ' is outside the folder of its attribution ' + entry.attribution);
    else {
      const folder = dirname(entry.attribution);
      if (!sums.has(folder)) sums.set(folder, read(root, join(folder, 'SHA256SUMS'))?.toString('utf8') ?? null);
      const listed = sums.get(folder);
      const line = digest + '  ' + relative(folder, entry.path);
      if (listed === null) problems.push(entry.name + ': ' + folder + '/SHA256SUMS is missing');
      else if (!listed.split('\n').includes(line)) problems.push(entry.name + ': ' + folder + '/SHA256SUMS does not list ' + line);
    }
  }
  return problems;
}

export function loadManifest(root = repo) {
  return JSON.parse(readFileSync(join(root, 'packages/asset-site/assets.json'), 'utf8'));
}

if (process.argv[1] === fileURLToPath(import.meta.url)) {
  const manifest = loadManifest();
  const problems = resourceProblems(manifest);
  if (problems.length) throw new Error('Asset manifest: ' + problems.length + ' problem' + (problems.length === 1 ? '' : 's') + ':\n  ' + problems.join('\n  '));
  const resources = manifest.entries.filter(entry => entry.home === 'resources');
  console.log('Asset manifest: ' + resources.length + ' library files, each with the bytes, digest and attribution it names.');
}
