import {createHash} from 'node:crypto';
import {execFileSync} from 'node:child_process';
import {readdir, readFile} from 'node:fs/promises';
import {join, relative, sep} from 'node:path';

// What a /sim runtime was built from: the rumoca commit whose compiler built
// it, and a digest of the library's Modelica source it was compiled from.
// build-runtime.mjs records it in the runtime's index and manifest; the site
// (site.mjs) refuses to publish a runtime whose record is not the checkout it
// publishes from, so a stale or foreign runtime cannot pass for this commit's.

// The digest of a library's Modelica source: every .mo file under its root,
// in path order, each as its path from the root, a NUL, its bytes and a NUL.
export async function librarySourceDigest(root) {
  const options = {recursive: true, withFileTypes: true};
  const entries = await readdir(root, options);
  const mounts = entries.filter(entry => entry.isSymbolicLink() &&
    (entry.name === 'Worlds' || entry.name === 'Systems') && entry.parentPath.split(sep).at(-1) === 'Rumoca');
  for (const mount of mounts) entries.push(...await readdir(join(mount.parentPath, mount.name), options));
  const files = entries
    .filter(entry => entry.isFile() && entry.name.endsWith('.mo'))
    .map(entry => relative(root, join(entry.parentPath, entry.name)).split(sep).join('/'))
    .sort();
  if (files.length === 0) throw Error('runtime provenance: ' + root + ' holds no Modelica source');
  const digest = createHash('sha256');
  for (const file of files) digest.update(file).update('\0').update(await readFile(join(root, file))).update('\0');
  return digest.digest('hex');
}

// The commit checked out at a folder of the rumoca repository.
export function checkoutCommit(folder) {
  return execFileSync('git', ['-C', folder, 'rev-parse', 'HEAD'], {encoding: 'utf8'}).trim();
}

const COMMIT = /^[0-9a-f]{40}$/, DIGEST = /^[0-9a-f]{64}$/;

// The record of one build: the model, the commit and the source digest.
export function provenance({model, rumocaCommit, librarySha256}) {
  if (typeof model !== 'string' || !model) throw Error('runtime provenance: the model is not named');
  if (!COMMIT.test(rumocaCommit ?? '')) throw Error('runtime provenance: ' + JSON.stringify(rumocaCommit) + ' is not a full commit id');
  if (!DIGEST.test(librarySha256 ?? '')) throw Error('runtime provenance: ' + JSON.stringify(librarySha256) + ' is not a sha256 digest');
  return {model, rumocaCommit, librarySha256};
}

// A runtime's manifest checked against what is being published: its record
// must name this commit and this library source, or the runtime is refused.
export function requireBuiltFrom(manifest, {rumocaCommit, librarySha256}, where) {
  const built = manifest?.builtFrom;
  if (!built) throw Error(where + ' records no build provenance; rebuild it with build-runtime.mjs --built-from and --library');
  const record = provenance(built);
  if (record.rumocaCommit !== rumocaCommit) {
    throw Error(where + ' was built by rumoca ' + record.rumocaCommit + ', not this checkout ' + rumocaCommit);
  }
  if (record.librarySha256 !== librarySha256) {
    throw Error(where + ' was built from library source ' + record.librarySha256 + ', not this checkout\'s ' + librarySha256);
  }
  return record;
}
