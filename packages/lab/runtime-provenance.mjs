import {createHash} from 'node:crypto';
import {execFileSync} from 'node:child_process';
import {readdir, readFile} from 'node:fs/promises';
import {join, relative, sep} from 'node:path';

// What a /sim runtime was built from: the rumoca commit whose compiler built
// it, a digest of the library's Modelica source it was compiled from, and the
// version of jco-transpile that turned the component into the page's modules.
// build-runtime.mjs records it in the runtime's index and manifest; the site
// (site.mjs) refuses to publish a runtime whose record is not the checkout it
// publishes from, so a stale or foreign runtime cannot pass for this commit's.

// The one version that may transpile a runtime; package.json installs it.
export const JCO_TRANSPILE_VERSION = '0.23.0';

// Include the MAT tables folded into Modelica expressions during preparation.
// Hash each path from the library root, a NUL, its bytes and a NUL, in path order.
export async function librarySourceDigest(root) {
  const files = (await readdir(root, {recursive: true, withFileTypes: true}))
    .filter(entry => entry.isFile() && /\.(mo|mat)$/.test(entry.name))
    .map(entry => relative(root, join(entry.parentPath, entry.name)).split(sep).join('/'))
    .sort();
  if (!files.some(file => file.endsWith('.mo'))) throw Error('runtime provenance: ' + root + ' holds no Modelica source');
  const digest = createHash('sha256');
  for (const file of files) digest.update(file).update('\0').update(await readFile(join(root, file))).update('\0');
  return digest.digest('hex');
}

// The commit checked out at a folder of the rumoca repository.
export function checkoutCommit(folder) {
  return execFileSync('git', ['-C', folder, 'rev-parse', 'HEAD'], {encoding: 'utf8'}).trim();
}

const COMMIT = /^[0-9a-f]{40}$/, DIGEST = /^[0-9a-f]{64}$/;

// The record of one build: the model, the commit, the source digest and the transpiler.
export function provenance({model, rumocaCommit, librarySha256, jcoTranspile}) {
  if (typeof model !== 'string' || !model) throw Error('runtime provenance: the model is not named');
  if (!COMMIT.test(rumocaCommit ?? '')) throw Error('runtime provenance: ' + JSON.stringify(rumocaCommit) + ' is not a full commit id');
  if (!DIGEST.test(librarySha256 ?? '')) throw Error('runtime provenance: ' + JSON.stringify(librarySha256) + ' is not a sha256 digest');
  if (typeof jcoTranspile !== 'string' || !jcoTranspile) throw Error('runtime provenance: the jco-transpile version is not named');
  return {model, rumocaCommit, librarySha256, jcoTranspile};
}

// A runtime's manifest checked against what is being published: its record
// must name this commit, this library source and the pinned jco-transpile, or
// the runtime is refused.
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
  if (record.jcoTranspile !== JCO_TRANSPILE_VERSION) {
    throw Error(where + ' was transpiled by jco-transpile ' + record.jcoTranspile + ', not the pinned ' + JCO_TRANSPILE_VERSION);
  }
  return record;
}
