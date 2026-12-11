import {execFileSync} from 'node:child_process';
import {createHash} from 'node:crypto';
import {createReadStream} from 'node:fs';
import {mkdir, readdir, rm} from 'node:fs/promises';
import {resolve} from 'node:path';
import {pathToFileURL} from 'node:url';
import {generatedArchive, generatedRoots} from './site.mjs';

// Unpacks the pinned archive of Ocean Web's generated folders, after
// checking that it is the pinned one. Returns a line saying what it did.
// `pinned` is the archive expected; only the check of this function names another.
export async function unpackGenerated(archivePath, outPath, pinned = generatedArchive) {
  const digest = createHash('sha256');
  for await (const chunk of createReadStream(archivePath)) digest.update(chunk);
  const found = digest.digest('hex');
  if (found !== pinned.sha256) {
    throw new Error('This is not the pinned archive: its SHA-256 is ' + found + ', and ' + pinned.file + ' has ' + pinned.sha256 + '.');
  }
  // Every member is a file or a folder: a link could name a place outside the folder it is unpacked into.
  // The first character of a verbose listing line is the member's type.
  const types = execFileSync('tar', ['-tvzf', archivePath], {encoding: 'utf8', maxBuffer: 1 << 26}).split('\n').filter(Boolean);
  const link = types.find(line => line[0] !== '-' && line[0] !== 'd');
  if (link) throw new Error('The archive holds a member that is neither a file nor a folder: ' + link);
  // Every member is inside one of the generated folders.
  const members = execFileSync('tar', ['-tzf', archivePath], {encoding: 'utf8', maxBuffer: 1 << 26}).split('\n').filter(Boolean);
  const outside = members.filter(member => member.startsWith('/') || member.split('/').includes('..') || !generatedRoots.includes(member.split('/')[0]));
  if (outside.length) throw new Error('The archive holds a path outside the generated folders: ' + outside[0]);
  const out = resolve(outPath);
  await rm(out, {recursive: true, force: true});
  await mkdir(out, {recursive: true});
  execFileSync('tar', ['-xzf', resolve(archivePath), '-C', out]);
  return 'Unpacked ' + members.filter(member => !member.endsWith('/')).length + ' files of ' + (await readdir(out)).length + ' generated folders into ' + out + '.';
}

if (import.meta.url === pathToFileURL(process.argv[1]).href) {
  const [archivePath, outPath] = process.argv.slice(2);
  if (!archivePath || !outPath) throw new Error('Usage: node packages/sim/unpack-generated.mjs ' + generatedArchive.file + ' OUT_FOLDER');
  console.log(await unpackGenerated(archivePath, outPath));
}
