import assert from 'node:assert/strict';
import {execFileSync} from 'node:child_process';
import {createHash} from 'node:crypto';
import {mkdir, mkdtemp, readFile, readdir, rm, symlink, writeFile} from 'node:fs/promises';
import {tmpdir} from 'node:os';
import {join} from 'node:path';
import {unpackGenerated} from './unpack-generated.mjs';

// The unpack step refuses an archive that is not the pinned one, a member
// outside the generated folders, and a member that is a link.
const work = await mkdtemp(join(tmpdir(), 'sim-unpack-'));
try {
  // An archive of `members` (paths under a staging folder), and what pins it.
  async function archive(name, stage, members) {
    const file = join(work, name + '.tar.gz');
    execFileSync('tar', ['-czf', file, '-C', stage, ...members]);
    return {file, pinned: {file: name + '.tar.gz', sha256: createHash('sha256').update(await readFile(file)).digest('hex')}};
  }
  const refused = async ({file, pinned}, pattern) => {
    const out = join(work, 'out-' + pattern.source.replace(/\W+/g, '-').slice(0, 24));
    await assert.rejects(unpackGenerated(file, out, pinned), pattern);
    assert.deepEqual(await readdir(out).catch(() => []), [], 'a refused archive unpacks nothing');
  };

  const good = join(work, 'good');
  await mkdir(join(good, 'world'), {recursive: true});
  await writeFile(join(good, 'world/manifest.json'), '{"index":"x.json"}');
  await writeFile(join(good, 'network-config.json'), '{}');
  const whole = await archive('whole', good, ['world', 'network-config.json']);
  assert.match(await unpackGenerated(whole.file, join(work, 'unpacked'), whole.pinned), /^Unpacked 2 files of 2 generated folders/);
  assert.equal(await readFile(join(work, 'unpacked/world/manifest.json'), 'utf8'), '{"index":"x.json"}');

  // Another archive than the pinned one.
  await refused({file: whole.file, pinned: {file: 'pinned.tar.gz', sha256: '0'.repeat(64)}}, /This is not the pinned archive/);

  // A member outside the generated folders.
  await writeFile(join(good, 'elsewhere.txt'), 'x');
  await refused(await archive('outside', good, ['world', 'elsewhere.txt']), /a path outside the generated folders: elsewhere\.txt/);

  // A symbolic link, here to a file outside the folder it would be unpacked into.
  const linked = join(work, 'linked');
  await mkdir(join(linked, 'world'), {recursive: true});
  await symlink('../../../outside-target', join(linked, 'world/escape'));
  await refused(await archive('symlink', linked, ['world']), /neither a file nor a folder: l/);

  // A hard link: two names of one file in the archive.
  const hard = join(work, 'hard');
  await mkdir(join(hard, 'world'), {recursive: true});
  await writeFile(join(hard, 'world/a.json'), '{}');
  execFileSync('ln', [join(hard, 'world/a.json'), join(hard, 'world/b.json')]);
  await refused(await archive('hardlink', hard, ['world']), /neither a file nor a folder: h/);

  console.log('Unpack passed: the pinned archive unpacks; another digest, a member outside the generated folders, a symbolic link and a hard link are each refused and unpack nothing.');
} finally {
  await rm(work, {recursive: true, force: true});
}
