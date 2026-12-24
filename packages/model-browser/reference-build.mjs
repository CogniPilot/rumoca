import { execFileSync } from 'node:child_process';
import { copyFileSync, mkdirSync, writeFileSync } from 'node:fs';
import { join } from 'node:path';

export function buildReference({repo, out, browserSource, mainRef = 'HEAD'}) {
  const git = (...args) => execFileSync('git', args, {cwd: repo, encoding: 'utf8'});
  const tags = git('tag', '--list', '--sort=-version:refname', 'v*').trim().split('\n').filter(Boolean);
  const candidates = [
    {name: 'main', ref: mainRef},
    ...tags.map(name => ({name, ref: 'refs/tags/' + name})),
  ];
  const versions = [];
  const inventories = new Map();
  const directory = join(out,'ref');
  mkdirSync(directory,{recursive:true});
  for (const {name,ref} of candidates) {
    const revision = git('rev-parse','--verify',ref+'^{commit}').trim();
    if (!inventories.has(revision)) {
      const files = git('ls-tree','-r','--name-only','-z',revision,'--','modelica').split('\0')
        .filter(path => /^modelica\/(?:Rumoca|packs\/\w+)\//.test(path) && path.endsWith('.mo')
          && !path.split('/').includes('Resources'));
      inventories.set(revision,files);
      if (files.length) writeFileSync(join(directory,revision+'.json'),JSON.stringify(files));
    }
    if (inventories.get(revision).length) versions.push({name,revision});
  }
  if (versions[0]?.name !== 'main') throw Error('The main revision has no Modelica sources');
  for (const file of ['reference.html','reference.mjs','reference-sources.mjs']) {
    copyFileSync(join(browserSource,file),join(out,file));
  }
  writeFileSync(join(out,'versions.json'),JSON.stringify(versions));
  console.log('Built Modelica source indexes for '+versions.length+' Git versions');
}
