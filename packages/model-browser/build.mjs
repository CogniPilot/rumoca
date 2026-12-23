import { execFileSync } from 'node:child_process';
import { cpSync, copyFileSync, existsSync, mkdirSync, readFileSync, readdirSync, writeFileSync } from 'node:fs';
import { join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';
import { buildReference } from './reference-build.mjs';

const here = fileURLToPath(new URL('.', import.meta.url));
const repo = resolve(here, '../..');
const out = resolve(process.argv[2] || join(repo, 'target/model-browser'));
const library = join(repo, 'modelica/Rumoca');
const revision = execFileSync('git', ['rev-parse', 'HEAD'], {cwd: repo, encoding: 'utf8'}).trim();
const items = [];
const displayNames = {BoschMicFusion9000: 'Bosch MIC IP fusion 9000i', McAllisterPark: 'McAllister Park', Hobie16: 'Hobie 16', Cubs2: 'Sport Cub S2', Rdd2: 'RDD2', Microduck: 'MicroDuck',
  OnrTumblehome: 'ONR Tumblehome', Humpback: 'Humpback whale', GreatWhite: 'Great white shark', IihrWaveBasin: 'IIHR Wave Basin', AucklandTwistedWindTunnel: 'Auckland Twisted Wind Tunnel'};
const title = id => displayNames[id] || id.replace(/([a-z])([A-Z0-9])/g, '$1 $2');
const directories = path => readdirSync(path, {withFileTypes: true})
  .filter(d => d.isDirectory() && existsSync(join(path, d.name, 'package.mo'))).map(d => d.name);
function add(kind, category, folder, entry) {
  const dir = join(library, kind, category, folder);
  const source = join(dir, entry + '.mo');
  const body = readFileSync(source, 'utf8');
  const description = (kind === 'Systems' ? readFileSync(join(dir, 'package.mo'), 'utf8') : body)
    .match(/(?:package|model)\s+\w+\s+"([^"]+)"/)?.[1] || title(folder);
  const parts = [kind, category, folder].filter(Boolean);
  const id = [...parts, entry].join('.');
  const vis = join(dir, 'Resources/Visualization');
  const assets = existsSync(vis) ? readdirSync(vis, {withFileTypes: true}).filter(f => f.isFile()).map(f => f.name) : [];
  const destination = join(out, 'models', id);
  mkdirSync(destination, {recursive: true});
  for (const asset of assets) copyFileSync(join(vis, asset), join(destination, asset));
  copyFileSync(source, join(destination, entry + '.mo'));
  const base = 'models/' + id + '/';
  const thumbnail = assets.find(a => /^preview\.(png|webp|jpg)$/.test(a));
  const repository = 'https://github.com/CogniPilot/rumoca/tree/' + revision + '/modelica/Rumoca/' + parts.join('/');
  const components = kind === 'Worlds' ? readdirSync(dir,{withFileTypes:true}).flatMap(f => {
    if (f.isDirectory() && existsSync(join(dir,f.name,'package.mo'))) return [{name:title(f.name),url:repository+'/'+f.name}];
    if (f.isFile() && f.name.endsWith('.mo') && !['package.mo','World.mo'].includes(f.name)) return [{name:title(f.name.slice(0,-3)),url:repository+'/'+f.name}];
    return [];
  }) : [];
  const credits = existsSync(join(dir,'Resources/README.md')) ? repository+'/Resources/README.md' : undefined;
  // A variant is a system a Scenario can instantiate, so a partial model is not one.
  const variant = text => /\bextends\s+Rumoca\.Simulation\.Robotics\.PartialSystem\b/.test(text) &&
    !/^\s*partial\s+model\b/m.test(text);
  const variants = kind === 'Systems' ? readdirSync(dir).filter(file => file.endsWith('.mo') &&
    variant(readFileSync(join(dir,file),'utf8'))).map(file => ({
      name:file.slice(0,-3), model:'Rumoca.'+parts.concat(file.slice(0,-3)).join('.'), url:repository+'/'+file
    })) : [];
  items.push({id, variants, kind, category: title(category), name: title(folder || category), description,
    model: 'Rumoca.' + id, source: base + entry + '.mo', thumbnail: thumbnail && base + thumbnail,
    repository, components, credits,
    resources: assets.filter(a => a !== thumbnail).map(a => ({name:a, url:base + a}))});
}

// A system folder declares its entry model. Other packages under a category,
// such as an actor's motion helpers, are not catalog entries.
for (const category of directories(join(library, 'Systems'))) {
  for (const folder of directories(join(library, 'Systems', category))) {
    const entry = folder === 'Microduck' ? 'Robot' : 'Plant';
    if (existsSync(join(library, 'Systems', category, folder, entry + '.mo'))) add('Systems', category, folder, entry);
  }
}
for (const category of directories(join(library, 'Worlds'))) {
  add('Worlds', category, '', 'World');
}
items.sort((a,b) => a.name.localeCompare(b.name, 'en'));
for (const f of ['index.html','catalog.mjs','style.css','audio.html','audio.mjs']) copyFileSync(join(here,f),join(out,f));
// The library's audio folder is a link into content/: publish the recordings, not the link.
cpSync(join(library,'Worlds/Resources/Audio'),join(out,'audio'),{recursive:true,dereference:true});
copyFileSync(join(repo,'assets/brand/rumoca.svg'),join(out,'rumoca.svg'));
for (const file of ['LICENSE', 'NOTICE']) copyFileSync(join(repo,file), join(out,file+'.txt'));
// The download is the release's archive, which the release job attaches to the
// release (ci.yml). The site holds no copy of it. The workspace version is the
// latest release's: the release change sets it on the commit that is tagged.
const version = readFileSync(join(repo,'Cargo.toml'),'utf8').match(/^\[workspace\.package\]\n(?:[^\[\n].*\n)*?version = "([\w.-]+)"/m)?.[1];
if (!version) throw Error('The workspace states no version');
writeFileSync(join(out,'release.json'),JSON.stringify({version,
  archive:'https://github.com/CogniPilot/rumoca/releases/download/v'+version+'/rumoca-library-'+version+'.zip'}));
writeFileSync(join(out,'catalog.json'),JSON.stringify(items));
console.log('Built '+items.length+' catalog entries in '+out);
// Packaging the static catalog does not require a native compiler. The
// complete site also builds the API reference from the compiler's AST.
if (process.argv[3] !== '--catalog-only') {
  const compiler = resolve(process.argv[3] || join(repo, 'target/release/rumoca'));
  buildReference({repo, library, out, revision, compiler, browserSource: here});
}
