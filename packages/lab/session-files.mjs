// Build the shared player from its actual entry points. Any viewer code
// outside that graph stays out of a session deployment.
import {readFile, readdir, stat} from 'node:fs/promises';
import {join, posix} from 'node:path';

export async function sessionFiles(viewer) {
  const files = new Set([
    'starter.mjs', 'launch-catalog.mjs', 'starter.css', 'model-explorer.css', 'performance-timeline.css',
    'manifest.webmanifest', 'rumoca-tab.svg', 'vehicle-beams.json', 'vehicle-volumes.json',
    'earth-sites.json', 'world-hosts.json', 'vendor/THREE-LICENSE', 'LICENSE-ocean_web', 'NOTICE-ocean_web',
  ]);
  // A removed survey may still exist in a developer's build directory.
  const sites = JSON.parse(await readFile(join(viewer, 'earth-sites.json'), 'utf8'));
  for (const {groundLights} of Object.values(sites)) {
    if (!groundLights) continue;
    if (!/^[a-z0-9_-]+$/i.test(groundLights)) throw Error('Invalid lamp survey name');
    const path = 'ground-lights/' + groundLights + '.bin';
    const {size} = await stat(join(viewer, path));
    if (!size || size % 20) throw Error('Incomplete lamp survey ' + path);
    files.add(path);
  }
  for (const path of ['assets/weather','assets/planet']) {
    for (const file of (await readdir(join(viewer,path))).sort()) files.add(path+'/'+file);
  }
  return viewerModules(viewer, files);
}

// Core builds have a fixed list of dynamic entry points. Session builds
// also follow lazy imports and module URLs passed to Worker.
export async function viewerModules(viewer, roots, staticOnly = false) {
  const files = new Set(roots);
  for (const file of files) {
    if (!file.endsWith('.mjs')) continue;
    const source = await readFile(join(viewer,file),'utf8');
    const references = staticOnly
      ? source.matchAll(/(?:from\s*|^import\s*)['"](\.{1,2}\/[\w./-]+\.(?:mjs|json))['"]/gm)
      : source.matchAll(/['"](\.{1,2}\/[\w./-]+\.(?:mjs|json(?=['"]\s*with\b)))(?:\?[^'"]*)?['"]/g);
    for (const [,ref] of references) {
      const dependency = posix.join(posix.dirname(file),ref);
      if (dependency.startsWith('../')) throw Error('Viewer dependency outside the package in ' + file);
      // Optional separately built applications have their own manifests.
      if (!dependency.startsWith('actor-studio/')) files.add(dependency);
    }
  }
  return [...files].sort();
}
