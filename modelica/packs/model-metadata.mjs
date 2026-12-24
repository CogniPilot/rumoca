import {existsSync, readFileSync, readdirSync} from 'node:fs';
import {join} from 'node:path';

export function modelMetadata(folder, file = 'model.json') {
  const path = join(folder, file);
  return existsSync(path) ? JSON.parse(readFileSync(path, 'utf8')) : {};
}

export function modelPackages(root) {
  return readdirSync(root, {withFileTypes: true})
    .filter(entry => entry.isDirectory() && existsSync(join(root, entry.name, 'package.mo')))
    .map(({name}) => ({name, folder: join(root, name)}));
}
