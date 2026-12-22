import {existsSync, readFileSync, readdirSync} from 'node:fs';
import {join} from 'node:path';

export function modelMetadata(folder) {
  const path = join(folder, 'model.json');
  return existsSync(path) ? JSON.parse(readFileSync(path, 'utf8')) : {};
}

export function categorizedWorlds(root) {
  const directories = path => readdirSync(path, {withFileTypes: true}).filter(entry => entry.isDirectory());
  return directories(root).flatMap(({name:category}) => directories(join(root, category))
    .map(({name}) => ({category, name, folder: join(root, category, name)})));
}
