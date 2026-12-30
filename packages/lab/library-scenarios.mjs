import {execFileSync} from 'node:child_process';
import {readdirSync} from 'node:fs';
import {join} from 'node:path';

function collectModels(classes, within, hasExperiment, models) {
  for (const [name, definition] of Object.entries(classes)) {
    const qualified = within ? `${within}.${name}` : name;
    if (definition.class_type === 'Package') {
      collectModels(definition.classes, qualified, hasExperiment, models);
    } else if (definition.class_type === 'Model' && !definition.partial &&
        (!hasExperiment || definition.annotation.some(entry =>
          entry.ClassModification?.target?.parts?.[0]?.ident?.text === 'experiment'))) {
      models.push(qualified);
    }
  }
}

// Packages can declare models in package.mo or in their own files. The
// compiler provides class names, kinds and annotations in both cases.
export function discoverModels(compiler, directory, {hasExperiment = false} = {}) {
  const models = [];
  for (const entry of readdirSync(directory, {recursive: true, withFileTypes: true})) {
    if (!entry.isFile() || !entry.name.endsWith('.mo')) continue;
    const source = join(entry.parentPath, entry.name);
    const definition = JSON.parse(execFileSync(compiler, ['compile', source, '--emit', 'ast-json'], {
      encoding: 'utf8', maxBuffer: 32 * 1024 * 1024,
    }));
    const within = definition.within?.name.map(token => token.text).join('.') ?? '';
    collectModels(definition.classes, within, hasExperiment, models);
  }
  if (models.length === 0) throw Error(`No runnable models found in ${directory}`);
  return models.sort();
}
