import { execFileSync } from 'node:child_process';
import { cpSync, readdirSync, writeFileSync } from 'node:fs';
import { join, relative, resolve } from 'node:path';

function* modelicaFiles(directory) {
  for (const entry of readdirSync(directory, {withFileTypes: true}).sort((a,b) => a.name.localeCompare(b.name))) {
    const path = join(directory, entry.name);
    if (entry.isDirectory() && entry.name !== 'Resources') yield* modelicaFiles(path);
    if (entry.isFile() && entry.name.endsWith('.mo')) yield path;
  }
}

const identifier = target => target?.parts.map(part => part.ident.text).join('.');
const nameOf = name => name?.name.map(token => token.text).join('.') || '';
const description = tokens => (tokens || []).map(token => token.text).join('');

function documentationValue(expression) {
  if (expression?.Terminal?.terminal_type === 'String') return expression.Terminal.token.text;
  const binary = expression?.Binary;
  if (binary && Object.hasOwn(binary.op ?? {}, 'Add')) {
    return documentationValue(binary.lhs) + documentationValue(binary.rhs);
  }
  return '';
}

function documentation(annotations) {
  const fields = {};
  for (const annotation of annotations) {
    const doc = annotation.ClassModification;
    if (identifier(doc?.target) !== 'Documentation') continue;
    for (const field of doc.modifications) {
      const modification = field.Modification;
      const name = identifier(modification?.target);
      if (name === 'info' || name === 'revisions') fields[name] = documentationValue(modification.value);
    }
  }
  return fields;
}

function collectClasses(classes, parent, path, entries) {
  for (const definition of Object.values(classes)) {
    if (definition.is_protected) continue;
    const id = [parent, definition.name.text].filter(Boolean).join('.');
    if (id !== 'Rumoca' && !id.startsWith('Rumoca.')) continue;
    if (entries.has(id)) throw Error('Duplicate Modelica class ' + id);
    const members = Object.values(definition.components).flatMap(component => {
      if (component.is_protected) return [];
      const role = component.causality?.Input ? 'input'
        : component.causality?.Output ? 'output'
        : component.variability?.Parameter ? 'parameter'
        : component.variability?.Constant ? 'constant' : null;
      if (!role) return [];
      return [{
        name: component.name, role,
        type: nameOf(component.type_name) + (component.shape_expr.length ? '[]' : ''),
        description: description(component.description),
      }];
    });
    entries.set(id, {
      id, parent, kind: definition.class_type, partial: definition.partial,
      description: description(definition.description), ...documentation(definition.annotation),
      path, line: definition.location.start_line, members,
    });
    collectClasses(definition.classes, id, path, entries);
  }
}

export function buildReference({repo, roots, out, revision, compiler, browserSource}) {
  const entries = new Map();
  for (const file of roots.flatMap(root => [...modelicaFiles(root)])) {
    let ast;
    try {
      ast = JSON.parse(execFileSync(compiler, ['compile', file, '--emit', 'ast-json'], {
        cwd: repo, encoding: 'utf8', maxBuffer: 256 * 1024 * 1024,
      }));
    } catch (error) {
      throw Error('Could not read Modelica documentation from ' + relative(repo,file) + ': ' +
        error.message.split('\n')[0]);
    }
    collectClasses(ast.classes, nameOf(ast.within), relative(repo,file).replaceAll('\\','/'), entries);
  }
  for (const entry of entries.values()) {
    if (entry.parent && !entries.has(entry.parent)) {
      throw Error('Missing parent package ' + entry.parent + ' for ' + entry.id);
    }
  }
  for (const file of ['reference.html','reference.mjs']) cpSync(join(browserSource,file), join(out,file));
  const classes = [...entries.values()].sort((a,b) => a.id.localeCompare(b.id));
  writeFileSync(join(out, 'reference.json'), JSON.stringify({ revision, classes }));
  console.log('Built Modelica reference for ' + classes.length + ' classes in ' + resolve(out));
}
