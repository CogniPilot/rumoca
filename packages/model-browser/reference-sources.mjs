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

export function describeAst(ast, path) {
  const entries = new Map();
  collectClasses(ast.classes, nameOf(ast.within), path, entries);
  return entries;
}

export function sourceIndex(paths) {
  const entries = new Map();
  for (const path of paths) {
    const id = path.replace(/^modelica\/(?:packs\/)?/, '').replace(/\/package\.mo$|\.mo$/,'').replaceAll('/','.');
    const parent = id.split('.').slice(0,-1).join('.');
    entries.set(id, {id, parent, path, kind:path.endsWith('/package.mo')?'Package':'Class', description:''});
  }
  return entries;
}

export function sourceFor(classes,id) {
  for (let owner = id; owner; owner = owner.split('.').slice(0,-1).join('.')) {
    if (classes.has(owner)) return classes.get(owner);
  }
}

let parser;
export async function parseSource(source,path) {
  parser ??= loadParser();
  const wasm = await parser;
  return JSON.parse(wasm.parse_ast_json(source,path));
}

async function loadParser() {
  const config = await fetch('./reference-runtime.json');
  const directory = config.ok ? (await config.json()).directory : '../pkg/release-full-web/';
  const base = new URL(directory,import.meta.url);
  const wasm = await import(new URL('rumoca_bind_wasm.js',base).href);
  const compressed = await fetch(new URL('rumoca_bind_wasm_bg.wasm.gz',base));
  const module = compressed.ok
    ? new Response(compressed.body.pipeThrough(new DecompressionStream('gzip')),
        {headers:{'Content-Type':'application/wasm'}})
    : new URL('rumoca_bind_wasm_bg.wasm',base);
  await wasm.default({module_or_path:module});
  return wasm;
}
