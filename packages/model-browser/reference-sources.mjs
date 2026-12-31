const identifier = target => target?.parts.map(part => part.ident.text).join('.');
const nameOf = name => name?.name.map(token => token.text).join('.') || '';
const description = tokens => (tokens || []).map(token => token.text).join('');

function documentationValue(expression) {
  if (expression?.Terminal?.terminal_type === 'String') return expression.Terminal.token.text;
  const binary = expression?.Binary;
  if (binary && (binary.op === 'Add' || Object.hasOwn(binary.op ?? {}, 'Add'))) {
    return documentationValue(binary.lhs) + documentationValue(binary.rhs);
  }
  return expression?.Parenthesized ? documentationValue(expression.Parenthesized.inner) : '';
}

function documentation(annotations) {
  const fields = {};
  for (const annotation of annotations) {
    const doc = annotation.ClassModification ?? annotation.FunctionCall;
    if (identifier(doc?.target ?? doc?.comp) !== 'Documentation') continue;
    for (const field of doc.modifications ?? doc.args) {
      const modification = field.Modification ?? field.NamedArgument;
      const name = identifier(modification?.target) ?? modification?.name?.text;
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
        : component.variability?.Constant ? 'constant'
        : ['Record','Connector'].includes(definition.class_type) ? 'field' : null;
      if (!role) return [];
      return [{
        name: component.name, role,
        type: nameOf(component.type_name) + ((component.dimensions ?? component.shape_expr.length) ? '[]' : ''),
        description: description(component.description),
      }];
    });
    entries.set(id, {
      id, parent, kind: definition.class_type, partial: definition.partial,
      description: description(definition.description), ...documentation(definition.annotation),
      path, line: definition.location.start_line, endLine: definition.location.end_line, members,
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

// Keep each world or entity with its nested classes. Group reusable modules by package.
export function documentGroup(id) {
  const parts = id.split('.');
  return encodeURIComponent(parts.slice(0,['Worlds','Entities'].includes(parts[1]) ? 3 : 2).join('.'));
}

// A server may already declare the gzip encoding, and then the browser unpacks the file.
export async function fetchDocumentation(directory, name) {
  const response = await fetch(directory+'/'+name+'.json.gz');
  if (!response.ok) throw Error('Documentation file '+name+' is unavailable ('+response.status+').');
  if (response.headers.get('content-encoding') === 'gzip') return response.json();
  return new Response(response.body.pipeThrough(new DecompressionStream('gzip'))).json();
}

export async function documentationGroup(id, directory='documentation') {
  const entries = await fetchDocumentation(directory,documentGroup(id));
  return new Map(entries.map(entry => [entry.id,entry]));
}

export const classUrl = (id,version='main') => 'reference.html?' + new URLSearchParams({version,class:id});

const tags = new Set([
  'A','B','BLOCKQUOTE','BR','CAPTION','CODE','DD','DIV','DL','DT','EM','FIGURE','FIGCAPTION',
  'H1','H2','H3','H4','H5','H6','HR','I','IMG','KBD','LI','OL','P','PRE','SAMP','SMALL','SPAN',
  'STRONG','SUB','SUP','TABLE','TBODY','TD','TFOOT','TH','THEAD','TR','UL','VAR',
]);
const discard = new Set(['STYLE','SCRIPT','IFRAME','OBJECT','TEMPLATE','TITLE','NOSCRIPT']);

function documentationUrl(value, {classes,version,resource,resources}, image=false) {
  if (!value) return;
  if (value.startsWith('modelica://')) {
    const [id, anchor] = value.slice('modelica://'.length).split('#', 2);
    if (!image && !id.includes('/') && (classes ? sourceFor(classes,id) : /^[\w.]+$/.test(id))) {
      return classUrl(id,version) + (anchor ? '#' + encodeURIComponent(anchor) : '');
    }
    const [owner,...parts] = id.split('/');
    if (parts.length && parts.every(part => /^[\w.-]+$/.test(part) && part !== '..' && part !== '.')) {
      const published = resources?.find(([uri]) => uri === value)?.[1];
      if (published?.startsWith('models/')) return published;
      const path = classes?.get(owner)?.path;
      if (path?.endsWith('/package.mo')) return resource?.(path.slice(0,-'package.mo'.length)+parts.join('/'));
    }
  } else if (!image && /^(https?:\/\/|mailto:|#)/i.test(value)) {
    return value;
  }
}

// Parse inertly, then create only known HTML elements. Never adopt source nodes,
// event handlers, styles, foreign namespaces, or arbitrary named DOM properties.
export function safeDocumentation(html, options={}) {
  const template = document.createElement('template');
  template.innerHTML = html;
  const content = document.createDocumentFragment();
  function copy(nodes, destination) {
    for (const node of nodes) {
      if (node.nodeType === Node.TEXT_NODE) {
        destination.append(document.createTextNode(node.textContent));
        continue;
      }
      if (node.namespaceURI !== 'http://www.w3.org/1999/xhtml' || discard.has(node.tagName)) continue;
      if (!tags.has(node.tagName)) {
        copy(node.childNodes,destination);
        continue;
      }
      const child = document.createElement(node.localName);
      if (node.id) child.id = 'doc-'+node.id;
      if (node.tagName === 'A') {
        const href = documentationUrl(node.getAttribute('href'),options);
        if (href) child.href = href.startsWith('#') ? '#doc-'+href.slice(1) : href;
      } else if (node.tagName === 'IMG') {
        const src = documentationUrl(node.getAttribute('src'),options,true);
        if (src) child.src = src;
        child.alt = node.getAttribute('alt') ?? '';
        child.loading = 'lazy';
      }
      destination.append(child);
      copy(node.childNodes,child);
    }
  }
  copy(template.content.childNodes,content);
  return content;
}

// Many entry models leave the documentation on their containing package.
export function documentedClass(entries,entry) {
  const parent = entries.get(entry.parent);
  return !entry.info && parent?.kind === 'Package' && parent.info && parent.path !== entry.path ? parent : entry;
}

export async function mountDocumentation(container, model) {
  container.hidden = true;
  container.classList.add('documentation');
  container.dataset.model = model;
  try {
    const entries = await documentationGroup(model);
    if (container.dataset.model !== model) return;
    const entry = entries.get(model);
    if (!entry) return;
    const doc = documentedClass(entries,entry);
    if (!doc.info && !entry.description) return;
    container.replaceChildren(doc.info ? safeDocumentation(doc.info,doc) : document.createTextNode(entry.description));
    container.hidden = false;
  } catch {
    // A catalog served without its reference still exposes the model's short description.
  }
}
