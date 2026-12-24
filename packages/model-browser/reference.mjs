import {describeAst, parseSource, sourceFor, sourceIndex} from './reference-sources.mjs';

const $ = id => document.getElementById(id);
const elt = (tag,text) => Object.assign(document.createElement(tag), {textContent: text ?? ''});
const query = new URLSearchParams(location.search);
const selectedVersion = query.get('version') || 'main';
const classUrl = (id,version = selectedVersion) => 'reference.html?' + new URLSearchParams({version,class:id});
const sourceRoot = 'https://github.com/CogniPilot/rumoca/blob/';
const rawRoot = 'https://raw.githubusercontent.com/CogniPilot/rumoca/';
const sourceUrl = (base,path) => base + revision + '/' + path.split('/').map(encodeURIComponent).join('/');
const tags = new Set([
  'A','B','BLOCKQUOTE','BR','CAPTION','CODE','DD','DIV','DL','DT','EM',
  'H1','H2','H3','H4','H5','H6','HR','I','IMG','LI','OL','P','PRE','SPAN',
  'STRONG','SUB','SUP','TABLE','TBODY','TD','TH','THEAD','TR','UL',
]);
const discard = new Set(['STYLE','SCRIPT','IFRAME','OBJECT','SVG','TEMPLATE']);
let classes, revision, children;

function classLink(id, label = id) {
  const link = elt('a',label);
  link.href = classUrl(id);
  return link;
}

function documentationUrl(value) {
  if (value?.startsWith('modelica://')) {
    const target = value.slice('modelica://'.length);
    const [id, anchor] = target.split('#', 2);
    if (!id.includes('/') && sourceFor(classes,id)) return classUrl(id) + (anchor ? '#' + encodeURIComponent(anchor) : '');
    if (/^\w+\/(?:[\w.-]+\/)*[\w.-]+$/.test(id) && !id.split('/').some(part => part === '..' || part === '.')) {
      const slash = id.indexOf('/');
      const packageClass = classes.get(id.slice(0,slash));
      if (packageClass?.path.endsWith('/package.mo')) {
        return sourceUrl(rawRoot,packageClass.path.replace(/package\.mo$/,'') + id.slice(slash+1));
      }
    }
    return null;
  }
  if (/^(https?:\/\/|mailto:|#)/i.test(value ?? '')) return value;
  return null;
}

function safeDocumentation(html) {
  const template = elt('template');
  template.innerHTML = html;
  function copy(nodes, destination) {
    for (const node of nodes) {
      if (node.nodeType === Node.TEXT_NODE) {
        destination.append(document.createTextNode(node.textContent));
      } else if (node.nodeType === Node.ELEMENT_NODE && !discard.has(node.tagName)) {
        const child = tags.has(node.tagName) ? elt(node.localName) : destination;
        if (child !== destination) {
          if (node.id) child.id = node.id;
          if (node.tagName === 'A') {
            const href = documentationUrl(node.getAttribute('href'));
            if (href) child.href = href;
          }
          if (node.tagName === 'IMG') {
            const src = documentationUrl(node.getAttribute('src'));
            if (src) child.src = src;
            child.alt = node.getAttribute('alt') ?? '';
            child.loading = 'lazy';
          }
          destination.append(child);
        }
        copy(node.childNodes,child);
      }
    }
  }
  const content = document.createDocumentFragment();
  copy(template.content.childNodes,content);
  return content;
}

function sectionTable(container, heading, labels, rows) {
  if (!rows.length) return;
  const table = elt('table');
  const header = table.createTHead().insertRow();
  for (const label of labels) {
    const cell = elt('th',label);
    cell.scope = 'col';
    header.append(cell);
  }
  const body = table.createTBody();
  for (const row of rows) {
    const tr = body.insertRow();
    for (const value of row) tr.insertCell().append(value ?? '');
  }
  container.append(elt('h2',heading),table);
}

function showClass(entry) {
  const { id, partial, kind, description, path, line, info, revisions, members } = entry;
  document.title = id + ' · Rumoca Library Reference';
  const lineage = [];
  for (let current = entry; current; current = classes.get(current.parent)) lineage.unshift(current);
  const breadcrumbs = elt('ol');
  for (const part of lineage) {
    const item = elt('li');
    item.append(part === entry ? part.id.split('.').at(-1) : classLink(part.id,part.id.split('.').at(-1)));
    if (part === entry) item.setAttribute('aria-current','page');
    breadcrumbs.append(item);
  }
  $('class-path').replaceChildren(breadcrumbs);
  $('class-kind').textContent = (partial ? 'Partial ' : '') + kind.toLowerCase();
  $('class-name').textContent = id.split('.').at(-1);
  $('class-description').textContent = description;
  $('class-source').href = sourceUrl(sourceRoot,path) + '#L' + line;
  $('class-source').hidden = false;
  if (info) $('class-documentation').append(safeDocumentation(info));
  if (revisions) $('class-documentation').append(elt('h2','Revisions'),safeDocumentation(revisions));
  sectionTable($('class-members'),'Interface',['Name','Role','Type','Description'],
    members.map(member => [elt('code',member.name),member.role,member.type,member.description]));
  sectionTable($('class-children'),'Classes',['Name','Kind','Description'],
    (children.get(id) ?? []).map(child => [classLink(child.id,child.id.split('.').at(-1)),
      child.kind.toLowerCase(),child.description]));
  $('reference-status').textContent = '';
  if (location.hash) document.getElementById(decodeURIComponent(location.hash.slice(1)))?.scrollIntoView();
}

function showMatches() {
  const query = $('class-search').value.trim().toLowerCase();
  const matches = $('class-matches');
  matches.replaceChildren();
  matches.hidden = !query;
  if (!query) return;
  const result = Array.from(classes.values())
    .filter(entry => entry.id.toLowerCase().includes(query) || entry.description.toLowerCase().includes(query))
    .sort((a,b) => Number(b.id.split('.').at(-1).toLowerCase() === query) -
      Number(a.id.split('.').at(-1).toLowerCase() === query));
  for (const entry of result.slice(0,30)) {
    const item = elt('li');
    item.append(classLink(entry.id));
    matches.append(item);
  }
  if (!result.length) matches.append(elt('li','No matching classes'));
  if (result.length > 30) matches.append(elt('li','Showing 30 of ' + result.length + ' matches'));
}

$('class-search').addEventListener('input',showMatches);
document.querySelector('.reference-search').addEventListener('submit',event => {
  event.preventDefault();
  const match = $('class-matches').querySelector('a');
  if (match) location.href = match.href;
});

async function fetchJson(path) {
  const response = await fetch(path);
  if (!response.ok) throw Error(response.status);
  return response.json();
}

function indexChildren() {
  children = new Map();
  for (const entry of classes.values()) {
    if (!children.has(entry.parent)) children.set(entry.parent,[]);
    children.get(entry.parent).push(entry);
  }
}

function selectVersion(versions) {
  const select = $('doc-version');
  select.replaceChildren(...versions.map(({name}) => new Option(name,name)));
  select.disabled = false;
  select.addEventListener('change',() => {
    location.href = classUrl(query.get('class') || 'Rumoca',select.value);
  });
  const selected = versions.find(({name}) => name === selectedVersion);
  if (!selected) throw Error('Version '+selectedVersion+' has no Modelica source index.');
  select.value = selected.name;
  return selected;
}

async function loadClass(id) {
  const source = sourceFor(classes,id);
  if (!source) throw Error('Class '+id+' is unavailable in '+selectedVersion+'.');
  $('class-source').href = sourceUrl(sourceRoot,source.path);
  $('class-source').hidden = false;
  const response = await fetch(sourceUrl(rawRoot,source.path));
  if (!response.ok) throw Error('The source file for '+id+' could not be loaded.');
  const ast = await parseSource(await response.text(),source.path);
  for (const [name,entry] of describeAst(ast,source.path)) classes.set(name,entry);
  indexChildren();
  const entry = classes.get(id);
  if (!entry?.line) throw Error('Class '+id+' is unavailable in '+selectedVersion+'.');
  showClass(entry);
}

try {
  ({revision} = selectVersion(await fetchJson('versions.json')));
  classes = sourceIndex(await fetchJson('ref/'+revision+'.json'));
  $('doc-packages').append(...[...classes.values()].filter(entry => !entry.parent)
    .map(entry => classLink(entry.id)));
  await loadClass(query.get('class') || 'Rumoca');
} catch (error) {
  $('reference-status').textContent = error.message || String(error);
}
