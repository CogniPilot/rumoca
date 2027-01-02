import {classUrl, describeAst, documentationGroup, documentedClass, fetchDocumentation, parseSource, safeDocumentation, sourceFor, sourceIndex} from './reference-sources.mjs';

const $ = id => document.getElementById(id);
const elt = (tag,text) => Object.assign(document.createElement(tag), {textContent: text ?? ''});
const query = new URLSearchParams(location.search);
const selectedVersion = query.get('version') || 'main';
const sourceRoot = 'https://github.com/CogniPilot/rumoca/blob/';
const rawRoot = 'https://raw.githubusercontent.com/CogniPilot/rumoca/';
function sourceUrl(base,path) {
  const root = local || (directory && base === rawRoot) ? './ref/' : base;
  return root + revision + '/' + path.split('/').map(encodeURIComponent).join('/');
}
let classes, revision, children, local, directory;

function classLink(id, label = id) {
  const link = elt('a',label);
  link.href = classUrl(id,selectedVersion);
  return link;
}

async function readSource(path) {
  const response = await fetch(sourceUrl(rawRoot,path));
  if (!response.ok) throw Error('The Modelica source file could not be loaded.');
  return response.text();
}

function sourceDisclosure({path,line,endLine}, text) {
  const details = $('class-source');
  $('source-file').href = sourceUrl(sourceRoot,path) + (local ? '' : '#L' + line);
  details.hidden = false;
  details.addEventListener('toggle',async () => {
    if (!details.open || text === null) return;
    const code = $('source-text');
    code.textContent = 'Loading source…';
    try {
      text ??= readSource(path);
      const source = await text;
      code.textContent = source.split('\n').slice(line-1,endLine).join('\n');
      text = null;
    } catch (error) {
      text = undefined;
      code.textContent = error.message;
    }
  });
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

function showClass(entry, text) {
  const { id, partial, kind, description, revisions, members } = entry;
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
  $('class-path').hidden = lineage.length < 2;
  $('class-path').replaceChildren(breadcrumbs);
  for (const link of $('doc-packages').children) {
    if (link.textContent === lineage[0].id) link.setAttribute('aria-current', 'true');
  }
  $('class-kind').textContent = (partial ? 'Partial ' : '') + kind.toLowerCase();
  $('class-name').textContent = id.split('.').at(-1);
  $('class-description').textContent = description;
  sourceDisclosure(entry,text);
  const doc = documentedClass(classes,entry);
  const options = {classes,version:selectedVersion,resources:doc.resources};
  if (doc !== entry) {
    const heading = elt('h2','About ');
    heading.append(classLink(doc.id,doc.id.split('.').at(-1)));
    $('class-documentation').append(heading);
  }
  if (!directory) options.resource = path => sourceUrl(rawRoot,path);
  if (doc.info) $('class-documentation').append(safeDocumentation(doc.info,options));
  if (revisions) $('class-documentation').append(elt('h2','Revisions'),safeDocumentation(revisions,options));
  sectionTable($('class-members'),'Declared interface',['Name','Role','Type','Description'],
    members.map(member => [elt('code',member.name),member.role,member.type,member.description]));
  sectionTable($('class-children'),'Classes',['Name','Kind','Description'],
    (children.get(id) ?? []).map(child => [classLink(child.id,child.id.split('.').at(-1)),
      child.kind.toLowerCase(),child.description]));
  $('reference-status').textContent = '';
  if (location.hash) {
    const id = decodeURIComponent(location.hash.slice(1));
    document.getElementById(id.startsWith('doc-') ? id : 'doc-'+id)?.scrollIntoView();
  }
}

const matchLimit = 30;

function showMatches() {
  const query = $('class-search').value.trim().toLowerCase();
  const matches = $('class-matches');
  matches.replaceChildren();
  matches.hidden = !query || !classes || $('doc-version').value !== selectedVersion;
  if (matches.hidden) return;

  // Keep index order within each rank, even when an exact path follows many descendants.
  const paths = [], names = [], partial = [];
  let total = 0;
  for (const entry of classes.values()) {
    const id = entry.id.toLowerCase();
    if (!id.includes(query) && !entry.description.toLowerCase().includes(query)) continue;
    const group = id === query ? paths : id.slice(id.lastIndexOf('.')+1) === query ? names : partial;
    if (group.length < matchLimit) group.push(entry.id);
    total++;
  }
  const ranked = [...paths,...names,...partial];
  for (const [index,id] of ranked.slice(0,matchLimit).entries()) {
    const item = elt('li');
    const link = classLink(id);
    if (index < paths.length + names.length) link.className = 'exact';
    item.append(link);
    matches.append(item);
  }
  if (!total) matches.append(elt('li','No matches in this version. Try a shorter class name.'));
  if (total > matchLimit) matches.append(elt('li','Showing '+matchLimit+' of '+total+' matches'));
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
  select.replaceChildren(...versions.map(({name,local}) => new Option(local?'Local preview':name,name)));
  select.disabled = false;
  select.addEventListener('change',() => {
    showMatches();
    location.href = classUrl(query.get('class') || 'Rumoca',select.value);
  });
  const selected = versions.find(({name}) => name === selectedVersion);
  if (!selected) throw Error('Version '+selectedVersion+' has no Modelica source index.');
  select.value = selected.name;
  window.addEventListener('pageshow',event => {
    if (!event.persisted) return;
    select.value = selectedVersion;
    showMatches();
  });
  return selected;
}

async function loadClass(id) {
  const source = sourceFor(classes,id);
  if (!source || directory && source.id !== id) throw Error('Class '+id+' is unavailable in '+selectedVersion+'.');
  let text;
  if (directory) {
    const entries = await documentationGroup(id,directory);
    for (const [name,entry] of entries) if (classes.has(name)) classes.set(name,entry);
  } else {
    // Historical tags expose only a Git file list. Parse the selected file in the browser.
    text = await readSource(source.path);
    const ast = await parseSource(text,source.path);
    for (const [name,entry] of describeAst(ast,source.path)) classes.set(name,entry);
  }
  if (!directory) showMatches();
  indexChildren();
  const entry = classes.get(id);
  if (!entry?.line) throw Error('Class '+id+' is unavailable in '+selectedVersion+'.');
  showClass(entry,text);
}

try {
  ({revision,local,documentation:directory} = selectVersion(await fetchJson('versions.json')));
  const paths = await fetchJson('ref/'+revision+'.json');
  if (directory) {
    // The base deployment may omit optional packs from its published source list.
    const published = new Set(paths);
    const index = await fetchDocumentation(directory,'index');
    classes = new Map(index.filter(entry => published.has(entry.path)).map(entry => [entry.id,entry]));
  } else classes = sourceIndex(paths);
  showMatches();
  $('doc-packages').append(...[...classes.values()].filter(entry => !entry.parent)
    .map(entry => classLink(entry.id)));
  await loadClass(query.get('class') || 'Rumoca');
} catch (error) {
  $('reference-status').textContent = error.message || String(error);
}
