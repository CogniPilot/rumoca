import {discover,mountTraining,openTraining} from './training.mjs';
import {discoverable, displayTags} from './gui-launcher.mjs';
import {installedCatalog} from './catalog-worlds.mjs';
import {browserWidgets as gui, browserChoices} from './gui-browser.mjs';
import {buildConfiguration,groupNames,typeOf} from './configure.mjs';
import {classUrl,mountDocumentation} from './reference-sources.mjs';

const $ = id => document.getElementById(id);
const dialog = document.querySelector('dialog');
const element = (tag,text='',className='') => Object.assign(document.createElement(tag),{textContent:text,className});
const address = new URL(location.href);
const inSim = address.searchParams.get('sim')==='1';
const training = document.body.hasAttribute('data-training-catalog');
const tabs = Object.values(gui).filter(w=>w.role==='tab'&&(!training||w.choiceSource==='Entities'));
const rows = Object.values(gui).sort((a,b)=>a.row-b.row);
const controls = {};
let items = [], tab, category='', config, tasks=[];
function thumbnail(item) {
  const thumb=element('span','','thumb');
  thumb.classList.toggle('landscape',item.kind==='Worlds');
  if (item.thumbnail) {
    const image=element('img');
    image.alt='';
    image.src=item.thumbnail;
    image.loading='lazy';
    thumb.append(image);
  } else thumb.append(element('code',item.key));
  return thumb;
}

// A 3D model is published only gzip-compressed, as x.glb.gz (build.mjs): its
// link fetches that and saves the unpacked x.glb. Opened any other way, it is
// the x.glb.gz.
function modelLink(a,name,url) {
  a.href = url + '.gz';
  a.addEventListener('click', async event => {
    event.preventDefault();
    const response = await fetch(a.href);
    if (!response.ok) { a.textContent = name + ' (not found)'; return; }
    const model = new Blob([await new Response(response.body.pipeThrough(new DecompressionStream('gzip'))).arrayBuffer()], {type:'model/gltf-binary'});
    const save = Object.assign(document.createElement('a'), {href:URL.createObjectURL(model), download:name});
    save.click();
    setTimeout(() => URL.revokeObjectURL(save.href), 60000);
  });
}

function disclosure(label, entries) {
  const section=element('details');
  const list=element('ul');
  const included=new Set();
  for(const [name,url] of entries) {
    if (!url || included.has(url)) continue;
    included.add(url);
    const a=element('a',name);
    if (url.endsWith('.glb')) modelLink(a,name,url);
    else a.href=url;
    const li=element('li');
    li.append(a);
    list.append(li);
  }
  section.append(element('summary',label),list);
  return section;
}

function resources(item) {
  const source=disclosure(gui.related.label,[
    [gui.repository.label,item.repository],
    [item.source?.split('/').pop(),item.source],
    ...item.variants.map(v=>[v.model,classUrl(v.model)]),
    ...[...item.components,...item.resources].sort((a,b)=>a.name.localeCompare(b.name)).map(r=>[r.name,r.url]),
  ]);
  const credits=disclosure(gui.modelCredits.label,[
    ...(item.notices??[]).map(n=>[n.name,n.url]),...(Array.isArray(item.credits)
      ?item.credits.map(row=>[row.text,row.url]):[[gui.modelCredits.label,item.credits]]),
    [gui.notices.label,gui.notices.href],[gui.license.label,gui.license.href],
  ]);
  return [source,credits];
}

function documentation(item) {
  const section=element('section','','wide reference model-documentation');
  const header=element('header');
  header.append(element('h3',gui.documentation.label));
  function link(label,id) {
    header.append(Object.assign(element('a',label),{href:classUrl(id),title:id}));
  }
  link(item.slot?gui.port.label:gui.docs.label,item.model);
  if (item.slot) link(gui.slot.label,item.slot);
  const article=element('article');
  const summary=element('p',item.description);
  section.append(header,summary,article);
  void mountDocumentation(article,item.model).then(()=>{summary.hidden=!article.hidden;});
  if (item.fields) {
    const table=element('table');
    const columns=table.createTHead().insertRow();
    for (const field of [gui.member,gui.signature,gui.fieldDescription]) columns.append(element('th',field.label));
    const body=table.createTBody();
    for (const {name,type,description} of item.fields) {
      const row=body.insertRow();
      row.insertCell().append(element('code',name));
      row.insertCell().append(element('code',type));
      row.insertCell().textContent=description??'';
    }
    section.append(table);
  }
  return section;
}

function details(item) {
  const body=$('details');
  const title=element('h2',item.name);
  title.id='detailTitle';
  const identity=element('div','','identity');
  identity.append(element('span',displayTags(item).join(' · ')||item.kind,'type'),title);
  body.replaceChildren(identity);
  if (item.thumbnail) body.append(thumbnail(item));
  config?.mount(body,item);
  if(!item.tags.includes('Geographic'))body.append(documentation(item));
  const footer=element('div','','related');
  footer.append(element('code',item.model),...resources(item));
  body.append(footer);
  dialog.showModal();
  dialog.scrollTop=0;
  void mountTraining(body,item);
}

function card(item) {
  const button=element('button','','card');
  button.dataset.model=item.id;
  button.setAttribute('aria-haspopup','dialog');
  const copy=element('span','','copy');
  const state=config?.capability(item);
  const line=element('span','','card-type');
  line.append(element('span',displayTags(item).join(' · ' )||item.kind,'type'));
  const offered=tasks.filter(t=>t.model===item.model);
  if(offered.length){
    const installed=offered.filter(t=>t.available).length;
    const tag=installed?installed+(installed===1?' task':' tasks'):'Setup needed';
    line.append(element('span',tag,installed?'capability active':'capability'));
  } else if (state) line.append(element('span',gui[state].label,'capability '+state));
  copy.append(line,element('strong',item.name));
  if (item.description && item.description!==item.name) copy.append(element('span',item.description,'description'));
  if (item.thumbnail) button.append(thumbnail(item));
  if (item.version) line.append(element('span','v'+item.version,'type'));
  button.append(copy);
  button.onclick=()=>details(item);
  return button;
}

function compare(a,b) {
  const sort=controls.sort.value;
  if (sort==='type') {
    const delta=typeOf(a).localeCompare(typeOf(b));
    if (delta) return delta;
  }
  if (sort==='recommended') {
    const priority = item => ({active:3,passive:2,preview:1}[config?.capability(item)]??0);
    const delta=priority(b)-priority(a);
    if (delta) return delta;
  }
  return a.name.localeCompare(b.name,undefined,{numeric:true});
}

function render() {
  const queries=controls.search.value.trim().toLowerCase().split(/\s+/);
  const tag=controls.tag.value;
  const filtered=items.filter(item=>{
    if(item.kind!==tab.choiceSource || (tag && !item.tags.includes(tag))) return false;
    if(category && typeOf(item)!==category) return false;
    if(controls.ready.checked && config?.capability(item)!=='active') return false;
    const text=[item.name,item.model,item.description,item.slot,typeOf(item),...displayTags(item),
      ...item.components.map(c=>c.name),...(item.fields??[]).map(f=>f.name)].join(' ').toLowerCase();
    return queries.every(query=>text.includes(query));
  }).sort(compare);
  $('cards').replaceChildren(...filtered.map(card));
  const count=filtered.length;
  $('count').textContent = count ? count+' '+(count===1?gui.count.label:gui.count.activeLabel) : gui.cards.activeLabel;
  for (const b of $('types').children) b.setAttribute('aria-pressed',String(b.value===category));
  controls.clearFilters.hidden=!(tag || category || queries[0] || controls.ready.checked);

  // Each visit has its own filters, even when two entries share a fragment.
  // Replace the current entry so Back never steps through individual keystrokes.
  const rumocaCatalog={tab:tab.id,search:controls.search.value,tag,category,
    sort:controls.sort.value,ready:controls.ready.checked};
  history.replaceState({...history.state,rumocaCatalog},'');
}

function filters() {
  const tools=$('tools');
  for (const w of rows.filter(w=>w.section!=='libraryNav' && w.section!=='sounds')) {
    const {id,role,label,activeLabel}=w;
    if (!['search','selector','toggle','button'].includes(role) || id==='closeDetails' || id==='clearEntity') continue;
    const parent=role==='button'?element('button',label):element('label',label);
    const control=role==='button'?parent:element(role==='selector'?'select':'input');
    controls[id]=control;
    control.id=id;
    if (role==='search') {
      control.type='search';
      control.placeholder=activeLabel;
    }
    if (role==='toggle') control.type='checkbox';
    if (role==='selector' && w.choiceSource!=='tags') {
      for (const c of browserChoices.filter(c=>c.owner===w.choiceSource)) control.add(new Option(c.label,c.value));
      control.value=w.initialValue;
    }
    if (role==='button') control.onclick=reset;
    else {
      control.oninput=render;
      if (role==='toggle') parent.prepend(control);
      else parent.append(control);
    }
    if (w.requiresService==='placement') parent.hidden=true;
    (w.row===gui.count.row ? document.querySelector('.results') : tools).append(parent);
  }
  const types=$('types');
  types.setAttribute('aria-label',gui.types.label);
  const categories=new Set(items.filter(item=>item.kind==='Entities').map(typeOf));
  for (const name of ['',...new Set(groupNames.values())]) {
    if(name&&!categories.has(name)) continue;
    const button=element('button',name||gui.types.activeLabel);
    button.value=name;
    button.onclick=()=>{category=name;render();};
    types.append(button);
  }
}
function reset() {
  category='';
  controls.search.value=controls.tag.value='';
  controls.ready.checked=false;
  render();
}

function selectTab() {
  if (dialog.open) dialog.close();
  tab=tabs.find(t=>location.hash==='#'+t.id)??tabs[0];
  for(const t of tabs) {
    const link=$('nav-'+t.id);
    if(t===tab) link.setAttribute('aria-current','page');
    else link.removeAttribute('aria-current');
  }
  $('heading').textContent=tab.label;
  $('types').hidden=tab.id!==gui.types.section;
  controls.ready.parentElement.hidden=!config||tab.requiresService==='reference';
  const tags=new Set(items.filter(i=>i.kind===tab.choiceSource).flatMap(displayTags));
  controls.tag.replaceChildren(new Option(gui.tag.activeLabel,''),...[...tags].sort().map(t=>new Option(t,t)));

  const saved=history.state?.rumocaCatalog;
  if (saved?.tab!==tab.id) return reset();
  // The available tags, types and placement service can change on reload.
  controls.search.value=saved.search;
  controls.tag.value=tags.has(saved.tag)?saved.tag:'';
  category=!$('types').hidden && [...$('types').children].some(b=>b.value===saved.category) ? saved.category : '';
  controls.ready.checked=!controls.ready.parentElement.hidden && saved.ready;
  if ([...controls.sort.options].some(o=>o.value===saved.sort)) controls.sort.value=saved.sort;
  render();
}

async function init() {
  if (inSim && address.searchParams.has('train')) return openTraining($('browser'));
  document.title=$('browserTitle').textContent=training?'Rumoca Lab · Training':inSim?gui.launch.label:gui.title.label+' · Rumoca';
  $('closeDetails').textContent=gui.closeDetails.label;
  $('closeDetails').setAttribute('aria-label',gui.details.activeLabel);
  $('browser').querySelector('section').setAttribute('aria-label',gui.cards.label);
  const response=await fetch('./catalog.json');
  if (!response.ok) throw Error('The catalog could not be loaded.');
  items=installedCatalog((await response.json()).filter(discoverable));
  if(training || inSim) tasks=await discover();
  const core=await fetch('./documentation/catalog.json');
  if (core.ok) items.push(...await core.json());
  filters();
  if (inSim) controls.sort.value='recommended';
  if(!training)try {
    const sim=await import('../sim/launch-catalog.mjs');
    config=buildConfiguration(sim,await sim.loadPlacements(items),address);
    config.shortcuts($('shortcuts'));
  } catch(error) {
    // A stand-alone library can serve documentation without the simulation host.
    if (inSim) $('shortcuts').textContent=error.message;
  }
  const model=address.searchParams.get('model');
  const selected=items.find(item=>item.id===model || item.model===model);
  const owner=selected && tabs.find(t=>t.choiceSource===selected.kind);
  // A model link sets the initial tab. A later tab visit keeps the query on reload.
  if (owner && !history.state?.rumocaCatalog) history.replaceState(history.state,'','#'+owner.id);
  selectTab();
  // Render before the browser restores the previous scroll position on Back or Forward.
  window.addEventListener('popstate',()=>{
    selectTab();
    window.scrollTo(0,0);
  });
  if (selected && (!owner || owner===tab)) details(selected);
}
init().catch(error=>{ ($('count')??$('training')).textContent=error.message;console.error(error); });
