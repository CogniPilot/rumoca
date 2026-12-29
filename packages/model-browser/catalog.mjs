import {mountTraining} from './training.mjs';
const $ = id => document.getElementById(id);
const dialog = document.querySelector('dialog');
const element = (tag,text,cls) => Object.assign(document.createElement(tag),{textContent:text || '',className:cls || ''});
let items = [], kind;
const kinds = ['Entities','Worlds','Systems'];
function appendTitle(parent,item,tag) {
  if(item.tags.length)parent.append(element('span',item.tags.join(' · '),'type'));
  parent.append(element(tag,item.name));
  if(item.description && item.description!==item.name)parent.append(element('p',item.description));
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
function details(item) {
  const body = $('details');
  body.replaceChildren();
  appendTitle(body,item,'h2');
  body.append(element('code',item.model));
  const links = element('ul');
  const credits = item.credits ? [['Scene sources and licenses',item.credits]] : [];
  const reference = model => 'reference.html?class='+encodeURIComponent(model);
  for (const [label,url] of [['Modelica documentation',reference(item.model)],['Browse source',item.repository],['View '+item.source.split('/').pop(),item.source],...item.variants.map(v=>[v.model,reference(v.model)]),...item.components.map(c=>[c.name,c.url]),...item.resources.map(r=>[r.name,r.url]),...credits]) {
    const a = element('a',label);
    if (url.endsWith('.glb')) modelLink(a,label,url); else a.href = url;
    const li = element('li'); li.append(a); links.append(li);
  }
  body.append(links); dialog.showModal();
  void mountTraining(body,item);
}
function render(){
  const search = $('search').value.trim().toLowerCase();
  const tag = $('tag').value;
  const filtered = items.filter(i=>i.kind===kind && (!tag || i.tags.includes(tag)) &&
    [i.name,i.model,i.description,...i.tags,...i.components.map(c=>c.name)].some(s=>s.toLowerCase().includes(search)));
  $('cards').replaceChildren();
  $('count').textContent = filtered.length ? filtered.length + (filtered.length===1?' model':' models') : 'No matching models.';
  for(const i of filtered){
    const button = element('button','','card'), thumb = element('span','','thumb'), copy = element('span','','copy');
    if(i.thumbnail){const image=element('img');image.src=i.thumbnail;image.alt='';image.loading='lazy';thumb.append(image);}
    else thumb.append(element('code',i.model.split('.').slice(-2).join('.')));
    appendTitle(copy,i,'strong');
    button.append(thumb,copy);button.addEventListener('click',()=>details(i));$('cards').append(button);
  }
}
function tab(){
  kind = kinds.find(name=>location.hash==='#'+name.toLowerCase()) ?? 'Entities';
  for(const name of kinds){const a=$(name.toLowerCase());if(kind===name)a.setAttribute('aria-current','page');else a.removeAttribute('aria-current');}
  $('heading').textContent=kind;
  const tags = new Set(items.filter(i=>i.kind===kind).flatMap(i=>i.tags));
  $('tag').replaceChildren(new Option('All tags',''),...Array.from(tags).sort().map(tag=>new Option(tag,tag)));
  render();
}
try {
  const response = await fetch('./catalog.json');
  if(!response.ok) throw Error(response.status);
  items=await response.json();tab();
  const release=await (await fetch("./release.json")).json();
  $("download").href=release.archive;$("download").textContent='Download library '+release.version;$("download").hidden=false;
  $("download-standard").href=release.standardArchive;$("download-standard").hidden=false;
  $('search').addEventListener('input',render);$('tag').addEventListener('change',render);window.addEventListener('hashchange',tab);
}catch{ $('count').textContent='The catalog could not be loaded. Reload the page to try again.'; }
