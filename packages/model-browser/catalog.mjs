const $ = id => document.getElementById(id);
const dialog = document.querySelector('dialog');
const element = (tag,text,cls) => Object.assign(document.createElement(tag),{textContent:text || '',className:cls || ''});
let items = [], kind;
function appendTitle(parent,item,tag) {
  if(item.category!==item.name)parent.append(element('span',item.category,'type'));
  parent.append(element(tag,item.name));
  if(item.description && item.description!==item.name)parent.append(element('p',item.description));
}
function details(item) {
  const body = $('details');
  body.replaceChildren();
  appendTitle(body,item,'h2');
  body.append(element('code',item.model));
  const links = element('ul');
  const credits = item.credits ? [['Scene sources and licenses',item.credits]] : [];
  for (const [label,url] of [['Browse package source',item.repository],['View '+item.source.split('/').pop(),item.source],...item.variants.map(v=>[v.model,v.url]),...item.components.map(c=>[c.name,c.url]),...item.resources.map(r=>[r.name,r.url]),...credits]) {
    const a = element('a',label); a.href = url;
    const li = element('li'); li.append(a); links.append(li);
  }
  body.append(links); dialog.showModal();
}
function render(){
  const search = $('search').value.trim().toLowerCase();
  const filtered = items.filter(i=>i.kind===kind && (!$('category').value || i.category===$('category').value) &&
    [i.name,i.model,i.description,...i.components.map(c=>c.name)].some(s=>s.toLowerCase().includes(search)));
  $('cards').replaceChildren();
  $('count').textContent = filtered.length ? filtered.length + (filtered.length===1?' model':' models') : 'No matching models. Try another search or category.';
  for(const i of filtered){
    const button = element('button','','card'), thumb = element('span','','thumb'), copy = element('span','','copy');
    if(i.thumbnail){const image=element('img');image.src=i.thumbnail;image.alt='';image.loading='lazy';thumb.append(image);}
    else thumb.append(element('code',i.model.split('.').slice(-2).join('.')));
    appendTitle(copy,i,'strong');
    button.append(thumb,copy);button.addEventListener('click',()=>details(i));$('cards').append(button);
  }
}
function tab(){
  kind = location.hash==='#worlds' ? 'Worlds' : 'Entities';
  for(const name of ['Entities','Worlds']){const a=$(name.toLowerCase());if(kind===name)a.setAttribute('aria-current','page');else a.removeAttribute('aria-current');}
  $('heading').textContent=kind;
  $('category').replaceChildren(new Option('All categories',''),...Array.from(new Set(items.filter(i=>i.kind===kind).map(i=>i.category))).sort().map(c=>new Option(c,c)));
  render();
}
try {
  const response = await fetch('./catalog.json');
  if(!response.ok) throw Error(response.status);
  items=await response.json();tab();
  const release=await (await fetch("./release.json")).json();
  $("download").href=release.archive;$("download").textContent='Download library '+release.version;$("download").hidden=false;
  $("download-standard").href=release.standardArchive;$("download-standard").hidden=false;
  $('search').addEventListener('input',render);$('category').addEventListener('change',render);window.addEventListener('hashchange',tab);
}catch{ $('count').textContent='The catalog could not be loaded. Reload the page to try again.'; }
