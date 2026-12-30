import {browserWidgets} from './gui-browser.mjs';
import {save, stored, themeControl} from './browser-theme.mjs';

const paths = {
  collapseNav:'M4 3h16v18H4z M10 3v18 M14 9l3 3-3 3',
  entities:'m12 2 9 5v10l-9 5-9-5V7z M3 7l9 5 9-5 M12 12v10',
  worlds:'M22 12a10 10 0 1 1-20 0 10 10 0 1 1 20 0 M2 12h20 M12 2c-5 5-5 15 0 20 5-5 5-15 0-20Z',
  systems:'M3 5h4m4 0h10M3 12h10m4 0h4M3 19h6m4 0h8M7 3h4v4H7zm6 7h4v4h-4zm-4 7h4v4H9z',
  components:'M12 2l4 4-4 4-4-4z M6 8l4 4-4 4-4-4z M18 8l4 4-4 4-4-4z M12 14l4 4-4 4-4-4z',
  docs:'M12 6Q8 3 2 4v15q6-1 10 2 4-3 10-2V4q-6-1-10 2v15',
  sounds:'M4 10v4m4-8v12m4-15v18m4-14v10m4-8v6',
  launch:'M6 3l15 9-15 9z',
};
const element = (tag, label='') => Object.assign(document.createElement(tag),{textContent:label});
function icon(id) {
  const ns='http://www.w3.org/2000/svg';
  const svg=document.createElementNS(ns,'svg'), path=document.createElementNS(ns,'path');
  svg.setAttribute('viewBox','0 0 24 24');
  svg.setAttribute('aria-hidden','true');
  path.setAttribute('d',paths[id]);
  svg.append(path);
  return svg;
}

export function mountSidebar(root, definition, widgets, active) {
  const {id,preference,edge,label} = definition;
  const members = Object.values(widgets).filter(w=>w.section===id).sort((a,b)=>a.row-b.row);
  root.dataset.edge=edge;
  const simulation = new URLSearchParams(location.search).get('sim')==='1';
  const training = simulation && new URLSearchParams(location.search).has('train');
  const name = simulation ? widgets.launch.label : 'Rumoca';
  const brand = element('a');
  brand.href=simulation?'./?sim=1':'./';
  brand.className=simulation?'brand lab':'brand';
  brand.setAttribute('aria-label',name);
  const mark=element('img');
  mark.src='rumoca.svg';
  mark.alt='';
  brand.append(mark,element('span',name));
  const nav=element('nav'), resources=element('div'), header=element('div');
  nav.id=id;
  nav.setAttribute('aria-label',label);
  header.className='sidebar-brand';
  resources.className='library-links';
  header.append(brand);
  const narrow=matchMedia('(max-width: 760px)');
  let collapsed=stored(preference,'open')==='closed';
  let mobileOpen=false;
  const toggle=members.find(w=>w.role==='toggle');
  const button=element('button');
  button.type='button';
  button.append(icon(toggle.id));
  button.setAttribute('aria-controls',id);
  function layout() {
    const expanded=narrow.matches?mobileOpen:!collapsed;
    button.title=expanded?toggle.label:toggle.activeLabel;
    button.setAttribute('aria-label',button.title);
    button.setAttribute('aria-expanded',String(expanded));
    document.body.classList.toggle('sidebar-small',!expanded);
  }
  button.onclick=()=>{
    if(narrow.matches)mobileOpen=!mobileOpen;
    else { collapsed=!collapsed; save(preference,collapsed?'closed':'open'); }
    layout();
  };
  header.append(button);
  narrow.addEventListener('change',layout);
  layout();
  for(const w of members) {
    if(w.role==='selector'){root.append(themeControl(w));continue;}
    if(w.role==='toggle')continue;
    if(document.body.hasAttribute('data-training-catalog')&&
       (w.role==='tab'&&w.choiceSource!=='Entities'||w.id==='sounds'||w.id==='launch'))continue;
    const link=element('a');
    const tab=active==='catalog' && w.role==='tab';
    // Catalog fragments select views. They must not scroll to a sticky sidebar link.
    link.id=tab?'nav-'+w.id:w.id;
    link.href=tab?(training?'./?sim=1':'')+'#'+w.id:w.href??'';
    if (simulation && (w.role==='link' || w.role==='tab') && w.id!=='launch' && !tab) {
      const destination = new URL(link.href);
      destination.searchParams.set('sim','1');
      link.href=destination.href;
    }
    if(w.id===active)link.setAttribute('aria-current','page');
    if(w.role==='tab'||w.role==='link'){
      link.setAttribute('aria-label',w.label);
      link.title=w.label;
      link.append(icon(w.id),element('span',w.label));
      nav.append(link);
    }else{
      link.hidden=w.role==='download';
      link.textContent=w.label;
      resources.append(link);
    }
  }
  nav.onclick=()=>{mobileOpen=false;layout();};
  root.prepend(header,nav);
  root.append(resources);
  return resources;
}

const sidebar=document.querySelector('[data-sidebar]');
if(sidebar){
  const widgets=browserWidgets;
  const resources=mountSidebar(sidebar,widgets.libraryNav,widgets,sidebar.dataset.sidebar);
  fetch('./release.json').then(r=>r.json()).then(release=>{
    for (const [id,url] of [['download',release.archive],['standard',release.standardArchive]]) {
      const link=resources.querySelector('#'+id);
      if (!url||!link) continue;
      link.href=url;
      if (id==='download') link.textContent=widgets[id].label+' '+release.version;
      link.hidden=false;
    }
  }).catch(()=>{ /* Offline previews may omit optional release downloads. */ });
}
