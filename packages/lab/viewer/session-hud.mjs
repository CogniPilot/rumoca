import {launcher} from './gui-launcher.mjs';
import {pilotFor,pilotLaunch} from './catalog-placements.mjs';
import {addFormation,moveMatch} from './match-setup.mjs';
import {sessionRadio} from './session-radio.mjs';
import widgets, {ChoiceAdvance, DrawerInset, EffectsLevel, inspectionLayers, layout, legend, pilotViews, Relaunch, serviceAvailable, themes} from './gui-actions.mjs';
import {localTimeline} from './world-hud.mjs';
import {acceptsSceneKey} from './presentation-system.mjs';
import {drawerTransition, inspectionMode, preferences, section} from './session-controls.mjs';
import {instruments,liveHeading} from './session-instruments.mjs';

const byId = id => document.getElementById(id);
const entries = Object.entries(widgets);
const mirrors = entries.filter(([,w]) => w.mirrors);
const drawerKeys = new Map(entries.filter(([,w]) => w.drawerKey).map(([,w]) => [w.key,w.drawerKey]));
const keyName = key => key?.replace(/^Key/,'') ?? '';

function element(tag, name, text = '') {
  const node = document.createElement(tag);
  node.className = name;
  node.textContent = text;
  return node;
}

// Preserve host options such as the renderer and room while replacing the local controls.
export function relaunchURL(base,{spawn,pilot,view,law,sameEntity,match},tier,availableAt) {
  const {formation,carryTier}=Relaunch({sameEntity:+sameEntity,inFormation:+!!match,
    seatAvailable:+!!match?.match.spawn.includes(spawn),overrideSelected:+(tier!==widgets.fidelity.initialValue),
    tierAvailable:+!!availableAt?.(spawn,tier)});
  const url=formation?moveMatch(match,spawn,base):new URL(base);
  const params=url.searchParams;
  if(!formation){
    for(const key of ['pilot','controller','armed','seats'])params.delete(key);
    params.set('spawn',spawn);
    if(pilot){
      params.set('entity',pilot.model);
      if(view.camera)params.set('camera',view.camera);
      else params.delete('camera');
      if(view.automated){
        params.set('pilot',pilot.id);
        if(law!==undefined)params.set('controller',law);
      }
    }
  }
  if(carryTier)params.set('fidelity',tier);
  else params.delete('fidelity');
  return url;
}

function tabIcon(node, id) {
  const ns = 'http://www.w3.org/2000/svg';
  const svg = document.createElementNS(ns,'svg'), path = document.createElementNS(ns,'path');
  svg.setAttribute('viewBox','0 0 24 24');
  svg.setAttribute('aria-hidden','true');
  path.setAttribute('d',widgets[id].iconPath);
  path.setAttribute('fill','none');
  path.setAttribute('stroke','currentColor');
  path.setAttribute('stroke-width','1.8');
  path.setAttribute('stroke-linecap','round');
  path.setAttribute('stroke-linejoin','round');
  svg.append(path);
  node.title ||= node.textContent;
  node.replaceChildren(svg,element('span','',node.textContent));
}

function choice(id, widget, select, signal) {
  const row = element('label','session-choice',widget.label);
  const menu = element('select','');
  menu.dataset.action = id;
  for (const option of widget.choices ?? []) {
    const item = new Option(option.label,option.value);
    if (option.requiresLayer) item.dataset.layer = option.requiresLayer;
    menu.add(item);
  }
  row.append(menu);
  menu.addEventListener('change',() => select(id,menu.value),{signal});
  return row;
}

function keyGuide(panel) {
  panel.replaceChildren();
  for (const [id,w] of entries) {
    if (!w.key) continue;
    const row = element('div','session-key',w.label);
    row.append(element('kbd','',keyName(w.key)));
    row.dataset.binding = id;
    panel.append(row);
  }
}

export function sessionHud({canvas, signal, camera, gl, redraw, placement, environment, runtime}) {
  const main = document.querySelector('main');
  for (const [name,value] of Object.entries(layout)) main.style.setProperty('--'+name, value/16+'rem');
  const header = document.querySelector('.heading'), dock = document.querySelector('.camera');
  const renderer = byId('sceneRenderer'), reset = byId('resetView');
  const initial = renderer.value;
  let storage;
  try { storage = window.localStorage; } catch {}
  const services = new Set();
  if (document.body.hasAttribute('data-speech') && globalThis.crypto?.subtle) services.add('liveSpeech');
  const prefs = preferences(storage,new URL(location.href).searchParams,services);
  let speech;
  function notifySelection(id) {
    if (widgets[id].notify === 'speech') speech?.select(id,prefs.value(id));
  }
  const panels = new Map(), actions = new Map(), pinButtons = new Map();
  if (camera.cycle && camera.reset) services.add('camera');
  if (placement.entity) services.add('pose');
  if (placement.world.spawnPoints?.length) services.add('map');
  if (environment.water) services.add('water');
  if (environment.mountWeather) {
    services.add('weather');
    services.add('forecast');
  }
  if (placement.ocean) services.add('openWater');
  if (placement.world.traffic?.length) services.add('traffic');
  const available = w => serviceAvailable(w.requiresService,services);
  const drawer = element('section','session-drawer'), title = element('strong','session-title');
  const tabs = element('nav','session-tabs'), pins = element('nav','session-pins');
  tabs.setAttribute('aria-label',legend.sessionTabs);
  pins.setAttribute('aria-label',widgets.shortcuts.label);
  const readouts = instruments({header,placement,onAction:activate,signal,runtime});
  const active = new Set();
  let current, session, chooseFidelity;

  function control(id, handler) {
    const w = widgets[id], node = element('button','session-action',w.label);
    node.type = 'button';
    node.dataset.action = id;
    if (w.key) node.title = w.label + ' (' + keyName(w.key) + ')';
    if (handler) node.addEventListener('click',handler,{signal});
    return node;
  }
  function navigate(id) {
    const folded = dock.classList.contains('folded');
    const hidden = main.classList.contains('hide-interface');
    const next = drawerTransition(id,{current,folded,hidden});
    if (hidden !== next.hidden) main.classList.toggle('hide-interface',next.hidden);
    if (folded !== next.folded) expand(!next.folded);
    if (current !== next.current) show(next.current);
  }
  function show(id) {
    const previous = current;
    const focus = dock.contains(document.activeElement);
    if (current !== id) session?.stop();
    current = id;
    drawer.hidden = !id;
    redraw();
    if (previous) panels.get(previous).dataset.scroll = drawer.scrollTop;
    drawer.dataset.page = id ?? '';
    title.textContent = widgets[id]?.label ?? '';
    back.hidden = !widgets[id]?.section;
    for (const [key,panel] of panels) {
      if (key==='radio') continue;
      panel.hidden = key !== id;
      const open = key === id || widgets[id]?.section === key;
      actions.get(key).setAttribute('aria-expanded',String(open));
    }
    drawer.scrollTop = Number(panels.get(id)?.dataset.scroll) || 0;
    const parent = widgets[previous]?.section || undefined;
    const opener = parent === id && actions.get(previous);
    const first = panels.get(id)?.querySelector('summary, button:not([hidden],:disabled), select:not(:disabled), a');
    const target = focus && (opener || first || (id && close));
    (target || canvas).focus({preventScroll:true});
  }
  function activate(id) {
    if (!available(widgets[id==='previousCamera' ? 'cycleCamera' : id])) return;
    if (id==='previousCamera') camera.cycle(-1);
    else actions.get(id)?.click();
  }
  window.addEventListener('storage', event => {
    if (event.storageArea === storage && prefs.syncDisplay(event.key, event.newValue)) refresh();
  }, {signal});
  function refresh() {
    if (current && !available(widgets[current])) navigate('close');
    const theme = themes.find(t => t.value === prefs.value('theme')) ?? themes[0];
    const {label,value,...colors} = theme;
    main.dataset.theme = value;
    for (const [role,color] of Object.entries(colors)) main.style.setProperty('--gui-'+role, color);
    main.style.setProperty('--text-scale', Number(prefs.value('scale')) / 100);
    for (const [id,node] of actions) {
      const widget = widgets[id];
      if (widget.requiresService) node.hidden = !available(widget);
      if (widget.rememberToggle) {
        const on = !!prefs.display(id,active.has(id),available(widget)).checked;
        if (on !== active.has(id)) set(id,on);
      }
    }
    for (const [id,button] of pinButtons) {
      const enabled = available(widgets[id]);
      const {visiblePin,pinned} = prefs.display(id,active.has(id),enabled);
      button.hidden = !visiblePin;
      const pin = panels.get('shortcuts').querySelector('[data-pin="'+id+'"]');
      pin.hidden = !enabled;
      pin.setAttribute('aria-pressed',String(!!pinned));
    }
    for (const row of panels.get('keyboard').children) row.hidden = !available(widgets[row.dataset.binding]);
    for (const menu of drawer.querySelectorAll('select[data-action]')) {
      const id = menu.dataset.action;
      if (widgets[id]?.choiceSource) continue;
      const value = prefs.value(id);
      if (widgets[id]?.enabledBy) menu.disabled = !prefs.enabled(id);
      for (const item of menu.querySelectorAll('option[data-layer]')) {
        item.hidden=item.disabled=!prefs.offered(id,item.value);
      }
      if (value!==undefined) menu.value=value;
    }
    radio.mix();
    environment.update(prefs,active);
    session?.syncSpeed();
    redraw();
  }
  function set(id,on) {
    if (on) active.add(id); else active.delete(id);
    const widget = widgets[id];
    const button = actions.get(id);
    button.setAttribute('aria-pressed',String(on));
    for (const [alias,w] of mirrors) {
      if (w.mirrors === id) actions.get(alias).setAttribute('aria-pressed',String(on));
    }
    const {useActiveLabel,expandHeader} = prefs.display(id,on);
    if (widget.activeLabel) button.textContent = useActiveLabel ? widget.activeLabel : widget.label;
    const pin = pinButtons.get(id);
    if (pin) {
      pin.setAttribute('aria-pressed',String(on));
      pin.textContent = useActiveLabel ? widget.activeLabel : widget.shortcut;
    }
    readouts.visible(id,on);
    if (id === 'minimize') header.classList.toggle('compact',on);
    else if (expandHeader && active.has('minimize')) set('minimize',false);
    if (widget.section === 'diagnostics') environment.update(prefs,active);
    redraw();
  }
  function changeRenderer(value) {
    renderer.value = value;
    renderer.dispatchEvent(new Event('change'));
  }
  function restoreToggles(service) {
    for (const [id,w] of entries) {
      if (w.role!=='toggle' || w.rememberToggle || !w.initialValue) continue;
      if (service && w.requiresService!==service) continue;
      const checked = prefs.checked(id);
      if (checked === active.has(id)) continue;
      if (w.notify) activate(id);
      else set(id,checked);
    }
  }
  function defaults() {
    prefs.reset();
    for (const [id] of entries) notifySelection(id);
    restoreToggles();
    radio.defaults();
    if (initial && initial !== renderer.value) changeRenderer(initial);
    if (available(widgets.resetCamera)) camera.reset();
    refresh();
  }
  function invoke(id) {
    const w = widgets[id];
    if (id==='radio') { closeDrawer(); radio.toggle(); return; }
    if (radio.action(id)) return;
    navigate(id);
    if (id === 'mainMenu') byId('worldPicker').click();
    else if (id === 'cycleCamera') camera.cycle(1);
    else if (id === 'defaults') defaults();
    else if (id === 'pause') session.toggle();
    else if (id === 'respawn') session.respawn();
    else if (w.role === 'toggle') {
      const on = !active.has(id);
      prefs.setToggle(id,on);
      set(id,on);
    }
  }

  function inspectPart(value) {
    const menu = actions.get('inspectPart').querySelector('select');
    const layer = menu.selectedOptions[0]?.parentElement.dataset.group;
    const route = inspectionLayers.get(layer);
    if (route) {
      const mode = prefs.value('waveLayer');
      const samples = widgets.waveLayer.choices.find(c=>c.value===mode)?.samples;
      const next = inspectionMode(route,active,samples,true);
      set('physics',!!next.physicsOn);
      set(route.toggle,!!next.layerOn);
      if (next.requestSamples) prefs.select('waveLayer',route.sampleMode);
      refresh();
    }
    environment.inspection.pin(route?value:undefined);
  }
  function addParts(paths,lifetime) {
    const menu=actions.get('inspectPart').querySelector('select');
    const overview=widgets.inspectPart.initialValue;
    const bind=environment.inspection.bind(paths,lifetime,id=>{ menu.value=id??overview; });
    const groups=environment.inspection.options().map(({label,layer,entries})=>{
      const group=document.createElement('optgroup');
      group.label=label;
      group.dataset.group=layer;
      for(const {id,name} of entries) group.append(new Option(name,id));
      return group;
    });
    menu.append(...groups);
    lifetime.addEventListener('abort',()=>{
      for(const group of groups) group.remove();
    },{once:true});
    return bind;
  }
  function build(id,w) {
    if (id === 'renderer') return renderer.closest('label');
    if (id === 'resetCamera') {
      reset.textContent = w.label;
      reset.dataset.action = id;
      reset.addEventListener('click',() => invoke(id),{signal});
      return reset;
    }
    if (w.role === 'selector') return choice(id,w,(id,value) => {
      if(w.choiceSource==='fidelities') return chooseFidelity?.(value);
      if(w.choiceSource==='inspection') return inspectPart(value);
      if(radio.action(id,value))return;
      for (const changed of prefs.select(id,value)) notifySelection(changed);
      refresh();
    },signal);
    if (w.role === 'output') {
      const out=element('output','session-note');
      out.dataset.action=id;
      return out;
    }
    if (w.role === 'link') {
      const link = element('a','session-action',w.label);
      link.href = w.href;
      if(w.requiresService==='calibration')link.target='_blank';
      return link;
    }
    const node = control(id, w.notify ? null : () => invoke(w.mirrors ?? id));
    if (w.role === 'toggle') node.setAttribute('aria-pressed','false');
    if (w.notify === 'timeline') node.id = 'performanceInstrument';
    if (w.role === 'tab' && w.iconPath) tabIcon(node, id);
    if (id === 'instruments') node.id = 'hudInstruments';
    if (id === 'settings') node.id = 'settings';
    if (w.role === 'group' || w.role === 'tab') {
      const panel = element('section','session-section');
      panel.setAttribute('aria-label',w.label);
      panel.id = 'session-' + id;
      node.setAttribute('aria-controls',panel.id);
      if (w.role === 'group') node.classList.add('session-group');
      panels.set(id,panel);
      drawer.append(panel);
    }
    return node;
  }
  const back = control('back', () => navigate('back'));
  const compact = control('minimize', () => invoke('minimize'));
  actions.set('minimize',compact);
  header.querySelector('h1').after(compact,byId('cameraHelp'));
  dock.append(pins);
  const top = element('header','drawer-header');
  const closeDrawer = () => navigate('close');
  const close = control('close',closeDrawer);
  title.id = 'session-title';
  drawer.setAttribute('aria-labelledby',title.id);
  top.append(back,title,close);
  drawer.append(top);
  dock.prepend(tabs,drawer);
  dock.classList.add('session-dock');
  function populate(parent,name) {
    for (const [id,w] of section(name)) {
      const node = build(id,w);
      actions.set(id,node);
      parent.append(node);
      if (panels.has(id)) populate(panels.get(id),id);
    }
  }
  populate(tabs,'');
  const brand=control('dockToggle',()=>navigate('dockToggle'));
  const icon=element('img','');
  icon.src=new URL('./rumoca-tab.svg',import.meta.url);
  icon.alt=launcher.title.label;
  brand.replaceChildren(icon);
  tabs.id='session-tabs';
  brand.setAttribute('aria-controls',tabs.id);
  tabs.prepend(brand);
  function expand(open){
    dock.classList.toggle('folded',!open);
    brand.setAttribute('aria-expanded',String(open));
    const {label,activeLabel}=widgets.dockToggle;
    const caption=prefs.display('dockToggle',open).useActiveLabel?activeLabel:label;
    brand.setAttribute('aria-label',launcher.title.label+' · '+caption);
    brand.title=caption+' · '+widgets.uiVisibility.key+' '+widgets.uiVisibility.label;
    canvas.focus({preventScroll:true});
  }
  expand(true);

  const radio=sessionRadio({world:placement.world,main,canvas,actions,redraw,closeDrawer,panel:panels.get('radio'),signal,set,prefs,storage,
    ready(){services.add('radio');refresh();}});
  environment.mountWeather?.(panels.get('forecast'),panels.get('environment'));
  for (const {text,url} of placement.entity?.credits ?? []) {
    const credit = element('small','session-credit',text);
    if (url?.startsWith('https://')) {
      const link = element('a','',text);
      link.href = url;
      link.target = '_blank';
      link.rel = 'noopener noreferrer';
      credit.replaceChildren(link);
    }
    panels.get('audio').append(credit);
  }
  keyGuide(panels.get('keyboard'));
  for (const [id,w] of entries) {
    if (!w.shortcut) continue;
    const button = element('button','session-pin',w.shortcut);
    button.title = w.label;
    button.dataset.shortcut = id;
    button.addEventListener('click',() => activate(id),{signal});
    pins.append(button);
    pinButtons.set(id,button);
    const toggle = element('button','session-action',w.label);
    toggle.dataset.pin = id;
    toggle.addEventListener('click',() => { prefs.pin(id); refresh(); },{signal});
    panels.get('shortcuts').append(toggle);
  }
  const formations=[], launches=[];
  const base=new URL(location.href);
  const match=base.searchParams.get('pilot')==='match'?pilotFor(placement.world,placement.entity):null;
  const fidelity=actions.get('fidelity').querySelector('select');
  let availableAt;
  function refreshLinks(){
    for(const {link,target,controller} of launches){
      link.href=relaunchURL(base,{...target,law:controller?.value},fidelity.value,availableAt).href;
    }
  }
  function launch(label,target,controller){
    const link=element('a','session-action',label);
    launches.push({link,target,controller});
    return link;
  }
  for(const pilot of placement.world.traffic??[]){
    const panel=panels.get('npc');
    if(pilot.match)formations.push(addFormation(panel,placement.world,pilot,signal));
    panel.append(element('strong','session-title',pilot.name));
    const {law,links}=pilotLaunch(pilot,base.searchParams.get('controller'),pilotViews);
    let controller;
    if(law!==undefined){
      const row=choice('pilotController',{label:legend.controller,choices:pilot.controllers},refreshLinks,signal);
      controller=row.querySelector('select');
      controller.value=law;
      panel.append(row);
    }
    for(const view of links){
      const target={pilot,view,spawn:pilot.spawn,sameEntity:pilot.entity===placement.entity?.key};
      panel.append(launch(view.label,target,controller));
    }
  }
  for(const [index,point] of placement.world.spawnPoints.entries()){
    const link=launch((index+1)+'  '+point.label,{spawn:point.id,sameEntity:true,match});
    if(point===placement.point)link.setAttribute('aria-current','location');
    panels.get('spawn').append(link);
  }
  refreshLinks();
  const controls = element('div','session-controls');
  controls.id = 'sessionControls';
  panels.get('controls').prepend(controls);
  const pages = new Map();
  function mountPage(section) {
    if (!pages.has(section)) {
      const page = element('div',section === 'players' ? 'session-players' : 'session-controls');
      panels.get(section).prepend(page);
      pages.set(section,page);
      services.add(section);
    }
    return pages.get(section);
  }
  const hint = element('p','session-hint',legend.orbitHint);
  panels.get('controls').append(hint);
  if (placement.entity?.notice) {
    panels.get('controls').append(element('small','session-credit',placement.entity.notice));
  }
  const padHint=element('p','session-hint session-pad-hint',legend.controllerHint);
  padHint.hidden=true;
  controls.before(padHint);
  function gamepad(connected, bindings=legend.buttons) {
    padHint.hidden=!connected;
    for(const key of drawer.querySelectorAll('.session-controls button[data-pad]')) {
      const pad=key.dataset.pad;
      const tip=(key.dataset.legend||key.dataset.command)+' ('+(key.dataset.key||key.firstChild.textContent)+(connected?' · '+legend.padName+' '+pad:'')+')';
      key.title=tip;
      key.setAttribute('aria-label',tip);
      key.querySelector('kbd')?.remove();
      if(connected) key.append(element('kbd','pad-key',pad));
    }
    for(const [id,{gamepadHint:pad}] of entries){
      if(!pad)continue;
      const assigned=connected && (!legend.buttons.includes(id) || bindings.includes(id));
      const row=panels.get('keyboard').querySelector('[data-binding="'+id+'"]');
      row?.querySelector('.pad-key')?.remove();
      if(assigned)row?.append(element('kbd','pad-key',pad));
      for(const button of [actions.get(id),pinButtons.get(id)]) {
        if(!button)continue;
        button.dataset.keyHint??=button.title||widgets[id].label;
        button.title=button.dataset.keyHint+(assigned?' · '+legend.padName+' '+pad:'');
      }
    }
  }
  let cameraInset = {left:0,bottom:0};
  function measureDrawer() {
    const bounds = canvas.getBoundingClientRect(), panel = drawer.getBoundingClientRect();
    const visible = !drawer.hidden && bounds.width && panel.width && panel.height;
    const {left,bottom} = DrawerInset({
      visible: Number(!!visible), viewportWidth: bounds.width, panelWidth: panel.width,
      horizontalOverlap: panel.right-bounds.left, verticalOverlap: bounds.bottom-panel.top
    });
    if (cameraInset.left !== left || cameraInset.bottom !== bottom) {
      cameraInset = {left,bottom};
      redraw();
    }
  }
  const measure = new ResizeObserver(measureDrawer);
  measure.observe(drawer);
  measure.observe(canvas);
  signal.addEventListener('abort', () => measure.disconnect(), {once:true});
  restoreToggles();
  const hud = {signal, paused:false, openPanel:closeDrawer, anchor:dock, timeline:open => set('timeline',open)};
  const probe = localTimeline(hud,placement.entity?.name ?? placement.world.name,gl);
  addEventListener('keydown', event => {
    if (event.code===widgets.uiVisibility.key && !event.altKey && !event.metaKey && !event.ctrlKey) {
      event.preventDefault();
      if (event.repeat) return;
      navigate('uiVisibility');
      canvas.focus({preventScroll:true});
      return;
    }
    const drawerKey = current && drawerKeys.get(event.code);
    if (drawerKey && dock.contains(event.target) && !document.querySelector('dialog[open]')) {
      if (!event.repeat) navigate(drawerKey);
      event.preventDefault();
      return;
    }
    if (!acceptsSceneKey(event) || document.querySelector('dialog[open]') || event.repeat) return;
    if (drawerKey) navigate(drawerKey);
    else if (event.code === widgets.controls.key && !canvas.dataset.match) activate('controls');
    else if (event.code === widgets.mainMenu.key) activate('mainMenu');
    else if (event.code === widgets.renderer.key && renderer.options.length) {
      const modes = Array.from(renderer.options).filter(o => !o.disabled);
      const {nextChoice} = ChoiceAdvance({current:modes.findIndex(o=>o.selected)+1,count:modes.length,skipped:0});
      if (nextChoice) changeRenderer(modes[nextChoice-1].value);
    } else return;
    event.preventDefault();
  },{signal});
  show();
  refresh();
  readouts.held([]);
  return {
    bindInspection(paths,lifetime,near) {
      const groups = new Set(paths.map(p=>p.layer).filter(Boolean));
      const inspect = groups.size ? addParts(paths,lifetime) : undefined;
      if (groups.size) groups.add('inspection');
      if (near) groups.add('near');
      if (!groups.size) return;
      for (const id of groups) services.add(id);
      lifetime.addEventListener('abort',()=>{
        for(const id of groups) services.delete(id);
        if (!signal.aborted) refresh();
      },{once:true});
      refresh();
      return inspect;
    },
    get cameraInset() { return current ? cameraInset : undefined; },
    panel:controls, mountPage, activate, look:camera.look, gamepad, runtime,
    get capturesPad() { return Boolean(current && !drawer.hidden); },
    closePanel:closeDrawer,
    report(id,rows,caption=''){
      const field=widgets[id], node=actions.get(id);
      if(!node)return;
      services.add(field.requiresService);
      node.hidden=false;
      if(field.role!=='output')return;
      node.textContent=[caption,...rows.map(({name,values,active,note})=>{
        const template=active ? field.label+' · '+field.activeLabel : field.label;
        const text=template.replace(/\{(\w+)\}/g,(_,key)=>values[key]??legend.unavailable);
        return [name,text,note].filter(Boolean).join(' · ');
      })].filter(Boolean).join('\n');
    },
    sceneTools(explorer,cameraPanel) {
      const legacy=explorer.parentElement;
      for(const [name,tool] of [['explorer',explorer],['view',cameraPanel]]) {
        const content=[...tool.children].filter(node=>node.tagName!=='SUMMARY');
        panels.get(name).prepend(...content);
        tool.remove();
      }
      if(!legacy.childElementCount)legacy.remove();
      services.add('explorer');
      refresh();
    },
    radio,
    voiceEnabled: () => prefs.checked('voice'),
    teamSpeech(lifetime,audio){
      services.add('teamSpeech');
      const caption=element('output','session-credit');
      panels.get('audio').append(caption);
      const status=value=>{
        caption.textContent=legend.teamChannel+' · '+value;
        canvas.dataset.speech=value;
      };
      const speaker=element('output','session-atc session-transmitter');
      speaker.hidden=true;
      main.append(speaker);
      const identify=(name,own)=>{
        speaker.hidden=!name;
        speaker.textContent=name?legend.teamChannel+' · '+name+(own?' '+legend.localSpeaker:''):'';
      };
      speech=audio.configure({identify,mode:prefs.value('speechMode'),choice:prefs.value('ownVoice'),
        wingChoice:prefs.value('wingVoice'),status,signal:lifetime});
      if(speech.hasWing)services.add('wingSpeech');
      lifetime.addEventListener('abort',()=>{
        speech=undefined;
        services.delete('teamSpeech');
        services.delete('wingSpeech');
        delete canvas.dataset.speech;
        speaker.remove();
        caption.remove();
        if (!signal.aborted) refresh();
      },{once:true});
      refresh();
    },
    tower(lifetime) {
      services.add('atc');
      const caption=element('output','session-atc');
      caption.setAttribute('aria-live','polite');
      caption.hidden=true;
      main.append(caption);
      refresh();
      lifetime.addEventListener('abort',()=>{
        services.delete('atc');
        caption.remove();
        if(!signal.aborted) refresh();
      },{once:true});
      return {value:prefs.value,display(text=''){
        if(caption.textContent!==text) caption.textContent=text;
        caption.hidden=!text;
      }};
    },
    enableAudio(lifetime, sources) {
      services.add('effects');
      if (sources.some(s => s.voice)) services.add('voice');
      refresh();
      lifetime.addEventListener('abort',() => {
        services.delete('effects');
        services.delete('voice');
        if (!signal.aborted) refresh();
      },{once:true});
      return () => EffectsLevel({live:+(canvas.dataset.session==='live'),foreground:+!document.hidden,
        enabled:+prefs.checked('sound'),volume:Number(prefs.value('volume'))});
    },
    fidelities(variants,selected,onChange,lookup) {
      if (!variants.length) return;
      availableAt=lookup;
      for (const variant of variants) fidelity.add(new Option(variant.label,variant.id));
      fidelity.value=selected;
      const note=element('div','session-fidelity-note');
      note.id='fidelity-note';
      fidelity.setAttribute('aria-describedby',note.id);
      actions.get('fidelity').after(note);
      function updateLaunches(id){
        const detail=variants.find(variant=>variant.id===id)?.detail;
        note.textContent=[legend.restartHint.replace('{launch}',()=>placement.point.label),detail].filter(Boolean).join(' ');
        for(const update of formations)update(variants);
        refreshLinks();
      }
      updateLaunches(selected);
      chooseFidelity=id=>{onChange(id);updateLaunches(id);};
      services.add('fidelity');
      refresh();
    },
    connect(stop,toggle,respawn,lifetime,syncSpeed,sample) {
      session = {stop,toggle,respawn,syncSpeed,sample};
      if (active.has('minimize')) set('minimize',false);
      liveHeading(header.querySelector('h1'),placement,lifetime);
      header.classList.add('live');
      services.add('session');
      if (controls.children.length) services.add('commands');
      lifetime.addEventListener('abort',() => {
        session = undefined;
        header.classList.remove('live');
        for (const [id, page] of pages) {
          page.remove();
          services.delete(id);
        }
        pages.clear();
        services.delete('commands');
        services.delete('session');
        services.delete('tachometers');
        readouts.detail('','');
        if (!signal.aborted) {
          restoreToggles('commands');
          refresh();
        }
      },{once:true});
      refresh();
    },
    pause(paused) {
      if (hud.paused === paused) return;
      hud.paused = paused;
      radio.pause(paused);
      set('pause',paused);
    },
    detail(text,motors) {
      readouts.detail(text,motors);
      if (services.has('tachometers') === !!motors) return;
      if (motors) services.add('tachometers');
      else services.delete('tachometers');
      refresh();
    },
    held:readouts.held,
    speed:() => Number(prefs.value('speed')),
    quality:()=>prefs.value('quality'),
    begin:probe,
    draw(now,elapsed) {
      const weather = environment.lighting.weather;
      if (weather) session?.sample(weather.east,weather.north,Number(prefs.value('waves')));
      readouts.update(now,elapsed);
    },
  };
}
