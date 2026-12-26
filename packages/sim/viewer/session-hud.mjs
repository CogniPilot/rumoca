import widgets, {layout} from './gui-actions.mjs';
import {localTimeline} from './world-hud.mjs';
import {acceptsSceneKey} from './presentation-system.mjs';
import {preferences, section} from './session-controls.mjs';
import {instruments} from './session-instruments.mjs';

const byId = id => document.getElementById(id);
const entries = Object.entries(widgets);
const keyName = key => key?.replace(/^Key/,'') ?? '';

function element(tag, name, text = '') {
  const node = document.createElement(tag);
  node.className = name;
  node.textContent = text;
  return node;
}

function choice(id, widget, select, signal) {
  const row = element('label','session-choice',widget.label);
  const menu = element('select','');
  menu.dataset.action = id;
  for (const option of widget.choices) menu.add(new Option(option.label,option.value));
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

export function sessionHud({canvas, signal, camera, gl, redraw, placement, environment}) {
  const main = document.querySelector('main');
  for (const [name,value] of Object.entries(layout)) main.style.setProperty('--'+name, value/16+'rem');
  const header = document.querySelector('.heading'), dock = document.querySelector('.camera');
  const renderer = byId('sceneRenderer'), reset = byId('resetView');
  const initial = renderer.value;
  let storage;
  try { storage = window.localStorage; } catch {}
  const prefs = preferences(storage);
  const panels = new Map(), actions = new Map(), pinButtons = new Map();
  const services = new Set();
  if (placement.entity) services.add('pose');
  if (placement.world.spawnPoints?.length) services.add('map');
  if (environment.water) services.add('water');
  const available = w => !w.requiresService || services.has(w.requiresService);
  const drawer = element('section','session-drawer'), title = element('strong','session-title');
  const tabs = element('nav','session-tabs'), pins = element('nav','session-pins');
  tabs.setAttribute('aria-label','Simulation');
  pins.setAttribute('aria-label',widgets.shortcuts.label);
  const readouts = instruments({header,placement,onAction:activate,signal});
  const active = new Set();
  let current, session;

  function control(id, handler) {
    const w = widgets[id], node = element('button','session-action',w.label);
    node.type = 'button';
    node.dataset.action = id;
    if (w.key) node.title = w.label + ' (' + keyName(w.key) + ')';
    if (handler) node.addEventListener('click',handler,{signal});
    return node;
  }
  function show(id) {
    if (current === 'controls' && current !== id) session?.stop();
    current = id;
    drawer.hidden = !id;
    drawer.scrollTop = 0;
    title.textContent = widgets[id]?.label ?? '';
    back.hidden = !widgets[id]?.section;
    for (const [key,panel] of panels) {
      panel.hidden = key !== id;
      const open = key === id || widgets[id]?.section === key;
      actions.get(key).setAttribute('aria-expanded',String(open));
    }
    canvas.focus({preventScroll:true});
  }
  function activate(id) {
    if (available(widgets[id])) actions.get(id)?.click();
  }
  function refresh() {
    for (const [id,node] of actions) {
      if (widgets[id].requiresService) node.hidden = !available(widgets[id]);
    }
    for (const [id,button] of pinButtons) {
      button.hidden = !available(widgets[id]) || !prefs.pinned(id);
      const pin = panels.get('shortcuts').querySelector('[data-pin="'+id+'"]');
      pin.hidden = !available(widgets[id]);
      pin.setAttribute('aria-pressed',String(prefs.pinned(id)));
    }
    for (const row of panels.get('keyboard').children) row.hidden = !available(widgets[row.dataset.binding]);
    for (const menu of drawer.querySelectorAll('select[data-action]')) menu.value = prefs.value(menu.dataset.action);
    environment.update(prefs,active.has('physics'));
    session?.syncSpeed();
    redraw();
  }
  function set(id,on) {
    if (on) active.add(id); else active.delete(id);
    const widget = widgets[id];
    const button = actions.get(id);
    button.setAttribute('aria-pressed',String(on));
    if (widget.activeLabel) button.textContent = on ? widget.activeLabel : widget.label;
    const pin = pinButtons.get(id);
    if (pin) {
      pin.setAttribute('aria-pressed',String(on));
      pin.textContent = on && widget.activeLabel ? widget.activeLabel : widget.shortcut;
    }
    readouts.visible(id,on);
    if (id === 'minimize') header.classList.toggle('compact',on);
    else if (on && header.classList.contains('compact')) set('minimize',false);
    if (id === 'physics') environment.update(prefs,on);
    redraw();
  }
  function changeRenderer(value) {
    renderer.value = value;
    renderer.dispatchEvent(new Event('change'));
  }
  function defaults() {
    for (const id of active) {
      if (id === 'timeline') activate(id);
      else if (id !== 'pause') set(id,false);
    }
    prefs.reset();
    if (initial && initial !== renderer.value) changeRenderer(initial);
    reset.click();
    refresh();
  }
  function invoke(id) {
    const w = widgets[id];
    if (w.role === 'group' || w.role === 'tab') show(current === id ? undefined : id);
    else if (id === 'mainMenu') byId('worldPicker').click();
    else if (id === 'cycleCamera') { camera.cycle(1); show(); }
    else if (id === 'defaults') defaults();
    else if (id === 'pause') { session.toggle(); show(); }
    else if (id === 'respawn') { session.respawn(); show(); }
    else if (w.role === 'toggle') set(id,!active.has(id));
  }

  function build(id,w) {
    if (id === 'renderer') return renderer.closest('label');
    if (id === 'resetCamera') {
      reset.textContent = w.label;
      reset.dataset.action = id;
      reset.addEventListener('click',() => show(),{signal});
      return reset;
    }
    if (w.role === 'selector') return choice(id,w,(id,value) => {
      prefs.select(id,value);
      refresh();
    },signal);
    if (w.role === 'link') {
      const link = element('a','session-action',w.label);
      link.href = w.href;
      return link;
    }
    const node = control(id, id === 'timeline' ? null : () => invoke(id));
    if (w.role === 'toggle') node.setAttribute('aria-pressed','false');
    if (id === 'timeline') node.id = 'performanceInstrument';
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
  const back = control('back', () => show(widgets[current]?.section));
  const compact = control('minimize', () => invoke('minimize'));
  actions.set('minimize',compact);
  header.querySelector('h1').after(compact,byId('cameraHelp'));
  header.append(pins);
  drawer.append(title,control('close',() => show()),back);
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
  for (const [index,point] of placement.world.spawnPoints.entries()) {
    const link = element('a','session-action',(index+1)+'  '+point.label);
    const url = new URL(location.href);
    url.searchParams.set('spawn',point.id);
    link.href = url.href;
    if (point === placement.point) link.setAttribute('aria-current','location');
    panels.get('spawn').append(link);
  }
  const controls = element('div','session-controls');
  controls.id = 'sessionControls';
  panels.get('controls').prepend(controls);
  const hint = element('p','session-hint','Drag to orbit · Scroll to zoom');
  panels.get('controls').append(hint);
  const hud = {signal, paused:false, openPanel:show, anchor:dock, timeline:open => set('timeline',open)};
  const probe = localTimeline(hud,placement.entity?.name ?? placement.world.name,gl);
  addEventListener('keydown', event => {
    if (!acceptsSceneKey(event) || document.querySelector('dialog[open]') || event.repeat) return;
    if (event.code === widgets.controls.key) activate('controls');
    else if (event.code === widgets.mainMenu.key && current) show(widgets[current].section);
    else if (event.code === widgets.mainMenu.key) activate('mainMenu');
    else if (event.code === widgets.renderer.key && renderer.options.length) {
      const modes = Array.from(renderer.options).filter(o => !o.disabled);
      if (modes.length) changeRenderer(modes[(modes.findIndex(o => o.selected)+1)%modes.length].value);
    } else return;
    event.preventDefault();
  },{signal});
  show();
  refresh();
  readouts.held([]);
  return {
    panel:controls,
    connect(stop,toggle,respawn,lifetime,syncSpeed) {
      session = {stop,toggle,respawn,syncSpeed};
      services.add('session');
      if (controls.children.length) services.add('commands');
      lifetime.addEventListener('abort',() => {
        session = undefined;
        services.delete('commands');
        services.delete('session');
        if (!signal.aborted) {
          set('sticks',false);
          refresh();
        }
      },{once:true});
      refresh();
    },
    pause(paused) {
      if (hud.paused === paused) return;
      hud.paused = paused;
      set('pause',paused);
    },
    detail:readouts.detail,
    held:readouts.held,
    speed:() => Number(prefs.value('speed')),
    begin:probe,
    draw:readouts.update,
  };
}
