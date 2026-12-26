import widgets from './gui-actions.json' with {type:'json'};
import {frameMeter, localTimeline} from './world-hud.mjs';
import {acceptsSceneKey} from './presentation-system.mjs';

const byId = id => document.getElementById(id);
const section = name => Object.entries(widgets)
  .filter(([,w]) => w.section === name).sort(([,a],[,b]) => a.row - b.row);

function element(tag, name, text = '') {
  const node = document.createElement(tag);
  node.className = name;
  node.textContent = text;
  return node;
}

function button(id, onClick, signal) {
  const widget = widgets[id];
  const node = element('button','session-action',widget.label);
  node.type = 'button';
  node.dataset.action = id;
  if (widget.key) node.title = widget.label + ' (' + widget.key.replace(/^Key/,'') + ')';
  if (onClick) node.addEventListener('click',onClick,{signal});
  return node;
}

export function sessionHud({canvas, signal, camera, gl, redraw, placement}) {
  const header = document.querySelector('.heading');
  const dock = document.querySelector('.camera');
  const help = byId('cameraHelp');
  const stats = element('output','session-stats');
  const details = element('output','session-stats');
  const drawer = element('section','session-drawer');
  const title = element('strong','session-title');
  const tabs = element('nav','session-tabs');
  tabs.setAttribute('aria-label','Simulation');
  const actions = new Map(), panels = new Map();
  let current, release;
  function show(id) {
    if (current === 'controls' && current !== id) release?.();
    current = id;
    drawer.hidden = !id;
    title.textContent = widgets[id]?.label ?? '';
    for (const [key, panel] of panels) {
      panel.hidden = key !== id;
      actions.get(key).setAttribute('aria-expanded',String(!panel.hidden));
    }
    canvas.focus({preventScroll:true});
  }
  const compact = button('minimize', () => {
    const collapsed = header.classList.toggle('compact');
    compact.textContent = collapsed ? widgets.minimize.activeLabel : widgets.minimize.label;
    compact.setAttribute('aria-expanded',String(!collapsed));
  },signal);
  header.append(compact, help, details, stats);
  details.hidden = stats.hidden = true;
  drawer.append(title,button('close',() => show(),signal));
  dock.prepend(tabs,drawer);
  dock.classList.add('session-dock');
  for (const [id, widget] of section('')) {
    const tab = button(id, () => show(id === current ? undefined : id),signal);
    const panel = element('section',id === 'controls' ? 'session-controls' : 'session-section');
    panel.setAttribute('aria-label',widget.label);
    panel.id = id === 'controls' ? 'sessionControls' : 'session-' + id;
    tab.setAttribute('aria-controls',panel.id);
    if (id === 'instruments') tab.id = 'hudInstruments';
    if (id === 'settings') tab.id = 'settings';
    actions.set(id,tab);
    panels.set(id,panel);
    tabs.append(tab);
    drawer.append(panel);
  }
  const renderer = byId('sceneRenderer');
  const reset = byId('resetView');
  const initial = renderer.value;
  const changeRenderer = value => {
    renderer.value = value;
    renderer.dispatchEvent(new Event('change'));
  };
  function instrument(id,output) {
    output.hidden = !output.hidden;
    if (!output.hidden && header.classList.contains('compact')) compact.click();
    actions.get(id).setAttribute('aria-pressed',String(!output.hidden));
    redraw();
  }
  const bindings = {
    cycleCamera: () => { camera.cycle(1); show(); },
    telemetry: () => instrument('telemetry',details),
    stats: () => instrument('stats',stats),
    defaults() {
      if (!details.hidden) instrument('telemetry',details);
      if (!stats.hidden) instrument('stats',stats);
      if (initial && initial !== renderer.value) changeRenderer(initial);
      if (header.classList.contains('compact')) compact.click();
      reset.click();
    },
    mainMenu: () => byId('worldPicker').click(),
  };
  for (const [tab, panel] of panels) for (const [id,w] of section(tab)) {
    const node = id === 'renderer' ? renderer.closest('label') : id === 'resetCamera' ? reset
      : w.role === 'link' ? element('a','session-action',w.label) : button(id,bindings[id],signal);
    if (w.href) node.href = w.href;
    if (id === 'stats' || id === 'telemetry') node.setAttribute('aria-pressed','false');
    if (id === 'timeline') node.id = 'performanceInstrument';
    if (id === 'pause' || id === 'respawn') node.hidden = true;
    if (id === 'resetCamera') node.addEventListener('click',() => show(),{signal});
    actions.set(id,node);
    panel.append(node);
  }
  const hud = {signal, paused:false, openPanel:show, anchor:dock};
  const probe = localTimeline(hud, placement.entity?.name ?? placement.world.name, gl);
  const meter = frameMeter(stats);
  const hint = element('p','session-hint','Drag to orbit · Scroll to zoom');
  panels.get('controls').append(hint);
  addEventListener('keydown', event => {
    if (!acceptsSceneKey(event) || document.querySelector('dialog[open]') || event.repeat) return;
    if (event.code === widgets.controls.key) actions.get('controls').click();
    else if (event.code === widgets.mainMenu.key && current) show();
    else if (event.code === widgets.renderer.key && renderer.options.length) {
      const modes = Array.from(renderer.options).filter(o => !o.disabled);
      if (modes.length) changeRenderer(modes[(modes.findIndex(o => o.selected)+1)%modes.length].value);
    } else return;
    event.preventDefault();
  },{signal});
  show();
  return {
    panel: panels.get('controls'),
    connect(stop, toggle, respawn, lifetime) {
      release = stop;
      for (const [id, fn] of [['pause',toggle],['respawn',respawn]]) {
        const node = actions.get(id);
        node.hidden=false;
        node.addEventListener('click',() => {fn(); show();},{signal:lifetime});
        lifetime.addEventListener('abort',() => {node.hidden=true;},{once:true});
      }
    },
    pause(paused) {
      hud.paused = paused;
      const {label, activeLabel, key} = widgets.pause;
      actions.get('pause').textContent = (paused ? activeLabel : label) + ' (' + key.replace(/^Key/,'') + ')';
    },
    begin:probe,
    draw(now, time) {
      meter(now, time);
      if (!details.hidden && canvas.dataset.enu) {
        const [east,north,up] = canvas.dataset.enu.split(',').map(Number);
        details.textContent = 'East ' + east.toFixed(1) + ' m   North ' + north.toFixed(1) + ' m   Up ' + up.toFixed(1) + ' m';
      }
    },
  };
}
