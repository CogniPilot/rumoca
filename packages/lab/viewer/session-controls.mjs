import {runwayAxes} from './chart-runways.mjs';
import {imageRect} from './chart-imagery.mjs';
import {
  style,MapScope,MapBounds,MapFrame,MapMotion,MapScreen,MapSize,MapWorld,
} from './gui-charts.mjs';
import widgets, {
  ChoiceAccess, ChoiceChange, ControlFace, controlState, DrawerTransition, InspectionMode, SwitchDisplay, TransmitterStick, legend,
} from './gui-actions.mjs';

export const section = name => Object.entries(widgets)
  .filter(([,w]) => w.section === name).sort(([,a],[,b]) => a.row - b.row);

export function preferenceStore(storage, prefix) {
  const cache = new Map();
  const key = id => prefix + '.' + id;
  return {
    get(id) {
      if (!cache.has(id)) {
        try { cache.set(id, storage?.getItem(key(id))); } catch {}
      }
      return cache.get(id);
    },
    flag(id, fallback) {
      const value = this.get(id);
      return value === 'true' || (value !== 'false' && fallback);
    },
    set(id, value) {
      cache.set(id, String(value));
      try { storage?.setItem(key(id), String(value)); } catch {}
    },
    clear(id) {
      cache.set(id, null);
      try { storage?.removeItem(key(id)); } catch {}
    },
  };
}

const entries = Object.entries(widgets);
const ids = Object.keys(widgets);
const page = id => ids.indexOf(id) + 1;

export function drawerTransition(id, {current, folded=false, hidden=false} = {}) {
  const w = widgets[id];
  const next = DrawerTransition({
    current:page(current), parentPage:page(widgets[current]?.section),
    target:w.role==='group' || w.role==='tab' ? page(id) : 0,
    back:Number(id==='back'), dismiss:Number(!!w.dismissDrawer),
    toggleDock:Number(id==='dockToggle'), toggleVisibility:Number(id==='uiVisibility'),
    folded:Number(folded), hidden:Number(hidden),
  });
  return {current:ids[next.page-1], folded:!!next.dockClosed, hidden:!!next.concealed};
}

export function inspectionMode(route, active, samples, selecting=false) {
  return InspectionMode({
    selecting:Number(selecting), physics:Number(active.has('physics')), enabled:Number(active.has(route.toggle)),
    needsSamples:Number(!!route.sampleMode), samples:Number(!!samples),
  });
}

const menus = new Map(entries.filter(([,w]) => w.choices?.length)
  .map(([id,w]) => [id, w.sliderMaximum ?
    Array.from({length:w.sliderMaximum+1},(_,i) => String(i)) : w.choices.map(c => c.value)]));
const peers = new Map(entries.filter(([,w]) => w.swapWith).map(([id,w]) => [w.swapWith,id]));

export function preferences(storage, overrides, services) {
  const saved = preferenceStore(storage, 'rumoca.sim');
  const shared = preferenceStore(storage, 'rumoca.gui');
  const store = id => widgets[id].sharedPreference ? [shared,id] : [saved,'value.' + id];
  const values = new Map(), fallback = new Map();

  function resolve(id, stored, requested, editing=false) {
    const w = widgets[id], options = menus.get(id);
    const peer = w.swapWith || (editing && peers.get(id));
    const index = value => options.indexOf(value)+1;
    const state = ChoiceChange({
      saved:index(stored), requested:index(requested), initialChoice:index(w.initialValue),
      launchAllowed:Number(!!w.launchPreference), editing:Number(editing),
      peer:index(values.get(peer)), peerInitial:index(widgets[peer]?.initialValue),
      unavailableChoice:index(w.unavailableValue),
    });
    fallback.set(id,options[state.fallback-1]);
    return {selected:options[state.selected-1], peer, replacement:options[state.replacement-1]};
  }
  // Restore the owner of a shared choice list before its dependent selector.
  for (const id of [...menus.keys()].sort((a,b) => Number(!!widgets[a].swapWith)-Number(!!widgets[b].swapWith))) {
    const [source,key] = store(id);
    values.set(id,resolve(id,source.get(key),overrides?.get(id)).selected);
  }

  function display(id, active=false, available=true) {
    const w = widgets[id];
    return SwitchDisplay({
      initialChecked:Number(w.initialValue==='true'), remember:Number(!!w.rememberToggle),
      initialPin:Number(!!w.pinned), savedChecked:Number(saved.flag('value.'+id,-1)),
      savedPin:Number(saved.flag('pin.'+id,-1)), hasShortcut:Number(!!w.shortcut),
      active:Number(active), available:Number(available),
      hasActiveLabel:Number(!!w.activeLabel), revealHeader:Number(!!w.revealHeader),
    });
  }

  function access(id, selected=values.get(id)) {
    const choices = widgets[id]?.choices;
    const choice = choices?.find(c=>c.value===selected);
    const alternate = choices?.find(c=>c.value===fallback.get(id));
    return ChoiceAccess({
      needsLayer:Number(!!choice?.requiresLayer), connected:Number(services?.has(choice?.requiresLayer) ?? true),
      permits:Number(choice?.enablesDependents!==false), fallbackPermits:Number(alternate?.enablesDependents!==false),
    });
  }
  function value(id) {
    return access(id).offered ? values.get(id) : fallback.get(id);
  }
  function save(id, selection) {
    const [source,key] = store(id);
    values.set(id, selection);
    source.set(key, selection);
  }
  return {
    value, display,
    checked: id => !!display(id).checked,
    pinned: id => !!display(id).pinned,
    setToggle(id,on) {
      if (widgets[id].rememberToggle) saved.set('value.'+id,on);
    },
    offered: (id,value) => !!access(id,value).offered,
    enabled: id => !!access(widgets[id]?.enabledBy).enabled,
    syncDisplay(key, value) {
      let changed = false;
      for (const [id,w] of entries) {
        if (!w.sharedPreference || (key !== null && key !== 'rumoca.gui.'+id)) continue;
        const {selected} = resolve(id,value);
        if (values.get(id) === selected) continue;
        values.set(id,selected);
        changed = true;
      }
      return changed;
    },
    select(id, selection) {
      if (!menus.has(id)) return [];
      const {selected,peer,replacement} = resolve(id,values.get(id),selection,true);
      if (selected===undefined) return [];
      if (replacement!==undefined) save(peer,replacement);
      save(id,selected);
      return replacement===undefined ? [id] : [peer,id];
    },
    pin(id) {
      if (widgets[id]?.shortcut) saved.set('pin.'+id,!display(id).pinned);
    },
    reset() {
      for (const [id,w] of entries) {
        if (w.rememberToggle) saved.clear('value.'+id);
        if (values.has(id)) {
          values.set(id,w.initialValue);
          const [source,key] = store(id);
          source.clear(key);
        }
        if (w.shortcut) saved.clear('pin.'+id);
      }
    },
  };
}

export function moveChart(view,layout,[fromX,fromY],[toX,toY],delta=0) {
  const {center:[centerEast,centerNorth],scale,size:[width,height]} = layout;
  const {steps,east,north,base} = MapMotion({prior:view.steps,delta,limit:style.zoomSteps,
    centerEast,centerNorth,fromX,fromY,toX,toY,width,height,scale});
  view.steps = steps;
  view.anchor = {center:[east,north],base};
  view.follow = false;
}

export function mapLayout(runtime,points,here,width,height,view={}) {
  const {layer,steps=0,follow=false,anchor,tracks=[],spawns=true} = view;
  const positions = [...points.map(p => p.positionENU),here];
  const active = tracks.filter(Boolean), base = anchor?.base ?? 0;
  const {fitTracks,fitSurvey,tagCount} = MapScope({
    showSpawns:Number(spawns),spawnCount:points.length,trackCount:active.length,follow:Number(follow),base,
  });
  const extent = fitTracks ? active : [];
  if (fitSurvey) {
    extent.push(...positions);
    if (layer) extent.push([layer.west,layer.south],[layer.east,layer.north]);
  }
  const [focusEast,focusNorth] = anchor?.center ?? here;
  let [left,bottom]=extent[0] ?? here, right=left, top=bottom;
  for (const [e,n] of extent) {
    ({left,bottom,right,top}=MapBounds({west:left,south:bottom,east:right,north:top,e,n}));
  }
  const {centerEast,centerNorth,scale} = MapFrame({
    west:left,south:bottom,east:right,north:top,focusEast,focusNorth,width,height,
    inset:style.inset,span:layer?.span ?? 0,follow:Number(follow),base,steps,
  });
  const project = ([east,north]) => {
    const {x,y} = MapScreen({east,north,centerEast,centerNorth,width,height,scale});
    return [x,y];
  };
  const unproject = ([x,y]) => {
    const {east,north} = MapWorld({x,y,centerEast,centerNorth,width,height,scale});
    return [east,north];
  };
  const {halfWidth,halfHeight,pixels,rounded} = MapSize({width,height,scale});
  const marks = positions.map(project);
  const axes = runwayAxes(layer,project,pixels);
  const trackPoints = tracks.map(p => p ? project(p) : null);
  const names = (layer?.landmarks ?? []).map(({east,north,label}) => [project([east,north]),label]);
  const [tags,landmarks,captions] = runtime.chartLabels({
    size:[width,height],axes,points:marks.slice(0,tagCount),own:marks.at(-1),names,tracks:trackPoints,
  });
  return {center:[centerEast,centerNorth],scale,size:[width,height],width:rounded,halfWidth,halfHeight,
    bounds:layer && imageRect(layer,project),marks,tags,landmarks,trackPoints,captions,axes,project,unproject};
}

// The compiled panel supplies grouping, units, limits, choices and bindings.
// Keyboard and pointer changes return through the same command sampler.
function controlGroup(parent, descriptor, count, release, signal) {
  const {heading, detail, section, bank} = descriptor;
  const group = document.createElement('details');
  group.className = 'control-bank';
  group.dataset.bank = bank;
  group.name = 'controls-' + section;
  group.open = count === 0;
  const summary = document.createElement('summary'), title = document.createElement('strong');
  title.textContent = heading;
  summary.append(title);
  if (detail) {
    const description = document.createElement('small');
    description.textContent = detail;
    summary.append(description);
  }
  const readings = document.createElement('dl');
  group.append(summary, readings);
  const before = parent.querySelector(':scope > div');
  parent.insertBefore(group, before);
  summary.addEventListener('click', release, {signal});
  group.addEventListener('toggle', () => {
    if (group.open && summary.matches(':focus')) summary.scrollIntoView({block:'nearest'});
  }, {signal});
  return {group, readings};
}

function linkControl(row, a, setLevel, signal) {
  const face = ControlFace({axis:+(a.gesture==='axis'),lever:+(a.gesture==='lever'),
    positiveLeft:+!!a.positive_left,precision:legend.controlPrecision});
  const input = adjustment(a, face, row, value => setLevel(a.id, value), signal);
  const buttons = Array.from(row.querySelectorAll('button'));
  const value = row.querySelector('output');
  const notice = document.createElement('small');
  notice.className = 'control-owner';
  notice.hidden = true;
  if (a.requires || a.inhibits || a.feedback != null) row.append(notice);
  if (input?.type === 'range') {
    const ends = a.endpoints ?? [];
    if (face.leftEnd) input.dir = 'rtl';
    const bar = document.createElement('div');
    bar.className = 'axis-control';
    input.replaceWith(bar);
    bar.append(input);
    const ordered = a.positive_left === undefined && face.reverseKeys ? buttons.slice().reverse() : buttons;
    const labels = [ends[face.leftEnd],ends[face.rightEnd]];
    for (const [index, button] of ordered.entries()) {
      const text = labels[index];
      if (text) {
        const legend = document.createElement('span');
        legend.textContent = text;
        button.dataset.legend = text;
        button.dataset.key = button.textContent;
        button.prepend(legend);
        button.setAttribute('aria-label', text + ' (' + button.textContent.slice(text.length) + ')');
      }
      if (index === 0) bar.prepend(button);
      else bar.append(button);
    }
  }
  return {a, input, buttons, notice, value};
}

function updateBinding(binding, state, labels, readings) {
  const {a, input, buttons, notice, value} = binding;
  const level = state.get(a.id);
  const gate = controlState(a,id => state.get(id),labels,readings?.[a.feedback]);
  const blocked = !!gate.blocker;
  if (input) {
    if (input.disabled !== blocked) input.disabled = blocked;
    if (!input.matches(':active') && Number(input.value) !== level) input.value = String(level);
  }
  for (const node of buttons) {
    if (node.disabled !== blocked) node.disabled = blocked;
  }
  if (notice.hidden === !!gate.reason) notice.hidden = !gate.reason;
  if (notice.textContent !== gate.reason) notice.textContent = gate.reason;
  if (a.gesture === 'toggle' && buttons.length) {
    const pressed = String(!!gate.pressed);
    if (buttons[0].getAttribute('aria-pressed') !== pressed) buttons[0].setAttribute('aria-pressed', pressed);
  }
  if (value) {
    const text = Number.isFinite(level) ? level.toFixed(legend.controlPrecision) + (a.unit && a.unit !== '1' ? ' ' + a.unit : '') : legend.unavailable;
    if (value.value !== text) value.value = text;
  }
}

function stickFace(parent, label, x, y, setLevel, signal) {
  const face = document.createElement('div'), thumb = document.createElement('i');
  face.className = 'stick-face';
  face.setAttribute('role', 'group');
  face.setAttribute('aria-label', label);
  face.append(label, thumb);
  parent.append(face);
  const positiveLeft = Number(x.positive_left);
  let owner;
  function paint(horizontal, vertical) {
    const view = TransmitterStick({pointerX:0,pointerY:0,left:0,top:0,width:1,height:1,
      positiveLeft,horizontal,vertical});
    thumb.style.left = view.thumbLeft + '%';
    thumb.style.top = view.thumbTop + '%';
  }
  function send(horizontal, vertical) {
    setLevel(x.id, horizontal);
    setLevel(y.id, vertical);
    paint(horizontal, vertical);
  }
  function move(event) {
    if (owner !== event.pointerId) return;
    const {left, top, width, height} = face.getBoundingClientRect();
    const stick = TransmitterStick({pointerX:event.clientX,pointerY:event.clientY,
      left,top,width,height,positiveLeft,horizontal:0,vertical:0});
    send(stick.commandX, stick.commandY);
  }
  function release() {
    if (owner === undefined) return;
    const id = owner;
    owner = undefined;
    if (face.hasPointerCapture(id)) face.releasePointerCapture(id);
    send(x.neutral, y.neutral);
  }
  face.addEventListener('pointerdown', event => {
    if (owner !== undefined || event.button !== 0) return;
    event.preventDefault();
    face.setPointerCapture(event.pointerId);
    owner = event.pointerId;
    move(event);
  }, {signal});
  face.addEventListener('pointermove', move, {signal});
  face.addEventListener('lostpointercapture', event => {
    if (owner === event.pointerId) release();
  }, {signal});
  addEventListener('blur', release, {signal});
  return (active, state) => {
    if (!active) release();
    else if (owner === undefined) paint(state.get(x.id), state.get(y.id));
  };
}

export function transmitterPads(parent, dashboard, setLevel, signal, changeKeys) {
  const layout = dashboard?.transmitter;
  if (!layout) return;
  const pads = document.createElement('div');
  pads.className = 'transmitter-pads';
  pads.hidden = true;
  const [lx,ly,rx,ry] = layout.axes.map(id => dashboard.adjustments.find(a => a.id === id));
  const left = stickFace(pads, layout.labels[0], lx, ly, setLevel, signal);
  const right = stickFace(pads, layout.labels[1], rx, ry, setLevel, signal);
  parent.append(pads);
  signal.addEventListener('abort', () => pads.remove(), {once:true});
  return state => {
    const active = state.get(layout.selector) === layout.detent;
    if (pads.hidden === active) changeKeys(active);
    pads.hidden = !active;
    left(active, state);
    right(active, state);
  };
}

export function instrumentPanel(list, dashboard, setLevel, release, signal, mount, changeKeys) {
  if (!dashboard?.adjustments?.length && !dashboard?.gauges?.length) return;
  const groups = new Map(), rows = new Map(), indicators = [], labels = new Map();
  const pads = dashboard.transmitter && transmitterPads(list.closest('main'), dashboard, setLevel, signal, changeKeys);
  const state = new Map(), counts = new Map();
  function bank(name) {
    if (!groups.has(name)) {
      const page = dashboard.pages?.find(p => p.bank === name) ??
        {heading:name, bank:name, section:'controls'};
      const parent = page.section === 'controls' ? list : mount(page.section);
      const count = counts.get(parent) ?? 0;
      groups.set(name, controlGroup(parent, page, count, release, signal));
      counts.set(parent, count + 1);
    }
    return groups.get(name);
  }
  for (const node of list.children) {
    rows.set(node.dataset.control, node);
    labels.set(node.dataset.control, node.firstChild?.textContent);
  }
  const bindings = [];
  for (const a of dashboard.adjustments) {
    const row = rows.get(a.id);
    if (!row) continue;
    bank(a.bank).group.append(row);
    bindings.push(linkControl(row, a, setLevel, signal));
  }
  for (const gauge of dashboard.gauges) {
    const cell = document.createElement('div'), key = document.createElement('dt'), value = document.createElement('dd');
    key.textContent = gauge.label;
    cell.append(key, value);
    bank(gauge.bank).readings.append(cell);
    indicators.push(value);
  }
  return (values, gauges, readings) => {
    if (values) {
      dashboard.adjustments.forEach(({id},i) => state.set(id, values[i]));
      pads?.(state);
      for (const binding of bindings) updateBinding(binding, state, labels, readings);
    }
    if (!gauges) return;
    indicators.forEach((node,i) => {
      const reading = gauges?.[i] ?? legend.unavailable;
      if (node.textContent !== reading) node.textContent = reading;
    });
  };
}

function adjustment(a, face, row, emit, signal) {
  const label = row.firstChild.textContent;
  if (a.gesture === 'select') {
    const input = document.createElement('select');
    input.setAttribute('aria-label', label);
    for (const [i, option] of a.options.entries()) input.add(new Option(option, i));
    input.addEventListener('change', () => emit(Number(input.value)), {signal});
    row.firstChild.after(input);
    return input;
  }
  if (face.slider || a.gesture === 'button') {
    const value = document.createElement('output');
    value.setAttribute('aria-label', label);
    value.setAttribute('aria-live','off');
    row.append(value);
  }
  if (!face.slider) return;
  const input = document.createElement('input');
  input.type = 'range';
  input.min = a.min;
  input.max = a.max;
  input.step = String(face.increment);
  input.value = a.neutral;
  input.setAttribute('aria-label', label);
  input.addEventListener('input', () => emit(input.valueAsNumber), {signal});
  if (face.spring) {
    const reset = event => {
      if (event.type === 'keyup' && input.matches(':active')) return;
      input.value = a.neutral;
      emit(a.neutral);
    };
    for (const event of ['pointerup','pointercancel','lostpointercapture','keyup','blur']) {
      input.addEventListener(event, reset, {signal});
    }
  }
  row.firstChild.after(input);
  return input;
}
