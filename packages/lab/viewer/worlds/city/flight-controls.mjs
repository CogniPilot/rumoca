import actions, {CommandCheck, CommandWarning, ControlPress, SwitchStart, controlState, legend} from '../../gui-actions.mjs';
import {acceptsSceneKey} from '../../presentation-system.mjs';
import {scalarOutputs} from '../../render-system.mjs';
import {deckShortcuts, pilotInputs as input, pilotLabels, pilotLimits, pilotReadouts as gauges,
  FlightTrim, FlightAxis, FlightPower, FlightSurface} from '../../gui-f16-deck.mjs';

const pilotControls = Object.values(input);
const trims = pilotControls.filter(control => control.gesture === 'trim');
const required = [input.throttle,input.roll,input.pitch,input.yaw,input.alternateFlaps,input.gear];
const optional = pilotControls.filter(control => !required.includes(control));

export function flightInputs(variables) {
  const available = new Set(variables.filter(v => v.causality === 'input').map(v => v.name));
  return [...required,...optional.filter(control => available.has(control.id))].map(control => control.id);
}

// The deck's switch lamps sample the inputs applied to the committed FMU frame.
export function flightReadouts(variables) {
  const switches = variables.filter(v => v.causality === 'input' && !v.dimensions?.length && Object.hasOwn(gauges,v.name));
  return [...scalarOutputs(variables),...switches.map(v => v.name)];
}

const arrows = {ArrowUp:'↑',ArrowDown:'↓',ArrowLeft:'←',ArrowRight:'→'};
const keyName = key => arrows[key] ?? key.replace(/^Key/, '');
const shortcut = ({key,negativeKey}) => [key,negativeKey].filter(Boolean).map(keyName).join(' / ');
const stateLabel = (control,high) => high ? control.highLabel : control.lowLabel;

export function mountVehicleKeys(target, pilot, activeDriver, held, signal) {
  const trimming = new Set();
  const editing = event => event.target.closest?.('dialog, input, select, textarea, [contenteditable]');
  const clear = () => { held.clear(); trimming.clear(); };
  target.addEventListener('keydown', event => {
    if (event.defaultPrevented || (pilot ? !acceptsSceneKey(event) : editing(event))) return;
    const {code} = event;
    if (pilot && event.shiftKey && pilot.trim?.adjust(code)) {
      event.preventDefault();
      held.delete(code);
      trimming.add(code);
      return;
    }
    if (trimming.has(code)) return;
    if (!event.repeat) (pilot || activeDriver()).toggle(code);
    held.add(code);
    if (/^(Arrow|Space)/.test(code)) event.preventDefault();
  }, {signal});
  target.addEventListener('keyup', ({code}) => { held.delete(code); trimming.delete(code); }, {signal});
  target.addEventListener('focusin', event => { if (editing(event)) clear(); }, {signal});
  target.addEventListener('blur', clear, {signal});
  return clear;
}

function flightKeys(names, trim) {
  const rows = new Map();
  for (const control of pilotControls) {
    if (control.gesture === 'trim' || !names.includes(control.id)) continue;
    const key = shortcut(control);
    const prior = rows.get(key);
    rows.set(key, prior ? prior + ' + ' + control.label.toLowerCase() : control.label);
  }
  return [
    ...rows,
    ...(names.includes(input.brakes.id) ? [[keyName(input.brakes.latch),input.brakes.latchLabel]] : []),
    ...(trim ? [...trims.map(control => ['Shift + '+shortcut(control),control.label]),
      ['Shift + Home',legend.resetTrim]] : []),
    [keyName(actions.cycleCamera.key), actions.cycleCamera.label],
    ['Home', actions.resetCamera.label],
    ...deckShortcuts.map(({code,shift,label})=>[(shift ? 'Shift + ' : '')+keyName(code),label]),
    [keyName(actions.pause.key), actions.pause.label + ' / ' + actions.pause.activeLabel],
  ];
}

// Limit checks read only completed frames. A warning overlays the cockpit and
// audio readout without mutating the worker's frame or feeding the plant.
function flightGuard(read,clock) {
  let signal,issued,prior;
  const pulse = (activate,elapsed) => CommandWarning({activate,elapsed,
    priorSequence:prior?.sequence ?? 0,priorRemaining:prior?.remaining ?? 0});
  return {
    reject(command,requested) {
      for (const rule of pilotLimits) {
        if (rule.command !== command) continue;
        const reading = read(rule.watch);
        if (!Number.isFinite(reading) || !CommandCheck({requested,reading,
          switchingOn:Number(rule.on),maximum:rule.maximum}).rejected) continue;
        if (rule.warning) {
          signal = rule.warning;
          issued = clock();
          prior = pulse(1,0);
        }
        return true;
      }
      return false;
    },
    read(name) {
      if (signal && name === signal) {
        const {trigger} = pulse(0,clock()-issued);
        if (trigger) return trigger;
        signal = undefined;
      }
      return read(name);
    },
    reset() { signal = prior = undefined; },
  };
}

function flightSwitches(names, commands, parked, guard) {
  const bound = pilotControls.filter(c => names.includes(c.id));
  const slot = id => names.indexOf(id);
  const gated = bound.filter(c => c.requires || c.inhibits);
  const labels = new Map(pilotControls.map(c => [c.id,c.label]));
  const level = id => commands[slot(id)];
  const gate = (c,read) => controlState(c,level,labels,read?.(c.feedback));
  function resolve() {
    for (const control of gated) commands[slot(control.id)] = gate(control).command;
  }
  for (const c of bound) {
    if (c.gesture !== 'toggle' && !c.parked) continue;
    const reading = guard.read(c.initialReadout || c.id);
    commands[slot(c.id)] = SwitchStart({initialLevel:parked && c.parked ? 1 : level(c.id),
      known:Number(Number.isFinite(reading)),reading:reading ?? 0}).command;
  }
  resolve();
  const buttons = bound.filter(c => c.gesture === 'toggle' || c.gesture === 'count' || c.latch);
  const initial = !!level(input.brakes.id);
  let parking = initial;
  function toggle(code) {
    for (const c of buttons) {
      const latchTap = !!c.latch && code === c.latch;
      if (!latchTap && code !== c.key) continue;
      const momentary = c.gesture === 'hold';
      const {value} = ControlPress({level:momentary ? Number(parking) : commands[slot(c.id)],
        counting:Number(c.gesture==='count'),momentary:Number(momentary),
        parked:Number(initial && c.parked),latchTap:Number(latchTap)});
      if (momentary) parking = !!value;
      else if (!guard.reject(c.id,value)) commands[slot(c.id)] = value;
    }
    resolve();
  }
  const holds = buttons.filter(c => c.feedback);
  const requests = buttons.filter(c => c.gesture === 'count');
  return {toggle,gate,holds,requests,get parking(){return parking;},reset(){parking=initial;}};
}

function trimPanel(names, commands) {
  const axes = trims.map(axis => ({...axis,slot:names.indexOf(axis.id)}));
  if (!axes.length || axes.some(axis => axis.slot < 0)) return;
  function read(axis,code) {
    return FlightTrim({gain:axis.gain,limit:axis.limit,command:commands[axis.slot],
      positive:Number(code===axis.key),negative:Number(code===axis.negativeKey),reset:Number(code==='Home')});
  }
  function adjust(code) {
    const selected = axes.filter(axis => code==='Home' || axis.key===code || axis.negativeKey===code);
    for (const axis of selected) commands[axis.slot] = read(axis,code).value;
    return selected.length > 0;
  }
  function label(axis, prefix='') {
    const {degrees} = read(axis);
    return degrees ? prefix+(degrees<0 ? axis.lowLabel : axis.highLabel)+' '+Math.abs(degrees).toFixed(1)+'°' : '';
  }
  const status = () => axes.map(axis => label(axis,' · '+axis.label+' ')).join('');
  return {axes,adjust,label,status};
}

function mountTrim(parent,trim) {
  const panel = document.createElement('fieldset');
  panel.className = 'flight-trim';
  panel.append(Object.assign(document.createElement('legend'), {textContent:pilotLabels.trim}));
  function button(text,code) {
    const key = Object.assign(document.createElement('button'),{type:'button',textContent:text});
    key.addEventListener('click',()=>{trim.adjust(code); update();});
    return key;
  }
  const outputs = trim.axes.map(axis => {
    const output = document.createElement('output');
    panel.append(axis.label,button(axis.lowLabel,axis.negativeKey),output,button(axis.highLabel,axis.key));
    return output;
  });
  panel.append(button(legend.resetTrim,'Home'));
  parent.insertBefore(panel,parent.querySelector('#cityKeys'));
  function update() {
    outputs.forEach((output,i)=>{
      const text = trim.label(trim.axes[i]) || '0°';
      if (output.textContent !== text) output.textContent = text;
    });
  }
  update();
  return update;
}

export function flightControls(variables, pressed, mountKeys, launchThrottle,
    {parked=false,read=()=>undefined,clock=()=>0}={}) {
  const names = flightInputs(variables);
  const commands = Float64Array.from(names, name => {
    const input = variables.find(variable => variable.name === name && variable.causality === 'input');
    if (!input || !Number.isFinite(input.start?.[0])) throw new Error('Missing flight input or start value for ' + name);
    return input.start[0];
  });
  if (Number.isFinite(launchThrottle)) commands[0] = launchThrottle;

  const neutralPitch = commands[2];
  const trim = trimPanel(names,commands);
  const axis = ({key,negativeKey,gain},neutral=0) => FlightAxis({gain,neutral,
    positive:pressed(key),negative:pressed(negativeKey)}).command;
  const brake = names.indexOf(input.brakes.id);
  const speedBrake = names.indexOf(input.speedBrakes.id);
  const sas = names.indexOf(input.stability.id);
  const engineCutoff = names.indexOf(input.engine.id);
  const guard = flightGuard(read,clock);
  const panel = flightSwitches(names,commands,parked,guard);
  const initial = commands.slice();
  const surfaces = (extension=0,leadingEdge=0,airBrake=0,mainLoad=0) => FlightSurface({
    extension,leadingEdge,airBrake,mainLoad,throttle:commands[0],
    flapFactor:gauges.flapExtension.factor,leverFactor:gauges.throttle.factor});
  const modes = sas < 0 ? [] : [input.stability.lowLabel,input.stability.highLabel];
  let brakeHeld = false;
  mountKeys(flightKeys(names,trim));
  return {
    modes,trim,read:guard.read,
    reset() {
      commands.set(initial);
      panel.reset();
      guard.reset();
      brakeHeld = false;
    },
    hasBrake: brake >= 0,
    hasEngine: engineCutoff >= 0,
    get throttle() { return commands[0]; },
    get throttlePercent() { return surfaces().power; },
    get gearDown() { return commands[5] > 0; },
    get alternateFlaps() { return commands[4] > 0; },
    get parked() { return panel.parking; },
    get engineOff() { return commands[engineCutoff] > 0; },
    get brakesApplied() { return brake >= 0 && commands[brake] > 0; },
    holdBrake(held) {
      if (held && !brakeHeld) panel.toggle(input.brakes.key);
      brakeHeld = held;
    },
    holds:panel.holds,requests:panel.requests,gate:panel.gate,
    get mode() { return modes[commands[sas] ? 1 : 0]; },
    setMode(value) {
      if (modes.includes(value) && value !== this.mode) panel.toggle(input.stability.key);
    },
    toggle:panel.toggle,
    step(dt) {
      const {key,negativeKey,gain,limit} = input.throttle;
      const power = FlightPower({throttle:commands[0],dt,gain,limit,cutoff:Number(this.engineOff),
        positive:pressed(key),negative:pressed(negativeKey),parking:Number(panel.parking),
        brake:brakeHeld ? 1 : pressed(input.brakes.key)});
      commands[0] = power.power;
      commands[1] = axis(input.roll);
      commands[2] = axis(input.pitch,neutralPitch);
      commands[3] = axis(input.yaw);
      if (brake >= 0) commands[brake] = power.wheelBrakes;
      if (speedBrake >= 0) commands[speedBrake] = power.speedBrakes;
      return commands;
    },
    status(extension,angle,mainLoad,leadingEdge) {
      const surface = surfaces(extension,leadingEdge,angle,mainLoad);
      return input.throttle.label + ' ' + surface.power + '% · ' + gauges.landingGearExtension.label + ' ' + stateLabel(input.gear,this.gearDown)
        + ' · ' + stateLabel(input.alternateFlaps,this.alternateFlaps) + ' ' + surface.trailing + '°'
        + (Number.isFinite(leadingEdge) ? ' · '+pilotLabels.leadingEdge+' '+surface.leading+'°' : '')
        + (surface.showBrake ? ' · ' + input.speedBrakes.label + ' ' + surface.brakeAngle + '°' : '')
        + (panel.parking ? ' · ' + input.brakes.latchLabel + ' (' + keyName(input.brakes.latch) + ')' :
          this.brakesApplied ? ' · ' + (surface.wheelsLoaded ? input.brakes.label : pilotLabels.unloaded) : '')
        + (this.engineOff ? ' · ' + input.engine.activeLabel : '')
        + (sas >= 0 ? ' · ' + input.stability.label + ' ' + this.mode : '') + (trim?.status() ?? '');
    },
  };
}

export function mountWheelBrakes(controls, pilot, signal, compact = false) {
  if (!pilot.hasBrake) return;
  const button = document.createElement('button');
  button.type = 'button';
  if (!compact) button.id = 'flightWheelBrakes';
  button.setAttribute('aria-keyshortcuts', input.brakes.key);
  button.style.touchAction = 'none';
  button.style.userSelect = 'none';
  function hold(pressed) {
    pilot.holdBrake(pressed);
    button.setAttribute('aria-pressed', String(pressed));
    button.textContent = compact ? pilotLabels.brake : pressed ? pilotLabels.braking : pilotLabels.holdBrake;
  }
  hold(false);
  button.addEventListener('pointerdown', event => {
    if ((!compact && !event.isPrimary) || event.button !== 0) return;
    button.setPointerCapture(event.pointerId);
    hold(true);
  }, {signal});
  for (const event of ['pointerup', 'pointercancel', 'lostpointercapture', 'blur']) {
    button.addEventListener(event, () => hold(false), {signal});
  }
  addEventListener('blur', () => hold(false), {signal});
  controls.insertBefore(button, controls.querySelector('#cityKeys'));
  return () => hold(false);
}

export function mountFlightMode(controls, pilot, redraw) {
  if (!pilot.modes.length) return;
  const label = document.createElement('label');
  label.textContent = input.stability.label;
  const select = document.createElement('select');
  for (const mode of pilot.modes) select.add(new Option(mode, mode));
  select.value = pilot.mode;
  select.addEventListener('change', () => { pilot.setMode(select.value); redraw(); });
  label.append(select);
  controls.insertBefore(label, controls.querySelector('#cityKeys'));
  function action(text, code) {
    const button = Object.assign(document.createElement('button'),{type:'button',textContent:text});
    button.addEventListener('click', () => { pilot.toggle(code); redraw(); });
    controls.insertBefore(button, controls.querySelector('#cityKeys'));
    return button;
  }
  const engine = pilot.hasEngine && action(input.engine.label, input.engine.key);
  const parking = pilot.hasBrake && action(input.brakes.latchLabel, input.brakes.latch);
  const holds = pilot.holds.map(c => [c,action(c.label,c.key)]);
  for (const c of pilot.requests) action(c.label,c.key);
  const updateTrim = pilot.trim && mountTrim(controls,pilot.trim);
  return read => {
    updateTrim?.();
    select.value = pilot.mode;
    if (engine) engine.textContent = stateLabel(input.engine,pilot.engineOff);
    if (parking) parking.textContent = stateLabel(input.brakes,pilot.parked);
    for (const [control,button] of holds) {
      const {pressed,blocker,reason} = pilot.gate(control,read);
      button.disabled = !!blocker;
      button.setAttribute('aria-pressed',String(!!pressed));
      const label = control.label + (reason ? ' · ' + reason : '');
      if (button.textContent !== label) button.textContent = label;
    }
  };
}
