import actions from '../../gui-actions.mjs';
import {pilotInputs as input, pilotReadouts as gauges, FlightTrim, FlightAxis, FlightPower,
  FlightSurface} from '../../gui-f16-deck.mjs';

const trims = Object.values(input).filter(control => control.gesture === 'trim');
const required = [input.throttle,input.roll,input.pitch,input.yaw,input.alternateFlaps,input.gear];
const optional = [input.canopy,input.brakes,input.speedBrakes,input.stability,input.hold,input.tower,
  input.lights,input.engine,input.navigation,input.strobes,input.recognition,...trims];

export function flightInputs(variables) {
  const available = new Set(variables.filter(v => v.causality === 'input').map(v => v.name));
  return [...required,...optional.filter(control => available.has(control.id))].map(control => control.id);
}

const arrows = {ArrowUp:'↑',ArrowDown:'↓',ArrowLeft:'←',ArrowRight:'→'};
const keyName = key => arrows[key] ?? key.replace(/^Key/, '');
const shortcut = ({key,negativeKey}) => [key,negativeKey].filter(Boolean).map(keyName).join(' / ');

function flightKeys(names, trim) {
  const controls = [...required,input.canopy,input.brakes,input.stability,input.hold,input.tower,
    input.lights,input.engine].filter(control => names.includes(control.id));
  return [
    ...controls.map(control => [shortcut(control),control===input.brakes ? 'Hold speed brakes and wheel brakes' : control.label]),
    ...(names.includes(input.brakes.id) ? [[keyName(input.brakes.latch),'Toggle parking brake']] : []),
    ...(trim ? [...trims.map(control => ['Shift + '+shortcut(control),control.label]),
      ['Shift + Home','Reset trim']] : []),
    [keyName(actions.cycleCamera.key), actions.cycleCamera.label],
    ['Home', 'Reset camera view'],
    ['I', 'Right display · Map / ILS'],
    ['J', 'Cockpit flashlight'],
    [keyName(actions.pause.key), actions.pause.label + ' / ' + actions.pause.activeLabel],
  ];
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
  panel.append(Object.assign(document.createElement('legend'), {textContent:'Surface trim'}));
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
  panel.append(button('Reset trim','Home'));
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

export function flightControls(variables, pressed, mountKeys, launchThrottle, {parked = false} = {}) {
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
  const autopilot = names.indexOf(input.hold.id);
  const tower = names.indexOf(input.tower.id);
  const engineCutoff = names.indexOf(input.engine.id);
  let parking = parked;
  if (parked && engineCutoff >= 0) commands[engineCutoff] = 1;
  if (parked && brake >= 0) commands[brake] = 1;
  const initial = commands.slice();
  const surfaces = (extension=0,leadingEdge=0,airBrake=0) => FlightSurface({
    extension,leadingEdge,airBrake,throttle:commands[0],
    flapFactor:gauges.flapExtension.factor,leverFactor:gauges.throttle.factor});
  const modes = sas < 0 ? [] : ['Off', 'SAS'];
  let mode = commands[sas] ? 'SAS' : 'Off';
  let brakeHeld = false;
  function setMode(value) {
    if (!modes.includes(value)) return;
    mode = value;
    commands[sas] = value === 'Off' ? 0 : 1;
    if (autopilot >= 0 && value !== 'SAS') commands[autopilot] = 0;
  }
  mountKeys(flightKeys(names,trim));
  return {
    modes,trim,
    reset() {
      commands.set(initial);
      parking = parked;
      mode = commands[sas] ? 'SAS' : 'Off';
      brakeHeld = false;
    },
    lightSetting(name, value) {
      const offset = names.indexOf(name);
      if (offset < 0) return;
      if (value !== undefined) commands[offset] = value;
      return commands[offset];
    },
    hasBrake: brake >= 0,
    get throttle() { return commands[0]; },
    get throttlePercent() { return surfaces().power; },
    get gearDown() { return commands[5] > 0; },
    get alternateFlaps() { return commands[4] > 0; },
    get parked() { return parking; },
    get engineOff() { return commands[engineCutoff] > 0; },
    get brakesApplied() { return brake >= 0 && commands[brake] > 0; },
    holdBrake(held) {
      brakeHeld = held;
    },
    hasAutopilot: autopilot >= 0,
    hasTower: tower >= 0,
    get autopilot() { return autopilot >= 0 && commands[autopilot] !== 0; },
    get mode() { return mode; },
    setMode,
    toggle(code) {
      if (code === input.brakes.latch && brake >= 0) parking = !parking;
      if (code === input.stability.key) setMode(mode === 'Off' ? 'SAS' : 'Off');
      if (code === input.tower.key && tower >= 0) commands[tower]++;
      for (const control of [input.alternateFlaps,input.gear,input.canopy,input.hold,input.lights,input.engine]) {
        if (code !== control.key || (control === input.hold && mode !== 'SAS')) continue;
        const slot = names.indexOf(control.id);
        if (slot >= 0) commands[slot] = 1 - commands[slot];
      }
    },
    step(dt) {
      const {key,negativeKey,gain,limit} = input.throttle;
      const power = FlightPower({throttle:commands[0],dt,gain,limit,cutoff:Number(this.engineOff),
        positive:pressed(key),negative:pressed(negativeKey),parking:Number(parking),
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
      const surface = surfaces(extension,leadingEdge,angle);
      return 'Throttle ' + surface.power + '% · Gear ' + (commands[5] ? 'down' : 'up')
        + (this.alternateFlaps ? ' · ALT FLAPS EXT ' : ' · Flaps auto ') + surface.trailing + '°'
        + (Number.isFinite(leadingEdge) ? ' · LEF '+surface.leading+'°' : '')
        + (surface.showBrake ? ' · Speed brakes ' + surface.brakeAngle + '°' : '')
        + (parking ? ' · Parking brake (B)' : brake >= 0 && commands[brake] > 0 ? (mainLoad > 0 ? ' · Wheel brakes' : ' · Wheels unloaded') : '')
        + (engineCutoff >= 0 && commands[engineCutoff] > 0 ? ' · Engine off (E)' : '')
        + (sas >= 0 ? ' · Flight control ' + mode : '') + (trim?.status() ?? '');
    },
  };
}

export function mountWheelBrakes(controls, pilot, signal) {
  if (!pilot.hasBrake) return;
  const button = document.createElement('button');
  button.type = 'button';
  button.id = 'flightWheelBrakes';
  button.textContent = 'Hold brakes';
  button.setAttribute('aria-keyshortcuts', input.brakes.key);
  button.style.touchAction = 'none';
  button.style.userSelect = 'none';
  function hold(pressed) {
    pilot.holdBrake(pressed);
    button.setAttribute('aria-pressed', String(pressed));
    button.textContent = pressed ? 'Brakes applied' : 'Hold brakes';
  }
  hold(false);
  button.addEventListener('pointerdown', event => {
    if (!event.isPrimary || event.button !== 0) return;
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
  label.textContent = 'Flight control';
  const select = document.createElement('select');
  for (const mode of pilot.modes) select.add(new Option(mode, mode));
  select.value = pilot.mode;
  select.addEventListener('change', () => {
    pilot.setMode(select.value);
    redraw();
  });
  label.append(select);
  controls.insertBefore(label, controls.querySelector('#cityKeys'));
  function action(text, code) {
    const button = document.createElement('button');
    button.type = 'button';
    button.textContent = text;
    button.addEventListener('click', () => { pilot.toggle(code); redraw(); });
    controls.insertBefore(button, controls.querySelector('#cityKeys'));
    return button;
  }
  const engine = action('Start engine', input.engine.key);
  const parking = pilot.hasBrake && action('Release parking brake', input.brakes.latch);
  const hold = pilot.hasAutopilot && action('Heading and altitude hold', input.hold.key);
  if (pilot.hasTower) action('Contact Lafayette Tower', input.tower.key);
  const updateTrim = pilot.trim && mountTrim(controls,pilot.trim);
  return engaged => {
    updateTrim?.();
    select.value = pilot.mode;
    engine.textContent = pilot.engineOff ? 'Start engine' : 'Stop engine';
    if (parking) parking.textContent = pilot.parked ? 'Release parking brake' : 'Set parking brake';
    if (hold) {
      hold.disabled = pilot.mode !== 'SAS';
      hold.setAttribute('aria-pressed', String(pilot.autopilot));
      hold.textContent = 'Heading and altitude hold' + (pilot.autopilot ? (engaged ? ' · Active' : ' · Armed') : '');
    }
  };
}
