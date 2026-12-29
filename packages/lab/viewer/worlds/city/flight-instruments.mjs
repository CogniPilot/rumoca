import widgets from '../../gui-actions.mjs';
import {FlightReadout,pilotReadouts as gauges} from '../../gui-f16-deck.mjs';
import {FlightStart,TowerExchange,tower} from '../../generated/flight.mjs';

const voices = {pilot:widgets.pilotVoice,tower:widgets.towerVoice};
const includes = (role,name) => voices[role].choices.some(choice=>choice.value===name);

function voicePreference(role) {
  try {
    const saved = localStorage.getItem('purdue.voice.' + role);
    if (role === 'tower' && saved === 'Nicole') return 'Alloy';
    if (includes(role,saved)) return saved;
  } catch {}
  return voices[role].initialValue;
}

function voiceControl(role, radio) {
  const label = document.createElement('label');
  label.className = 'control-select';
  label.textContent = voices[role].label;
  const select = document.createElement('select');
  for (const option of voices[role].choices) select.add(new Option(option.label,option.value));
  select.value = radio.voice(role);
  select.addEventListener('change',() => radio.setVoice(role,select.value));
  label.append(select);
  return label;
}

export function flightReadout(read) {
  const altitude=read('altitudeMSL'),mach=read('mach');
  const {speed,height,afterburner,damagePercent,showDamage,showMach,useMsl}=FlightReadout({
    airspeed:read('airspeed'),altitude,aboveAirport:read('heightAboveAirport'),
    haveAltitude:Number(Number.isFinite(altitude)),haveMach:Number(Number.isFinite(mach)),
    exhaust:read('exhaustPower'),damage:read('damage')??0,
    airspeedFactor:gauges.airspeed.factor,altitudeFactor:gauges.altitudeMSL.factor});
  return [speed.toFixed(0)+' '+gauges.airspeed.unit,
    height.toFixed(0)+' '+(useMsl ? gauges.altitudeMSL.unit : 'ft AGL'),
    ...(showMach ? ['Mach ' + mach.toFixed(2)] : []),
    ...(afterburner ? ['Afterburner'] : []),
    ...(showDamage ? ['Damage ' + damagePercent + '%'] : [])].join(' · ');
}

export function mountAirportControls(address, read, radio, hud) {
  if (!Number.isFinite(read('localizerVisible'))) return;
  const selected = tower.starts.findIndex(([id])=>id===address.searchParams.get('approach'));
  const starts = document.createElement('p');
  starts.style.cssText = 'display:flex;flex-wrap:wrap;gap:1rem';
  for(let choice=1;choice<tower.starts.length;choice++){
    const {destination}=FlightStart({selected,choice});
    const [id,label]=tower.starts[destination],target=new URL(address);
    if(id)target.searchParams.set('approach',id);
    else target.searchParams.delete('approach');
    const link=document.createElement('a');
    link.href=target.href;
    link.textContent=label;
    starts.append(link);
  }
  const caption = document.createElement('output');
  caption.className = 'tower-message';
  caption.setAttribute('aria-live','polite');
  hud.section('menu','Flight start',starts);
  hud.section('instruments','Tower',caption);
  if (radio) hud.section('settings','Radio',voiceControl('pilot',radio),voiceControl('tower',radio));
  return () => {
    const message = radio?.message() ?? '';
    if (caption.textContent !== message) caption.textContent = message;
  };
}

export function towerAudio(assetUrl, read, clock, options, receive=()=>true) {
  let observed=0,transmission=0,current=0,started=0,pilot=0,controller=0;
  const selection = {pilot:voicePreference('pilot'),tower:voicePreference('tower')};
  function index(choices,role) {
    const value=options?.value(role+'Voice')??selection[role];
    return Math.max(0,choices.findIndex(([name])=>name===value));
  }
  function listen() {
    const now=clock(),trigger=read('towerTransmission');
    const state=TowerExchange({
      trigger:Number.isFinite(trigger)?trigger:observed,observed,request:read('towerCall')??0,
      current,receiving:Number(receive()),elapsed:now-started,lead:tower.lead[current-1]?.[pilot]??0,
      count:tower.calls.length,volume:Number(options?.value('atcVolume')??100)});
    if(Number.isFinite(trigger))observed=trigger;
    current=state.selected;
    if(state.admitted){
      started=now;
      transmission=trigger;
      pilot=index(tower.pilots,'pilot');
      controller=index(tower.controllers,'tower');
    }
    return state;
  }
  return {
    reset() { observed=transmission=current=started=0; },
    voice: role => selection[role],
    setVoice(role,name) {
      if (!includes(role,name)) return;
      selection[role] = name;
      try { localStorage.setItem('purdue.voice.' + role,name); } catch {}
    },
    message() {
      const {selected,speaker}=listen();
      return tower.calls[selected-1]?.[speaker];
    },
    emitters: tower.calls.map(([name], i) => ({
      settings: {
        get clip() {
          const suffix=tower.pilots[pilot][1]+tower.controllers[controller][1];
          return assetUrl('audio/'+tower.prefix+name+suffix+tower.extension);
        },
        spatial: false, mode: 'once', priority: true, speech: true,
      },
      sample() {
        const {selected,gain}=listen();
        return selected===i+1 ? {trigger:transmission,volume:gain} : {trigger:0,volume:0};
      },
    })),
  };
}
