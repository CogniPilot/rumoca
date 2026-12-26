const calls = ['takeoff', 'approach', 'landing', 'go-around'];
const messages = [
  'Runway one zero, cleared for takeoff.',
  'Continue ILS approach, runway one zero.',
  'Runway one zero, cleared to land.',
  'Go around.',
];
const pilotCalls = [
  'Lafayette Tower, Falcon One, holding short runway one zero, ready for departure.',
  'Lafayette Tower, Falcon One, inbound for the ILS runway one zero.',
  'Lafayette Tower, Falcon One, on final for runway one zero.',
  'Lafayette Tower, Falcon One, requesting landing instructions.',
];
const pilotSeconds = {Adam:[6.29,5.94,5.365,4.99],Sarah:[6.415,6.14,5.415,5.14]};
const voices = {pilot: ['Adam','Sarah'], tower: ['Michael','Alloy']};

function voicePreference(role) {
  try {
    const saved = localStorage.getItem('purdue.voice.' + role);
    if (role === 'tower' && saved === 'Nicole') return 'Alloy';
    if (voices[role].includes(saved)) return saved;
  } catch {}
  return voices[role][0];
}

function voiceControl(role, radio) {
  const label = document.createElement('label');
  label.className = 'control-select';
  label.textContent = role === 'pilot' ? 'Pilot voice' : 'Tower voice';
  const select = document.createElement('select');
  for (const name of voices[role]) select.add(new Option(name,name));
  select.value = radio.voice(role);
  select.addEventListener('change',() => radio.setVoice(role,select.value));
  label.append(select);
  return label;
}

export function flightReadout(read) {
  const speed = (read('airspeed') * 3600 / 1852).toFixed(0) + ' KTAS';
  const altitude = read('altitudeMSL');
  const height = ((Number.isFinite(altitude) ? altitude : read('heightAboveAirport')) / .3048).toFixed(0);
  const altitudeLabel = height + (Number.isFinite(altitude) ? ' ft MSL' : ' ft AGL');
  const mach = read('mach');
  return [speed, altitudeLabel, ...(Number.isFinite(mach) ? ['Mach ' + mach.toFixed(2)] : []),
    ...(read('exhaustPower') > .505 ? ['Afterburner'] : []),
    ...(read('damage') > 0 ? ['Damage ' + Math.round(read('damage') * 100) + '%'] : [])].join(' · ');
}

export function mountAirportControls(address, read, radio, hud) {
  if (!Number.isFinite(read('localizerVisible'))) return;
  const approach = address.searchParams.get('approach') === 'ils10';
  const start = document.createElement('a');
  const target = new URL(address);
  if (approach) target.searchParams.delete('approach');
  else target.searchParams.set('approach', 'ils10');
  start.href = target.href;
  start.textContent = approach ? 'Start on runway' : 'Practice ILS final';
  const tower = document.createElement('output');
  tower.className = 'tower-message';
  tower.setAttribute('aria-live','polite');
  const clouds=document.createElement('a');
  const airborne=new URL(address);
  const high=address.searchParams.get('approach')==='clouds';
  if(high)airborne.searchParams.delete('approach');
  else airborne.searchParams.set('approach','clouds');
  clouds.href=airborne.href;
  clouds.textContent=high?'Start on runway':'Above clouds';
  const starts = document.createElement('p');
  starts.style.cssText = 'display:flex;flex-wrap:wrap;gap:1rem';
  starts.append(start,clouds);
  hud.section('menu','Flight start',starts);
  hud.section('instruments','Tower',tower);
  if (radio) hud.section('settings','Radio',voiceControl('pilot',radio),voiceControl('tower',radio));
  return () => {
    const message = radio?.message();
    const caption = message ?? '';
    if (tower.textContent !== caption) tower.textContent = caption;
  };
}

export function towerAudio(assetUrl, read, clock) {
  let observed = 0;
  let transmission = 0;
  let selected = -1;
  let started = -Infinity;
  const selection = {pilot:voicePreference('pilot'),tower:voicePreference('tower')};
  let active = {...selection};
  function listen() {
    const trigger = read('towerTransmission');
    if (trigger !== observed) {
      observed = trigger;
      if (trigger > 0 && clock() >= started + 13.5) {
        selected = read('towerCall') - 1;
        transmission = trigger;
        started = clock();
        active = {...selection};
      }
    }
  }
  return {
    reset() {
      observed = transmission = 0;
      started = -Infinity;
      selected = -1;
    },
    voice: role => selection[role],
    setVoice(role,name) {
      if (!voices[role].includes(name)) return;
      selection[role] = name;
      try { localStorage.setItem('purdue.voice.' + role,name); } catch {}
    },
    message() {
      listen();
      const elapsed = clock() - started;
      if (selected < 0 || elapsed > 13.5) return;
      const lead = pilotSeconds[active.pilot][selected];
      return elapsed < lead ? 'Falcon One · ' + pilotCalls[selected] : 'Tower · ' + messages[selected];
    },
    emitters: calls.map((name, i) => ({
      settings: {
        get clip() {
          const suffix = (active.pilot === 'Sarah' ? '-sarah' : '') + (active.tower === 'Alloy' ? '-alloy' : '');
          return assetUrl('audio/tower-' + name + suffix + '.opus');
        },
        spatial: false, mode: 'once', priority: true,
      },
      sample() {
        listen();
        return selected === i ? {trigger: transmission, volume: 1} : {volume: 0};
      },
    })),
  };
}
