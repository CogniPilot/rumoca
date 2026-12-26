import {clearWeather, decodeWeather, weatherAt, windComponents} from './weather-timeline.mjs';
import {fetchWeather} from './weather-provider.mjs';
import {loadWeatherModel} from './weather-model.mjs';
import {clockInputValue, utcFromClockInput} from './weather-clock.mjs';

export function mountWeatherSettings(root, {origin, signal, clock, preset = () => clearWeather, onClock}) {
  const controls = root.querySelector('.weather-controls');
  controls.innerHTML = `
    <div class="control-grid">
      <label class="control-select"><span>Weather source</span><select data-source>
        <option value="manual">Manual</option><option value="pinned">Pinned file</option><option value="live">Live GFS forecast</option>
      </select></label>
      <label class="control-select" data-file hidden><span>Weather file</span><input type="file" accept=".json,application/json"></label>
      <label class="control-select"><span>Simulation date and time</span><input type="datetime-local" data-epoch></label>
      <label class="control-select"><span>Time zone</span><select data-zone><option value="utc">UTC</option><option value="local">Browser local time</option></select></label>
    </div>
    <div class="control-row"><button type="button" data-clock>Set date and time</button>
      <button type="button" data-pin>Save pinned weather</button></div>
    <output class="weather-status" aria-live="polite"></output>
    <details><summary>Weather overrides</summary><div class="control-grid">
      <label class="control-select"><span>Wind speed (kn)</span><input data-wind type="number" min="0" step="0.1" placeholder="From source"></label>
      <label class="control-select"><span>Wind from (° true)</span><input data-direction type="number" min="0" max="360" placeholder="From source"></label>
      <label class="control-select"><span>Rain (mm/h)</span><input data-rain type="number" min="0" step="0.1" placeholder="From source"></label>
      <label class="control-select"><span>Snow (mm/h water equivalent)</span><input data-snow type="number" min="0" step="0.1" placeholder="From source"></label>
      <label class="control-select"><span>Temperature (°C)</span><input data-temperature type="number" min="-273.14" step="0.1" placeholder="From source"></label>
      <label class="control-select"><span>Delay (simulation seconds)</span><input data-delay type="number" min="0" step="0.01" value="0"></label>
    </div><div class="control-row"><button type="button" data-apply>Apply override</button>
      <button type="button" data-storm>Start rainstorm</button><button type="button" data-clear>Clear overrides</button></div></details>`;
  const get = name => controls.querySelector('[data-' + name + ']');
  const source = get('source'), epochInput = get('epoch'), zone = get('zone'), file = get('file');
  if (origin?.timeZone) zone.add(new Option(origin.timeZoneLabel ?? 'World local time', 'world'));
  const selectedZone = () => zone.value === 'world' ? origin.timeZone : zone.value === 'utc' ? 'UTC' : undefined;
  const status = message => controls.querySelector('output').textContent = message;
  const initialEpoch = Date.now() / 1000 - clock();
  let timeline = {epoch: initialEpoch, frames: [], overrides: []};
  let mode = 'manual', manualClock = false, chosenUtc, poll, request, evaluate;
  loadWeatherModel(signal).then(model => {evaluate = model;}).catch(error => {
    if (!signal.aborted) status(error.message);
  });
  let suggestedUtc = initialEpoch;
  epochInput.value = clockInputValue(suggestedUtc, selectedZone());

  const eventTime = delay => Math.ceil((clock() + delay - 1e-9) * 100) / 100;
  function addOverride(values, delay, clear = false) {
    if (!Number.isFinite(delay) || delay < 0) return status('Enter a nonnegative delay.');
    const time = eventTime(delay);
    timeline.overrides = [...timeline.overrides, {time, values, clear}].sort((a, b) => a.time - b.time);
    status('Override scheduled at ' + time.toFixed(2) + ' s.');
  }
  const applyAt = (time, base = preset()) => {
    const sample = weatherAt(timeline, time + 1e-9, {...clearWeather, ...base});
    sample.derived = evaluate?.(sample.values, sample.utc, origin);
    return sample;
  };
  const current = () => applyAt(clock());
  async function refresh() {
    request?.abort();
    const controller = new AbortController();
    request = controller;
    try {
      const data = await fetchWeather(origin, AbortSignal.any([signal, controller.signal]), chosenUtc);
      if (controller.signal.aborted || signal.aborted || mode !== 'live') return;
      const frames = new Map(timeline.frames.map(frame => [frame.utc, frame]));
      for (const frame of data.frames) frames.set(frame.utc, frame);
      timeline = {...data, frames: [...frames.values()].sort((a, b) => a.utc - b.utc),
        epoch: timeline.epoch, overrides: timeline.overrides};
      const weather = current();
      status(data.source + ' · valid ' + new Date(weather.validUtc * 1000).toISOString());
    } catch (error) {
      if (controller.signal.aborted || signal.aborted) return;
      status('Live weather unavailable. ' + (timeline.frames.length ? 'Holding the last forecast.' : error.message));
    }
  }

  function choose(value) {
    mode = value;
    source.value = value;
    file.hidden = value !== 'pinned';
    clearInterval(poll);
    request?.abort();
    if (mode === 'live') {
      if (chosenUtc === undefined) {
        suggestedUtc = Date.now() / 1000;
        timeline.epoch = suggestedUtc - clock();
        epochInput.value = clockInputValue(suggestedUtc, selectedZone());
      }
      status('Loading GFS weather…');
      refresh();
      poll = setInterval(refresh, 15 * 60 * 1000);
    } else if (mode === 'manual') {
      timeline = {...timeline, frames: []};
      status('Manual weather');
    } else status('Choose a pinned weather file.');
  }
  function loadPinned(input) {
    const data = decodeWeather(input);
    choose('pinned');
    timeline = data;
    chosenUtc = undefined;
    manualClock = true;
    suggestedUtc = data.epoch + clock();
    epochInput.value = clockInputValue(suggestedUtc, selectedZone());
    onClock?.();
    status(data.source + ' · pinned · valid ' + new Date(current().validUtc * 1000).toISOString());
  }
  source.onchange = () => choose(source.value);
  file.querySelector('input').onchange = async event => {
    const selected = event.target.files[0];
    if (!selected) return;
    try {
      const data = JSON.parse(await selected.text());
      if (mode !== 'pinned' || signal.aborted) return;
      loadPinned(data);
    } catch (error) { status(error.message); }
  };
  epochInput.onchange = () => {
    const utc = utcFromClockInput(epochInput.value, selectedZone());
    if (Number.isFinite(utc)) suggestedUtc = utc;
  };
  zone.onchange = () => { epochInput.value = clockInputValue(suggestedUtc, selectedZone()); };
  get('clock').onclick = () => {
    const utc = utcFromClockInput(epochInput.value, selectedZone());
    if (!Number.isFinite(utc)) return status('Enter a valid date and time in the selected zone.');
    chosenUtc = utc;
    timeline.epoch = utc - clock();
    manualClock = true;
    onClock?.();
    status('Simulation UTC set to ' + new Date(utc * 1000).toISOString());
    if (mode === 'live') refresh();
  };
  get('apply').onclick = () => {
    const values = {}, selected = current().values;
    const read = name => get(name).valueAsNumber;
    if (Number.isFinite(read('wind')) || Number.isFinite(read('direction'))) {
      const speed = Math.max(0, Number.isFinite(read('wind')) ? read('wind') / 1.943844 : Math.hypot(selected.east, selected.north));
      const direction = Number.isFinite(read('direction')) ? read('direction') : Math.atan2(-selected.east, -selected.north) * 180 / Math.PI;
      Object.assign(values, windComponents(speed, direction));
    }
    for (const field of ['rain', 'snow']) if (Number.isFinite(read(field))) values[field] = Math.max(0, read(field));
    if (Number.isFinite(read('temperature'))) values.kelvin = Math.max(.01, 273.15 + read('temperature'));
    if (Object.keys(values).length) addOverride(values, read('delay'));
  };
  get('storm').onclick = () => addOverride({rain: 18, snow: 0, low: 1, middle: .85, high: .7}, get('delay').valueAsNumber);
  get('clear').onclick = () => {
    addOverride({}, 0, true);
    status('Weather overrides cleared.');
  };
  get('pin').onclick = () => {
    const data = {...timeline, version: 1, source: timeline.frames.length ? timeline.source : 'Manual weather',
      frames: timeline.frames.length ? timeline.frames : [{utc: timeline.epoch, values: {...clearWeather, ...preset()}}]};
    const url = URL.createObjectURL(new Blob([JSON.stringify(data)], {type: 'application/json'}));
    const link = document.createElement('a');
    link.href = url;
    link.download = 'rumoca-weather.json';
    link.click();
    setTimeout(() => URL.revokeObjectURL(url), 1000);
  };
  signal.addEventListener('abort', () => { clearInterval(poll); request?.abort(); }, {once: true});
  if (!origin) source.querySelector('option[value="live"]').disabled = true;
  return {applyAt, loadPinned, setMode: choose, override: values => addOverride(values, 0), get mode() {return mode;},
    get epoch() {return timeline.epoch;}, get hasClock() {return manualClock || mode === 'live';},
    get controlled() {return mode !== 'manual' || timeline.overrides.length > 0;}};
}
