import {conditions,ForecastClock,forecastForm,ForecastMode,forecastText as text,OverrideTime} from './gui-actions.mjs';
import {mountFields,numericFields} from './gui-form.mjs';
import {clearWeather, decodeWeather, forecastEdit, sampleWind, weatherAt, windSettings} from './weather-timeline.mjs';
import {fetchWeather} from './weather-provider.mjs';
import {loadWeatherModel} from './weather-model.mjs';
import {clockInputValue, utcFromClockInput} from './weather-clock.mjs';

export function mountWeatherSettings(root, {origin, signal, clock, model, preset = () => clearWeather, overrides, onClock, redraw=()=>{}, night=()=>true}) {
  const controls = root.querySelector('.weather-controls');
  const get=mountFields(controls,forecastForm);
  const source=get('source'), epochInput=get('epoch'), zone=get('zone'), file=get('file');
  const manual=source.value;
  get('status').className='weather-status';
  if (origin?.timeZone) zone.add(new Option(origin.timeZoneLabel ?? text.worldTime, 'world'));
  const selectedZone = () => zone.value === 'world' ? origin.timeZone : zone.value === 'utc' ? 'UTC' : undefined;
  function status(message, values) {
    get('status').textContent = values ? message.replace(/{(\w+)}/g, (_,key)=>values[key]) : message;
  }
  let suggestedUtc = Date.now()/1000;
  const {epoch:initialEpoch} = ForecastClock({utc:suggestedUtc,seconds:clock()});
  let timeline = {epoch: initialEpoch, frames: [], overrides: []};
  let mode = manual, manualClock = false, chosenUtc, poll, request, evaluate=model;
  if(!evaluate) loadWeatherModel(signal,redraw,status).then(model => {evaluate = model; redraw();}).catch(error => {
    if (!signal.aborted) status(error.message);
  });
  epochInput.value = clockInputValue(suggestedUtc, selectedZone());

  function policy(value=mode) {
    const last = timeline.overrides.at(-1);
    return ForecastMode({
      live:Number(value==='live'), pinned:Number(value==='pinned'), hasOrigin:Number(!!origin),
      clockSet:Number(manualClock), chosenUtc:Number(chosenUtc!==undefined),
      editCount:timeline.overrides.length, clears:Number(!!last?.clear),
      changes:last?.clear ? Object.keys(last.values).length : 0,
      elapsed:clock(), lastDue:last?.time ?? 0,
    });
  }

  function addOverride(values, delay, clear = false) {
    const {due:time,accepted} = OverrideTime({elapsed:clock(),delaySeconds:delay});
    if (!Number.isFinite(delay) || !accepted) return status(text.invalidDelay);
    timeline.overrides = [...timeline.overrides, {time, values, clear}].sort((a, b) => a.time - b.time);
    redraw();
    status(text.scheduled, {time:time.toFixed(text.delayPrecision)});
  }
  const applyAt = (time, base = preset(), observer, fluctuate = true) => {
    const {sampleTime} = ForecastClock({utc:timeline.epoch,seconds:time});
    const sample = weatherAt(timeline, sampleTime, base, overrides);
    if (fluctuate && origin?.gustiness) {
      Object.assign(sample.values,sampleWind(sample.values,time,origin.gustiness));
    }
    sample.derived = evaluate?.(sample.values, sample.utc, origin, night(), observer);
    return sample;
  };
  const current = () => applyAt(clock(),preset(),undefined,false);
  async function refresh() {
    request?.abort();
    const controller = new AbortController();
    request = controller;
    try {
      const data = await fetchWeather(origin, AbortSignal.any([signal, controller.signal]), chosenUtc);
      if (controller.signal.aborted || signal.aborted || !policy().fetch) return;
      const frames = new Map(timeline.frames.map(frame => [frame.utc, frame]));
      for (const frame of data.frames) frames.set(frame.utc, frame);
      timeline = {...data, frames: [...frames.values()].sort((a, b) => a.utc - b.utc),
        epoch: timeline.epoch, overrides: timeline.overrides};
      onClock?.();
      const weather = current();
      status(text.liveStatus,{source:data.source,utc:new Date(weather.validUtc*1000).toISOString()});
    } catch (error) {
      if (controller.signal.aborted || signal.aborted) return;
      status(text.unavailable,{reason:timeline.frames.length ? text.holding : error.message});
    }
  }

  function choose(value) {
    const next = policy(value);
    mode = source.value = next.manual ? manual : value;
    file.closest('label').hidden = !next.showFile;
    clearInterval(poll);
    request?.abort();
    if (next.fetch) {
      if (next.syncClock) {
        suggestedUtc = Date.now() / 1000;
        timeline.epoch = ForecastClock({utc:suggestedUtc,seconds:clock()}).epoch;
        epochInput.value = clockInputValue(suggestedUtc, selectedZone());
      }
      status(text.loading);
      refresh();
      poll = setInterval(refresh, next.pollMs);
    } else if (next.manual) {
      timeline = {...timeline, frames: []};
      status(text.manualStatus);
    } else status(text.chooseFile);
  }
  function loadPinned(input) {
    const data = decodeWeather(input);
    choose('pinned');
    timeline = data;
    chosenUtc = undefined;
    manualClock = true;
    suggestedUtc = weatherAt(data,clock()).utc;
    epochInput.value = clockInputValue(suggestedUtc, selectedZone());
    onClock?.();
    status(text.fileStatus,{source:data.source,utc:new Date(current().validUtc*1000).toISOString()});
  }
  source.onchange = () => choose(source.value);
  file.onchange = async event => {
    const selected = event.target.files[0];
    if (!selected) return;
    try {
      const data = JSON.parse(await selected.text());
      if (signal.aborted || !policy().showFile) return;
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
    if (!Number.isFinite(utc)) return status(text.invalidClock);
    chosenUtc = utc;
    timeline.epoch = ForecastClock({utc,seconds:clock()}).epoch;
    manualClock = true;
    onClock?.();
    status(text.clockStatus,{utc:new Date(utc*1000).toISOString()});
    if (policy().fetch) refresh();
  };
  get('apply').onclick = () => {
    const {speed,direction,...values}=numericFields(forecastForm,name=>get(name).valueAsNumber);
    if (speed!==undefined || direction!==undefined) {
      Object.assign(values,windSettings(current().values,speed ?? 'site',direction ?? 'site'));
    }
    if (Object.keys(values).length) addOverride(values,get('delay').valueAsNumber);
  };
  get('storm').onclick = () => addOverride(conditions.storm,get('delay').valueAsNumber);
  get('clear').onclick = () => {
    const elapsed=clock();
    timeline.overrides=timeline.overrides.filter(row=>forecastEdit(row,elapsed).active);
    for(const field of forecastForm)if(field.kind==='number')get(field.control).value=field.initialValue??'';
    addOverride({}, 0, true);
    status(text.cleared);
  };
  get('pin').onclick = () => {
    const data = {...timeline, version: 1, source: timeline.frames.length ? timeline.source : text.manualStatus,
      frames: timeline.frames.length ? timeline.frames : [{utc: timeline.epoch, values: {...clearWeather, ...preset()}}]};
    const url = URL.createObjectURL(new Blob([JSON.stringify(data)], {type: 'application/json'}));
    const link = document.createElement('a');
    link.href = url;
    link.download = 'rumoca-weather.json';
    link.click();
    setTimeout(() => URL.revokeObjectURL(url), 1000);
  };
  signal.addEventListener('abort', () => { clearInterval(poll); request?.abort(); }, {once: true});
  source.querySelector('option[value="live"]').disabled = !policy('live').fetch;
  file.closest('label').hidden = !policy().showFile;
  return {applyAt, loadPinned, setMode: choose, override: values => addOverride(values, 0), get mode() {return mode;},
    get epoch() {return timeline.epoch;}, get hasClock() {return !!policy().hasClock;},
    get controlled() {return !!policy().controlled;}};
}
