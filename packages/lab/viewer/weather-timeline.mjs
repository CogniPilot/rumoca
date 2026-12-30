import {ForecastEdit,ForecastFields,ForecastFrame,ForecastSource,WindSample,WindSetting} from './gui-actions.mjs';

// File observations use SI except precipitation, in millimetres of water per hour.
export function siteAt(epoch, seconds, {east=0,north=0,low=0,visibility=0,altitudeDatum=0,...preset} = {}) {
  const {utc,...values} = ForecastSource({epoch,seconds,siteEast:east,siteNorth:north,
    siteCover:low,siteVisibility:visibility,altitudeDatum});
  return {utc,values:{...values,...preset}};
}

export const clearWeather = Object.freeze(siteAt(0,0).values);
export const weatherFields = Object.freeze(Object.keys(clearWeather));

function checkedFields(values, partial = false) {
  if (!values || typeof values !== 'object' || Array.isArray(values)) throw new Error('Expected weather fields.');
  if (!partial) values = {hail:clearWeather.hail, visibility:clearWeather.visibility, ...values};
  const fields = partial ? Object.keys(values) : weatherFields;
  const valid = ForecastFields({...clearWeather,...values});
  for (const name of fields) {
    if (!weatherFields.includes(name) || !Number.isFinite(values[name]) || valid[name+'Valid'] === 0)
      throw new Error('Invalid weather field ' + name + '.');
  }
  return Object.fromEntries(fields.map(name => [name, values[name]]));
}

function checkedClouds(clouds) {
  if (!clouds) return undefined;
  const {width, height, cells} = clouds;
  if (width !== 360 || height !== 181 || typeof cells !== 'string' ||
      cells.length !== 4 * Math.ceil(width * height / 3) || atob(cells).length !== width * height) {
    throw new Error('Invalid global cloud grid.');
  }
  return {width, height, cells};
}

export function decodeWeather(data) {
  if (data?.version !== 1 || !Array.isArray(data.frames) || !data.frames.length) {
    throw new Error('Expected a Rumoca weather file with version 1 and at least one frame.');
  }
  let previous = -Infinity;
  const frames = data.frames.map(frame => {
    if (!Number.isFinite(frame.utc) || frame.utc <= previous) throw new Error('Weather frame UTC values must increase.');
    previous = frame.utc;
    return {utc: frame.utc, values: checkedFields(frame.values), clouds: checkedClouds(frame.clouds)};
  });
  const overrides = (data.overrides ?? []).map(event => {
    if (!Number.isFinite(event.time) || event.time < 0) throw new Error('Invalid override simulation time.');
    return {time: event.time, clear: event.clear === true, values: checkedFields(event.values, true)};
  }).sort((a, b) => a.time - b.time);
  const epoch = data.epoch ?? frames[0].utc;
  if (!Number.isFinite(epoch)) throw new Error('Invalid weather epoch.');
  return {version: 1, source: String(data.source ?? 'Weather file'), epoch, frames, overrides};
}

export function forecastEdit(event, elapsed, observationDue = Infinity) {
  return ForecastEdit({elapsed,scheduled:event.time,clear:Number(!!event.clear),observationDue});
}

export function weatherAt(timeline, time, base, settings) {
  const {epoch,frames,overrides} = timeline;
  const {utc,values:site} = siteAt(epoch,time,base);
  let current, next = Infinity;
  for (const frame of frames) {
    const sample = ForecastFrame({epoch,utc,validUtc:frame.utc,first:Number(!current)});
    if (!sample.current) {
      next = sample.nextTime;
      break;
    }
    current = frame;
  }
  const source = current?.values ?? site;
  const original = settings ? {...source,...settings(source)} : source;
  let values = {...original};
  for (const event of overrides) {
    const edit = forecastEdit(event,time,next);
    if (!edit.active) {
      next = edit.nextTime;
      break;
    }
    if (edit.restore) values = {...original};
    Object.assign(values, event.values);
  }
  return {values, next, clouds: current?.clouds, validUtc: current?.utc, utc};
}

export function sampleWind({east,north}, seconds, gustiness) {
  const {windEast,windNorth}=WindSample({east,north,seconds,gustiness});
  return {east:windEast,north:windNorth};
}

export function windComponents(speed, fromDegrees) {
  return windSettings({east:0,north:0},speed,fromDegrees);
}

export function windSettings({east,north}, speed, from) {
  const {windEast,windNorth}=WindSetting({
    east,north, speed:speed==='site'?0:Number(speed), direction:from==='site'?0:Number(from),
    changeSpeed:Number(speed!=='site'), changeDirection:Number(from!=='site'),
  });
  return {east:windEast,north:windNorth};
}
