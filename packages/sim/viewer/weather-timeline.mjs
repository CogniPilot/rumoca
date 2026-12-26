// Weather inputs use SI except precipitation rate (millimetres of water per hour).
export const weatherFields = ['east', 'north', 'kelvin', 'rain', 'snow', 'low', 'middle', 'high'];
export const clearWeather = Object.freeze({east: 0, north: 0, kelvin: 288.15, rain: 0, snow: 0, low: 0, middle: 0, high: 0});

function checkedFields(values, partial = false) {
  if (!values || typeof values !== 'object' || Array.isArray(values)) throw new Error('Expected weather fields.');
  const fields = partial ? Object.keys(values) : weatherFields;
  for (const name of fields) {
    const value = values[name];
    if (!weatherFields.includes(name) || !Number.isFinite(value) ||
        (['rain', 'snow'].includes(name) && value < 0) ||
        (['low', 'middle', 'high'].includes(name) && (value < 0 || value > 1)) ||
        (name === 'kelvin' && value <= 0)) throw new Error('Invalid weather field ' + name + '.');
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

export function weatherAt(timeline, time, base) {
  const utc = timeline.epoch + time;
  const frames = timeline.frames;
  let current = frames[0];
  let next = Infinity;
  for (const frame of frames) {
    if (frame.utc <= utc) current = frame;
    else if (frame !== current) {
      next = frame.utc - timeline.epoch;
      break;
    }
  }
  const original = current?.values ?? base;
  let values = {...original};
  for (const event of timeline.overrides) {
    if (event.time > time) {
      next = Math.min(next, event.time);
      break;
    }
    if (event.clear) values = {...original};
    Object.assign(values, event.values);
  }
  return {values, next, clouds: current?.clouds, validUtc: current?.utc, utc};
}

export function windComponents(speed, fromDegrees) {
  const bearing = fromDegrees * Math.PI / 180;
  return {east: -speed * Math.sin(bearing), north: -speed * Math.cos(bearing)};
}
