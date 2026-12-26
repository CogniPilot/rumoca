import test from 'node:test';
import assert from 'node:assert/strict';
import {clearWeather, decodeWeather, weatherAt} from '../viewer/weather-timeline.mjs';

test('pinned weather replays valid-time changes and timed overrides', () => {
  const snapshot = decodeWeather({version: 1, source: 'Recorded forecast', epoch: 100,
    frames: [
      {utc: 100, values: {...clearWeather, east: 4}},
      {utc: 110, values: {...clearWeather, east: -4, snow: 1}},
    ],
    overrides: [
      {time: 3, values: {rain: 18}},
      {time: 5, clear: true, values: {}},
    ]});
  const run = () => [0, 3, 5, 10, 30].map(time => weatherAt(snapshot, time, clearWeather));
  const values = run();
  assert.deepEqual(values, run());
  assert.deepEqual(values.map(state => state.next), [3, 5, 10, Infinity, Infinity]);
  assert.deepEqual(values.map(({values}) => [values.east, values.rain, values.snow]),
    [[4, 0, 0], [4, 18, 0], [4, 0, 0], [-4, 0, 1], [-4, 0, 1]]);
});

test('weather files reject missing and out-of-order observations', () => {
  assert.throws(() => decodeWeather({version: 1, frames: [{utc: 100, values: {rain: 1}}]}), /Invalid weather field/);
  assert.throws(() => decodeWeather({version: 1, frames: [{utc: 100, values: clearWeather},
    {utc: 99, values: clearWeather}]}), /must increase/);
});
