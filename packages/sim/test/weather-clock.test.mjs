import test from 'node:test';
import assert from 'node:assert/strict';
import {clockInputValue, utcFromClockInput} from '../viewer/weather-clock.mjs';

const utc = value => Date.parse(value) / 1000;
const maine = 'America/New_York';

test('the same UTC instant is editable in UTC and in world local time', () => {
  const instant = utc('2026-07-17T18:45:00Z');
  assert.equal(clockInputValue(instant, 'UTC'), '2026-07-17T18:45');
  assert.equal(clockInputValue(instant, maine), '2026-07-17T14:45');
  assert.equal(utcFromClockInput('2026-07-17T14:45', maine), instant);
  assert.equal(utcFromClockInput('2026-12-25T14:45', maine), utc('2026-12-25T19:45:00Z'));
});

test('a skipped daylight-saving time is rejected and a repeated time chooses the earlier occurrence', () => {
  assert.ok(Number.isNaN(utcFromClockInput('2026-03-08T02:30', maine)));
  assert.equal(utcFromClockInput('2026-11-01T01:30', maine), utc('2026-11-01T05:30:00Z'));
});
