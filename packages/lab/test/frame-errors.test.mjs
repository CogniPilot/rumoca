import assert from 'node:assert/strict';
import {readFileSync, readdirSync} from 'node:fs';
import test, {beforeEach} from 'node:test';
import {guardedFrame, showPageError} from '../viewer/frame-errors.mjs';
import {trainingPlaybackView} from '../viewer/training-replay.mjs';

// Enough of a page to read what it shows, and an animation clock the test turns.
class Element extends EventTarget {
  children = []; dataset = {}; style = {}; attributes = {}; hidden = false; textContent = ''; focused = false;
  constructor(id) { super(); this.id = id; }
  append(...nodes) { this.children.push(...nodes); }
  setAttribute(name, value) { this.attributes[name] = value; }
  removeAttribute(name) { delete this.attributes[name]; }
  focus() { this.focused = true; }
  closest() { return this; }
  querySelectorAll() { return []; }
  getBoundingClientRect() { return {x: 0, y: 0, width: 10, height: 10}; }
}
let elements, body, callbacks, logged;
function page(...ids) {
  elements = Object.fromEntries(ids.map(id => [id, new Element(id)]));
}
function turn(now = 0) {
  const due = callbacks;
  callbacks = new Map();
  for (const callback of due.values()) callback(now);
}
const find = id => elements[id] ?? body.children.find(node => node.id === id) ?? null;
beforeEach(() => {
  page();
  body = new Element('body');
  callbacks = new Map();
  logged = [];
  let next = 0;
  Object.assign(globalThis, {
    document: {body, getElementById: find, createElement: () => new Element(), querySelector: () => new Element('header')},
    requestAnimationFrame: callback => { callbacks.set(++next, callback); return next; },
    cancelAnimationFrame: id => callbacks.delete(id),
    location: {reloads: 0, reload() { this.reloads++; }},
  });
  console.error = error => logged.push(error);
});
const panelText = () => find('pageError')?.children.map(node => node.textContent);

test('a frame that throws is the last one, and its error is shown', () => {
  let drawn = 0;
  const tick = guardedFrame(() => {
    drawn++;
    requestAnimationFrame(tick);
    if (drawn === 3) throw new Error('no vane');
  });
  requestAnimationFrame(tick);
  for (let i = 0; i < 10; i++) turn();
  assert.equal(drawn, 3);
  assert.equal(callbacks.size, 0, 'nothing is asked for after the failure');
  assert.deepEqual(panelText(), ['The simulator stopped', 'no vane', 'Reload']);
  assert.equal(find('pageError').attributes.role, 'alert');
  assert.equal(logged.length, 1);
});

test('the reload button reloads, and nothing reloads by itself', () => {
  guardedFrame(() => { throw new Error('lost'); })(0);
  const button = find('pageError').children.at(-1);
  assert.ok(button.focused);
  assert.equal(location.reloads, 0);
  button.onclick();
  assert.equal(location.reloads, 1);
});

test('a page with a start screen shows the error there, also after it started', () => {
  page('startupScreen', 'startupTitle', 'startupStatus', 'startupProgress', 'startupRetry');
  elements.startupScreen.hidden = elements.startupRetry.hidden = true;
  showPageError(new Error('no wind'));
  assert.equal(elements.startupScreen.hidden, false);
  assert.equal(elements.startupTitle.textContent, 'The simulator stopped');
  assert.equal(elements.startupStatus.textContent, 'no wind');
  assert.equal(elements.startupProgress.hidden, true);
  assert.equal(elements.startupRetry.hidden, false);
  assert.equal(find('pageError'), null);
});

test('a failed start also hides the percentage beside the progress bar', () => {
  page('startupScreen', 'startupTitle', 'startupStatus', 'startupProgress', 'startupMeter', 'startupRetry');
  showPageError(new Error('missing player'));
  assert.equal(elements.startupMeter.hidden, true);
});

test('a part of a page leaves the start screen alone, and the first error stays', () => {
  page('startupScreen');
  elements.startupScreen.hidden = true;
  showPageError(new Error('first'), {title: 'The replay stopped', part: true});
  showPageError(new Error('second'), {part: true});
  assert.equal(elements.startupScreen.hidden, true);
  assert.deepEqual(panelText(), ['The replay stopped', 'first', 'Reload']);
  assert.equal(logged.length, 2, 'the console has both');
});

test('a training replay whose view fails stops and says so', () => {
  const playback = new Element('playback'), choice = new Element('replay');
  playback.querySelector = () => choice;
  const abort = new AbortController();
  const shown = [];
  const view = trainingPlaybackView({frames(data) {
    if (data.recorded) throw new Error('no skin');
    shown.push(data);
  }, focus() {}}, playback, abort.signal, count => Array.from({length: count}, (_, i) => i));
  for (let i = 0; i < 40; i++) view.frames({phase: 'run', frames: [new Float32Array(4)], batchSeconds: i * .1});
  assert.equal(choice.disabled, false, 'there is something to replay');
  playback.value = 'replay';
  playback.dispatchEvent(new Event('change'));
  assert.equal(callbacks.size, 1);
  turn(1000);
  turn(1100);
  assert.deepEqual(panelText(), ['The replay stopped', 'no skin', 'Reload']);
  assert.equal(callbacks.size, 0);
});

// Every loop, also those that need a browser to run: what a page passes to
// requestAnimationFrame is a guarded frame of the same file.
const viewer = new URL('../viewer/', import.meta.url);
const sources = readdirSync(viewer, {recursive: true}).filter(name => name.endsWith('.mjs') && !name.startsWith('vendor'))
  .map(name => [name, readFileSync(new URL(name, viewer), 'utf8')])
  .filter(([, text]) => text.includes('requestAnimationFrame('));
assert.ok(sources.length > 10, 'the viewer has its loops');
for (const [name, text] of sources) {
  test(name + ' guards its animation frames', () => {
    for (const [, callback] of text.matchAll(/requestAnimationFrame\(([^;]{0,40})/g)) {
      const id = /^([\w$]+)\)/.exec(callback)?.[1];
      assert.ok(id && new RegExp('\\b' + id + ' ?= ?guardedFrame\\(').test(text), 'not guarded: requestAnimationFrame(' + callback);
    }
  });
}
