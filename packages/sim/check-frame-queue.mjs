import assert from 'node:assert/strict';
import {createRequire} from 'node:module';
import {requireWebGL2} from './webgl-probe.mjs';

// A page must not queue frames the GPU has not drawn. Each page is opened, then
// told that no frame it submits is finished: it may submit only the frames its
// queue allows, while its animation callbacks go on. Told that they are finished,
// it must draw again. The first frames may take a software renderer half a minute
// each, so a page has to finish some before the check begins. (The empty world's
// Modelica viewport has test/modelica-viewport.test.mjs, because only the preview
// server has its shader.)
//
//   node packages/sim/check-frame-queue.mjs SIM_URL [PAGE,...]
const [trial, chosen] = process.argv.slice(2);
if (!trial) throw new Error('Usage: PLAYWRIGHT_MODULE=... node packages/sim/check-frame-queue.mjs SIM_URL [PAGE,...]');
const pages = {
  // The address names a boat: without one the page asks for a system, and waits.
  sailing: {path: './ocean.html?boat=Hobie16', started: () => {
    const shown = id => !document.getElementById(id).hidden, status = document.getElementById('startupStatus').textContent;
    if (document.getElementById('vehiclePicker').open) throw new Error('the page asks for a system instead of starting');
    if (shown('startupRetry')) throw new Error('the page did not start: ' + status);
    return !shown('startupScreen');
  }},
  // Only a server given the Bevy module offers this page: ask for it by name.
  'bevy-ocean': {path: './bevy-ocean.html?control=whaler', started: () => document.body.dataset.ready === 'true', optional: true},
  onrt: {path: './onrt.html', started: () => window.frameCheck.drawn > 0},
};
const names = chosen?.split(',') ?? Object.keys(pages).filter(name => !pages[name].optional);
for (const name of names) assert.ok(pages[name], 'unknown page ' + name);

// Runs before the page's own scripts.
function observe() {
  const check = window.frameCheck = {stalled: false, callbacks: 0, drawn: 0, finished: 0};
  // Whether the current animation callback has drawn to the page.
  let counted = false;
  const draws = () => {
    if (!counted) check.drawn++;
    counted = true;
  };
  const request = window.requestAnimationFrame.bind(window);
  request(function next() {
    check.callbacks++;
    counted = false;
    request(next);
  });

  const gl = WebGL2RenderingContext.prototype;
  for (const name of ['drawArrays', 'drawElements', 'drawArraysInstanced', 'drawElementsInstanced']) {
    const draw = gl[name];
    gl[name] = function(...args) {
      if (this.canvas.isConnected && !this.getParameter(this.DRAW_FRAMEBUFFER_BINDING)) draws();
      return draw.apply(this, args);
    };
  }
  const wait = gl.clientWaitSync;
  gl.clientWaitSync = function(...args) {
    if (check.stalled) return this.TIMEOUT_EXPIRED;
    const status = wait.apply(this, args);
    if (this.canvas.isConnected && status !== this.TIMEOUT_EXPIRED) check.finished++;
    return status;
  };

  if (!window.GPUQueue) return;
  const {submit, onSubmittedWorkDone} = GPUQueue.prototype;
  GPUQueue.prototype.submit = function(...args) { draws(); return submit.apply(this, args); };
  const held = [];
  GPUQueue.prototype.onSubmittedWorkDone = function() {
    const done = onSubmittedWorkDone.call(this);
    done.then(() => { check.finished++; }, () => {});
    return check.stalled ? new Promise(resolve => held.push(resolve)).then(() => done) : done;
  };
  check.resume = () => { for (const resolve of held.splice(0)) resolve(); };
}

const {chromium} = createRequire(import.meta.url)(process.env.PLAYWRIGHT_MODULE ?? 'playwright-core');
const browser = await chromium.launch({
  executablePath: process.env.PLAYWRIGHT_CHROMIUM_EXECUTABLE,
  args: (process.env.PLAYWRIGHT_CHROMIUM_ARGS ?? '').split(' ').filter(Boolean),
});
const failures = [];
try {
  await requireWebGL2(browser);
  for (const name of names) {
    const context = await browser.newContext({ignoreHTTPSErrors: true, viewport: {width: 480, height: 320}});
    const page = await context.newPage(), errors = [];
    page.on('pageerror', error => errors.push(error.message));
    try {
      await page.addInitScript(observe);
      await page.goto(new URL(pages[name].path, trial).href);
      // As long as check-static gives an ocean start: a software renderer compiles its shaders on the CPU.
      await page.waitForFunction(pages[name].started, null, {timeout: 400000, polling: 250});
      const state = () => page.evaluate(() => ({callbacks: window.frameCheck.callbacks, drawn: window.frameCheck.drawn, at: performance.now()}));
      const started = await state();
      await page.waitForFunction(() => window.frameCheck.finished >= 4, null, {timeout: 300000, polling: 50});
      console.log(name + ': four frames finished ' + ((await state()).at - started.at).toFixed(0) + ' ms after the start');
      await page.evaluate(() => { window.frameCheck.stalled = true; });
      const before = await state();
      await page.waitForFunction(from => window.frameCheck.callbacks >= from + 20, before.callbacks, {timeout: 180000, polling: 50});
      const after = await state(), drawn = after.drawn - before.drawn, seconds = (after.at - before.at) / 1000;
      // Two frames may wait, and one more after every ten seconds in which none finished.
      const allowed = 2 + Math.floor(seconds / 10);
      console.log(name + ': ' + drawn + ' frames drawn in 20 callbacks (' + seconds.toFixed(1) + ' s) with none finished; ' + allowed + ' allowed');
      assert.ok(drawn <= allowed, name + ' queued ' + drawn + ' frames the GPU had not drawn; ' + allowed + ' allowed');
      await page.evaluate(() => { window.frameCheck.stalled = false; window.frameCheck.resume?.(); });
      await page.waitForFunction(from => window.frameCheck.drawn >= from + 3, after.drawn, {timeout: 60000, polling: 50});
      console.log(name + ': three more frames ' + ((await state()).at - after.at).toFixed(0) + ' ms after frames could finish again');
      assert.deepEqual(errors, []);
    } catch (error) {
      failures.push(name + ': ' + error.message + (errors.length ? '\n  page errors: ' + errors.join('; ') : ''));
    } finally {
      await context.close();
    }
  }
} finally {
  await browser.close();
}
if (failures.length) throw new Error(failures.join('\n'));
console.log('Frame queue check passed: ' + names.join(', ') + '.');
