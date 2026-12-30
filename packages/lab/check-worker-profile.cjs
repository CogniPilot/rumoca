const assert = require('node:assert/strict');
const {createServer} = require('node:http');
const {readFileSync} = require('node:fs');
const {join} = require('node:path');
const {chromium} = require(process.env.PLAYWRIGHT_MODULE ?? 'playwright');

async function checkPanel(page) {
  const panel = await page.evaluate(async () => {
    const {createPerformancePanel,performanceHud} = await import('./performance-hud.mjs');
    const root = createPerformancePanel(), opener = document.createElement('button'), stop = new AbortController();
    document.body.append(opener, root);
    const hud = performanceHud(root, {signal:stop.signal,buttons:[opener],targetMs:10,simulationRate:()=>2,
      state:()=>({running:true}),network:()=>({}),mode:'Test',onToggle(){}});
    opener.click();
    const endMs = performance.now(), startMs = endMs-20;
    hud.physics({steps:2,serviceMs:10,wallMs:12,endMs});
    hud.render({type:'render-work',startMs,endMs,durationMs:12,waveFieldMs:3,inlinePhysicsMs:3,networkFrameMs:8,
      stages:[{name:'simulation and inputs',wallMs:4},{name:'Scene draw',wallMs:6},{name:'bow spray',wallMs:1}]});
    hud.frame({startMs,endMs,gapMs:20,deadlineLateMs:7,missedSlots:2,time:1});
    const get = selector => root.querySelector(selector);
    get('[data-freeze]').click();
    const width = phase => parseFloat(get('.frame-segments .timing-'+phase).style.width);
    const values = {widths:['input','solve','waves','io','other'].map(width), deadlines:hud.snapshot().deadlines};
    stop.abort();
    root.remove();
    opener.remove();
    return values;
  });
  assert.deepEqual(panel.widths, [0,8.333,33.333,50,8.333]);
  assert.deepEqual(panel.deadlines.render, {samples:1,late:1,worstMsOver:3,targetMs:10,graceMs:4,missedSlots:2});
  assert.deepEqual(panel.deadlines.physicsService, {samples:1,late:0,worstMsOver:0});
  assert.deepEqual(panel.deadlines.physicsRoundTrip, {samples:1,late:1,worstMsOver:2});
}

async function main() {
  const actions = readFileSync(join(__dirname, 'viewer/gui-actions.mjs'), 'utf8');
  const profile = readFileSync(join(__dirname, 'viewer/worker-profile.mjs'), 'utf8');
  const hud = readFileSync(join(__dirname, 'viewer/performance-hud.mjs'), 'utf8');
  const worker = `
    import {beginWorkerJob,createProfiledWorker} from './worker-profile.mjs';
    self.onmessage = async ({data}) => {
      if (data.nest) {
        const child = createProfiledWorker('./worker.mjs', 'Solver');
        child.postMessage({budget: 10});
        return;
      }
      if (!('budget' in data)) throw Error('Unexpected application message');
      const job = beginWorkerJob('Advance', data.budget, {wallClock: data.wallClock});
      await new Promise(resolve => setTimeout(resolve, 20));
      job?.phase('Custom model operation', 'solve');
      job?.phase('Legacy phase');
      job?.phase('Future phase', 'unknown');
      job?.finish();
      postMessage('done');
    };`;
  const server = createServer((req, res) => {
    const payload = {'/gui-actions.mjs': actions, '/worker-profile.mjs': profile, '/performance-hud.mjs': hud, '/worker.mjs': worker}[req.url.split('?')[0]];
    res.setHeader('Content-Type', payload ? 'text/javascript' : 'text/html');
    res.end(payload ?? '<title>Worker profiling</title>');
  });
  await new Promise(resolve => server.listen(0, '127.0.0.1', resolve));
  try {
    const browser = await chromium.launch({executablePath: process.env.PLAYWRIGHT_CHROMIUM_EXECUTABLE});
    try {
      const page = await browser.newPage();
      await page.goto('http://127.0.0.1:' + server.address().port);
      await page.evaluate(async () => {
        const {createProfiledWorker, workerSnapshot, watchWorkers, clearWorkerSamples} = await import('./worker-profile.mjs');
        Object.assign(window, {workerSnapshot, clearWorkerSamples, watchWorkers});
        window.stopWatching = watchWorkers();
        const otherRevision = await import('./worker-profile.mjs?v=second');
        window.workers = Array.from({length: 6}, (_, i) => {
          const worker = (i % 2 ? otherRevision.createProfiledWorker : createProfiledWorker)('./worker.mjs', 'Pool');
          worker.postMessage({budget: i + 1, wallClock: i === 5});
          return worker;
        });
        workers[0].postMessage({nest: true});
      });
      await page.waitForFunction(() => workerSnapshot().length === 7 && workerSnapshot().every(row => row.last));
      // Count deadlines over a minute. The nested worker can take seconds to start on a busy runner.
      const rows = await page.evaluate(() => workerSnapshot(undefined, 0, 60000));
      assert.equal(new Set(rows.map(row => row.id)).size, 7);
      for (const row of rows) {
        const budget = row.id.includes('/') ? 10 : Number(row.id.split('#')[1]);
        assert.equal(row.last.budgetMs, budget);
        assert.equal(row.late, 1);
        assert.deepEqual(row.last.phases.map(([name, , category]) => [name, category]), [
          ['Custom model operation', 'solve'], ['Legacy phase', 'other'], ['Future phase', 'other']
        ]);
      }
      const accelerated = await page.evaluate(at => workerSnapshot(at, 0, 60000, 20),
        Math.max(...rows.map(row => row.last.end)));
      for (const row of rows) {
        const scaled = accelerated.find(candidate => candidate.id === row.id);
        const rate = row.last.wallClock ? 1 : 20;
        assert.equal(scaled.last.budgetMs, row.last.budgetMs / rate);
        assert.equal(scaled.peakRatio, (row.last.end - row.last.start) / scaled.last.budgetMs);
        assert.equal(scaled.late, 1);
      }
      // A slower absolute job with a generous deadline should win live, but the
      // earlier job with the tighter deadline should remain the window's worst.
      // The windows are measured from the recorded task times, so a slow runner
      // cannot move a task out of them.
      const firstTask = rows[1].last;
      await page.evaluate(() => workers[1].postMessage({budget: 1000}));
      await page.waitForFunction(() => workerSnapshot()[1].last.budgetMs === 1000);
      const {worst, peak} = await page.evaluate(first => {
        const at = workerSnapshot()[1].last.end, span = at - first.end + 1000;
        return {
          worst: [workerSnapshot(at, span)[1].job?.budgetMs, workerSnapshot(at + span + 1, span)[1].job?.budgetMs ?? null],
          peak: [workerSnapshot(at, 0, span)[1].peakRatio, workerSnapshot(at + span + 1, 0, span)[1].peakRatio,
            workerSnapshot(at + span + 1, 0, 5 * span)[1].peakRatio],
        };
      }, firstTask);
      assert.deepEqual(worst, [2, null]);
      assert.deepEqual(peak, [(firstTask.end - firstTask.start) / firstTask.budgetMs, 0,
        (firstTask.end - firstTask.start) / firstTask.budgetMs]);
      assert(rows.every(row => row.idle === false));
      assert.equal(await page.evaluate(async () => {
        const {createProfiledWorker} = await import('./worker-profile.mjs');
        const waiting = createProfiledWorker('./worker.mjs', 'Waiting');
        const idle = workerSnapshot().find(row => row.id === 'Waiting #1').idle;
        waiting.terminate();
        return idle;
      }), true, 'A worker that has started no task is idle');
      // Work the page does on its own thread is one more row, recorded when a task finishes.
      const pageTask = await page.evaluate(async () => {
        const {createProfiledTask} = await import('./worker-profile.mjs');
        const task = createProfiledTask('Boat'), row = () => workerSnapshot().find(row => row.id === 'page:Boat');
        const before = row();
        const job = task.begin('step');
        job.phase('Inputs', 'input');
        job.phase('Solve', 'solve');
        job.finish(20);
        const after = row();
        task.begin('step').phase('Solve', 'solve');
        const unfinishedLeftNoTrace = row().last.token === after.last.token && !row().running;
        task.remove();
        return {idleBefore: before.idle, name: after.name, operation: after.last.operation, budgetMs: after.last.budgetMs,
          phases: after.last.phases.map(([name, , category]) => [name, category]), idleAfter: after.idle,
          unfinishedLeftNoTrace, removed: row() === undefined};
      });
      assert.deepEqual(pageTask, {idleBefore: true, name: 'Boat', operation: 'step', budgetMs: 20,
        phases: [['Inputs', 'input'], ['Solve', 'solve']], idleAfter: false, unfinishedLeftNoTrace: true, removed: true});
      await page.evaluate(() => { clearWorkerSamples(); workers[0].terminate(); });
      assert.deepEqual(await page.evaluate(() => workerSnapshot().map(row => row.measured)), [0, 0, 0, 0, 0]);
      await page.evaluate(() => { stopWatching(); workers.forEach(worker => worker.terminate()); });
      assert.equal(await page.evaluate(async () => {
        const {createProfiledTask} = await import('./worker-profile.mjs');
        const task = createProfiledTask('Quiet'), job = task.begin('step');
        task.remove();
        return job === undefined;
      }), true, 'A page task records nothing while no panel is watching');
      assert.equal(await page.evaluate(() => workerSnapshot().length), 0);
      await checkPanel(page);
      console.log('Six concurrent workers, a nested worker and a page task reported independent timings and deadlines.');
    } finally {
      await browser.close();
    }
  } finally {
    server.close();
  }
}
main().catch(error => { console.error(error); process.exitCode = 1; });
