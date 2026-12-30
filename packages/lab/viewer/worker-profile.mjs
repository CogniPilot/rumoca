import {timeline, TimingChoice, TimingCursor, TimingLedger, TimingWindow, TimingWork} from './gui-actions.mjs';

export const timingCategories = Object.freeze(Object.fromEntries(
  timeline.phases.map(({phase, label}) => [phase, label]),
));

// A private port per dedicated worker keeps telemetry out of application message
// handlers and preserves the identity of individual workers in nested pools.
// Packaged and dynamically loaded models can import different cache revisions
// of this module. A browsing context has one worker tree and one control port.
const registry = globalThis[Symbol.for('ocean.workerProfile')] ??= {
  children: new Map(), instances: new Map(), sequence: new Map(), localJobs: new Map(),
  listeners: new Set(), serial: 0, remoteEnabled: false
};
const {children, instances, sequence, localJobs, listeners} = registry;
const enabled = () => registry.remoteEnabled || listeners.size > 0;
const now = () => performance.timeOrigin + performance.now();

function event(id, name, change) {
  if (change.type === 'remove') {
    for (const key of instances.keys()) {
      if (key === id || key.startsWith(id + '/')) instances.delete(key);
    }
  } else {
    let row = instances.get(id);
    if (!row) {
      row = { id, name, created: now(), active: new Map(), completed: [] };
      instances.set(id, row);
    }
    if (change.type === 'label') row.name = name;
    if (change.type === 'begin') row.active.set(change.job.token, change.job);
    if (change.type === 'end') {
      row.active.delete(change.job.token);
      row.completed.push(change.job);
      while (row.completed.length > 1 && change.job.end - row.completed[0].end > timeline.retentionMs) row.completed.shift();
    }
  }
  if (registry.remoteEnabled || change.type === 'add' || change.type === 'label' || change.type === 'remove') {
    registry.upstream?.postMessage({ id, name, change });
  }
}

function publishJob(type, job) {
  registry.upstream?.postMessage({ id: '', change: { type, job } });
}

function configure() {
  for (const port of children.values()) port.postMessage({enabled: enabled()});
  if (!enabled()) {
    clearWorkerSamples();
    for (const row of instances.values()) row.active.clear();
  }
}

function setRemoteEnabled(value) {
  if (registry.remoteEnabled === value) return;
  registry.remoteEnabled = value;
  if (registry.remoteEnabled) {
    for (const job of localJobs.values()) publishJob('begin', job);
  }
  configure();
}

if (typeof DedicatedWorkerGlobalScope !== 'undefined' && self instanceof DedicatedWorkerGlobalScope && !registry.listening) {
  registry.listening = true;
  self.addEventListener('message', e => {
    if (e.data?.oceanWorkerTelemetry !== 1 || !e.ports[0]) return;
    e.stopImmediatePropagation();
    registry.upstream = e.ports[0];
    for (const {id, name} of instances.values()) registry.upstream.postMessage({id, name, change: {type: 'add'}});
    setRemoteEnabled(e.data.enabled);
    registry.upstream.onmessage = ({data}) => setRemoteEnabled(data.enabled);
  }, {capture: true});
}

export function createProfiledWorker(url, name, displayName) {
  const number = (sequence.get(name) ?? 0) + 1;
  sequence.set(name, number);
  const label = name + ' #' + number;
  const worker = new Worker(url, {type: 'module', name: displayName ?? label});
  const {port1, port2} = new MessageChannel();
  children.set(label, port1);
  let currentName = displayName ?? label;
  event(label, currentName, {type: 'add'});
  worker.setProfileName = value => {
    if (value === currentName) return;
    currentName = value;
    event(label, currentName, {type: 'label'});
  };
  port1.onmessage = ({data}) => {
    const structural = data.change.type === 'add' || data.change.type === 'label' || data.change.type === 'remove';
    if (!structural && !enabled()) return;
    event(data.id ? label + '/' + data.id : label, data.id ? data.name : currentName, data.change);
  };
  worker.postMessage({oceanWorkerTelemetry: 1, enabled: enabled()}, [port2]);
  const terminate = worker.terminate.bind(worker);
  worker.terminate = () => {
    children.delete(label);
    port1.close();
    event(label, label, {type: 'remove'});
    terminate();
  };
  return worker;
}

export function watchWorkers() {
  const owner = {};
  listeners.add(owner);
  configure();
  return () => {
    listeners.delete(owner);
    configure();
  };
}

export function clearWorkerSamples() {
  for (const row of instances.values()) row.completed.length = 0;
}

export function timingWindow(barsMs, holdMs) {
  return TimingWindow({barsMs, holdMs, initialMs:timeline.initialMs});
}

export function timingWork(elapsedMs, nominalMs = 0, simulationRate = 1, wallClock = false) {
  return TimingWork({elapsedMs, nominalMs, simulationRate, wallClock:Number(wallClock)});
}

export const emptyLedger = Object.freeze({samples:0,late:0,worstMsOver:0,peakRatio:0});

export function timingLedger(previous, work, holdMs=0, ageMs=0, complete=true) {
  return TimingLedger({
    priorSamples:previous.samples, priorLate:previous.late,
    priorWorstMs:previous.worstMsOver, priorPeak:previous.peakRatio,
    measured:work.measured, missed:work.late, overMs:work.overMs, ratio:work.ratio,
    complete:Number(complete), holdMs, ageMs,
  });
}

/** Convert the simulated duration a task advances into its wall-clock deadline. */
export function simulationDeadlineMs(simulatedMs, simulationRate) {
  return timingWork(0,simulatedMs,simulationRate).budgetMs;
}

export function workerSnapshot(at = now(), windowMs = 0, peakWindowMs = 0, simulationRate = 1) {
  const {live,spanMs,peakMs} = timingWindow(windowMs,peakWindowMs);
  // Apply the selected speed to earlier simulation jobs without altering recorded deadlines.
  const display = job => simulationRate !== 1 && job?.budgetMs > 0 && !job.wallClock
    ? {...job, budgetMs:simulationDeadlineMs(job.budgetMs,simulationRate)}
    : job;
  return Array.from(instances.values()).filter(row => row.created <= at).map(row => {
    let last, active, selected;
    let previousMeasured=-1, previousScore=-1, ledger=emptyLedger;
    // Walk end times newest first. An eventually completed job may still be
    // running at a frozen cursor, even when it started before the window.
    for(let i=row.completed.length-1;i>=0;i--){
      const sample=row.completed[i];
      const cursor=TimingCursor({nowMs:at,startMs:sample.start,endMs:sample.end,spanMs,live});
      if(!cursor.complete){
        if(cursor.active)active ??= sample;
        continue;
      }
      last ??= sample;
      if(cursor.expired)break;
      const elapsedMs=sample.end-sample.start;
      const work=timingWork(elapsedMs,sample.budgetMs,simulationRate,sample.wallClock);
      ledger=timingLedger(ledger,work,peakMs,cursor.ageMs);
      if(cursor.latest)continue;
      const choice=TimingChoice({intervalMs:-1,elapsedMs,measured:work.measured,ratio:work.ratio,previousMeasured,previousScore});
      if(choice.choose){
        selected=sample;
        previousMeasured=work.measured;
        previousScore=choice.score;
      }
    }
    if(live){
      active ??= Array.from(row.active.values()).findLast(job=>job.start<=at);
      selected=active ?? last;
      if(active){
        const work=timingWork(at-active.start,active.budgetMs,simulationRate,active.wallClock);
        ledger=timingLedger(ledger,work,peakMs,0,false);
      }
    }
    const {samples:measured,late,peakRatio}=ledger;
    return {name:row.name,id:row.id,job:display(selected),last:display(last),peakRatio,running:!!live && !!active,at,
      idle:!row.active.size && !row.completed.length,measured,late};
  });
}

// Each call records the time since the previous checkpoint under `name`.
function phaseRecorder(job) {
  let checkpoint = job.start;
  return (name, category = 'other') => {
    if (!Object.hasOwn(timingCategories, category)) category = 'other';
    const end = now();
    const existing = job.phases.find(pair => pair[0] === name && pair[2] === category);
    if (existing) existing[1] += end - checkpoint;
    else job.phases.push([name, end - checkpoint, category]);
    checkpoint = end;
  };
}

/**
 * A row for work that the page does on its own thread, such as physics that it steps itself. Its
 * tasks are reported like a worker's, so the panel shows them as one more bar. `begin` returns
 * nothing while no panel is watching. A task is recorded when it finishes with `finish(budgetMs)`,
 * and one that is never finished leaves no trace.
 */
export function createProfiledTask(name) {
  const id = 'page:' + name;
  event(id, name, {type: 'add'});
  return {
    begin(operation) {
      if (!enabled()) return;
      const job = {operation, token: ++registry.serial, start: now(), phases: []};
      return {
        phase: phaseRecorder(job),
        finish(budgetMs) {
          job.end = now();
          job.budgetMs = Number.isFinite(budgetMs) && budgetMs > 0 ? budgetMs : undefined;
          event(id, name, {type: 'end', job});
        },
      };
    },
    remove() { event(id, name, {type: 'remove'}); },
  };
}

/** A timed worker job advances simulation unless its scheduler uses a fixed wall-clock period. */
export function beginWorkerJob(operation, budgetMs, {wallClock = false} = {}) {
  // Periodic work will be observed on its next tick. Keep long on-demand jobs
  // discoverable when someone opens the instrument in the middle of a solve.
  if (!registry.remoteEnabled && budgetMs > 0) return;
  const job = {operation, budgetMs: Number.isFinite(budgetMs) && budgetMs > 0 ? budgetMs : undefined,
    wallClock, token: ++registry.serial, start: now(), phases: []};
  localJobs.set(job.token, job);
  if (registry.remoteEnabled) publishJob('begin', job);
  return {
    phase: phaseRecorder(job),
    finish() {
      job.end = now();
      localJobs.delete(job.token);
      if (registry.remoteEnabled) publishJob('end', job);
    },
  };
}
