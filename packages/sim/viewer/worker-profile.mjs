// Shared wire identifiers for the main thread and model workers.
export const timingCategories = Object.freeze({
  input: 'Setup & inputs', control: 'Control & AI', solve: 'Physics & solvers',
  waves: 'Water & waves', graphics: 'Graphics & UI', audio: 'Audio',
  io: 'Readback & network', other: 'Other work',
});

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
      while (row.completed.length > 1 && change.job.end - row.completed[0].end > 12000) row.completed.shift();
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

/** Convert the simulated duration a task advances into its wall-clock deadline. */
export function simulationDeadlineMs(simulatedMs, simulationRate) {
  return simulatedMs / simulationRate;
}

export function workerSnapshot(at = now(), windowMs = 0, peakWindowMs = 0, simulationRate = 1) {
  // Compare with the selected simulation rate, including samples taken before a speed change.
  const budget = job => job.wallClock ? job.budgetMs : simulationDeadlineMs(job.budgetMs, simulationRate);
  const display = job => simulationRate !== 1 && job?.budgetMs > 0 && !job.wallClock
    ? {...job, budgetMs: budget(job)}
    : job;
  return Array.from(instances.values()).filter(row => row.created <= at).map(row => {
    const jobs = row.completed.filter(job => job.end <= at);
    const active = [...row.active.values(), ...row.completed.filter(job => job.end > at)].findLast(job => job.start <= at);
    const recent = jobs.filter(job => at - job.end <= (windowMs || peakWindowMs || 2000) && job.budgetMs > 0);
    const last = jobs.at(-1);
    let job = active ?? last;
    if (windowMs) {
      const window = jobs.filter(sample => at - sample.end <= windowMs);
      const timed = window.filter(sample => sample.budgetMs > 0);
      const score = sample => (sample.end - sample.start) / (budget(sample) || 1);
      job = (timed.length ? timed : window).reduce((worst, sample) =>
        !worst || score(sample) >= score(worst) ? sample : worst, undefined);
    }
    let peakRatio = 0;
    if (peakWindowMs > 0) {
      for (let i = jobs.length - 1; i >= 0 && jobs[i].end >= at - peakWindowMs; i--) {
        const sample = jobs[i];
        if (sample.budgetMs) peakRatio = Math.max(peakRatio, (sample.end - sample.start) / budget(sample));
      }
      if (active?.budgetMs) peakRatio = Math.max(peakRatio, (at - active.start) / budget(active));
    }
    return {name: row.name, id: row.id, job: display(job), last: display(last), peakRatio, running: !windowMs && !!active, at,
      idle: !row.active.size && !row.completed.length,
      measured: recent.length, late: recent.filter(job => job.end - job.start > budget(job)).length};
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
