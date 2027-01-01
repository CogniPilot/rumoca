'use strict';

const repo = 'https://github.com/CogniPilot/rumoca';
const live = 'https://raw.githubusercontent.com/CogniPilot/rumoca/library-reports/results.json';
const number = n => n.toLocaleString('en-US');
const percent = (n, total) => total ? (100 * n / total).toFixed(1) + '%' : '—';
const pageSize = 50;

function problem(m) {
  if (m.phase === 'unreported') return 'unreported';
  if (m.phase !== 'Success') return 'compile';
  if (m.rumoca !== 'sim_ok') return 'sim';
  if (m.omc !== 'success') return 'reference';
  return m.band;
}

function group(m) {
  const stage = { compile: m.phase, sim: m.rumoca, reference: 'Local OMC', absent: 'No comparison' };
  const key = problem(m);
  return [stage[key] || key, m.reason].filter(Boolean).join(' · ');
}

// The full diagnostic stays on the model row. Group common prefixes so that
// e.g. different unsupported operators under one error code can be isolated.
function diagnostic(m) {
  if (problem(m) !== 'compile') return '';
  const message = (m.detail || '').split(' [path]')[0];
  const [first, second] = message.split(': ', 2);
  const label = second && !first.includes('`') ? first + ' · ' + second : first;
  const short = label.length > 94 ? label.slice(0, 93) + '…' : label;
  return [m.reason || m.phase, short].filter(Boolean).join(' · ');
}

function frequencies(models, key) {
  const counts = new Map();
  for (const m of models) {
    const label = key(m);
    if (label) counts.set(label, (counts.get(label) || 0) + 1);
  }
  return [...counts].sort(([a, x], [b, y]) => y - x || a.localeCompare(b));
}

function blockers(models, excluded) {
  return frequencies(models.filter(m =>
    !Object.hasOwn(excluded, m.name) && !['high', 'unreported'].includes(problem(m))), group);
}

function matches(m, excluded, { scope, outcome, query, selected }) {
  const stop = excluded[m.name];
  if (scope === 'compiled' && stop === 'compilation') return false;
  if (scope === 'simulated' && stop) return false;
  if (scope === 'excluded' && !stop) return false;
  if (selected && group(m) !== selected) return false;
  if (outcome !== 'all' && problem(m) !== outcome) return false;
  const text = [m.name, m.reason, m.detail, m.phase, m.rumoca, m.omc, m.band].join(' ').toLowerCase();
  return query.trim().toLowerCase().split(/\s+/).every(q => text.includes(q));
}

// Treat fetched files as data. Only a known report schema with a complete
// set of result rows (including explicit missing jobs) can drive the view.
function checked(data, published) {
  const entry = data?.libraries?.[0];
  const roster = entry?.library?.roster;
  const rows = entry?.results?.models;
  if (data?.schema !== 1 || !Number.isSafeInteger(data.generated_at) ||
      !Number.isSafeInteger(data.run) || !/^[a-f0-9]{40}$/.test(data.commit) ||
      !/^[A-Za-z0-9_-]+$/.test(entry?.library?.id) || !roster?.upstream?.excluded ||
      !Array.isArray(rows) || !Array.isArray(roster.models) || !entry.results.cohort ||
      rows.length !== roster.models.length || !rows.every((m, i) => m.name === roster.models[i]) ||
      (published && (data.focused || data.run < 1 || entry.library.id !== 'Buildings_latest'))) {
    throw new Error('Unsupported library report');
  }
  return data;
}

function command(id, model) {
  if (!/^[A-Za-z0-9_-]+$/.test(id) || !/^[A-Za-z_]\w*(?:\.[A-Za-z_]\w*)*$/.test(model)) return '';
  return 'cargo xtask verify library-survey run --only ' + id + ' --model ' + model;
}

const el = id => document.getElementById(id);

function node(tag, text, className) {
  const item = document.createElement(tag);
  item.textContent = text ?? '';
  if (className) item.className = className;
  return item;
}

function link(text, url) {
  const item = node('a', text);
  item.href = url;
  return item;
}

function metric(label, count, total) {
  const line = node('div', '', 'metric');
  const bar = node('progress');
  bar.setAttribute('aria-label', label);
  bar.max = total || 1;
  bar.value = count;
  line.append(node('span', label), node('b', number(count) + ' / ' + number(total)),
    node('span', percent(count, total), 'pct'), bar);
  el('metrics').append(line);
}

function describe(data, library, results) {
  const { upstream, version, tested } = library.roster;
  const c = results.cohort;
  const totals = results.totals;
  const title = library.package + ' ' + version;
  document.title = title + ' • Rumoca library report';
  el('title').textContent = title;
  el('kind').textContent = data.focused ? 'Focused comparison' :
    data.run ? 'Nightly library comparison' : 'Local library comparison';
  const date = new Date(data.generated_at * 1000);
  const origin = el('origin');
  origin.append(node('span', date.toISOString().slice(0, 16).replace('T', ' ') + ' UTC'),
    link('Rumoca ' + data.commit.slice(0, 9), repo + '/commit/' + data.commit));
  if (data.run) origin.append(link('Run ' + data.run, repo + '/actions/runs/' + data.run));
  origin.append(node('span', number(totals.received) + ' / ' + number(results.models.length) + ' results'));
  metric('Compiled', c.compiled, c.compile_targets);
  metric('Simulated', c.simulated, c.simulation_targets);
  metric('Strict-high traces', c.high, c.simulation_targets);
  const remaining = c.high_target - c.high;
  el('goal').textContent = c.simulation_targets ?
    '95% target · ' + number(c.high_target) + ' high traces' +
      (remaining > 0 ? ' · ' + number(remaining) + ' to go' : ' · reached') :
    'No upstream simulations in this selection.';
  el('roster').textContent = 'Upstream ' + upstream.version + ' on ' + tested + ' compiled ' +
    number(upstream.compiled) + ' of ' + number(upstream.total) + ' models and simulated ' +
    number(upstream.simulated) + '. Its check against stored references verified ' +
    number(upstream.verified) + '. This report compares Rumoca with fresh OMC simulations.';
  const versions = results.omc_versions.join(', ') || 'version unavailable';
  el('evidence').textContent = 'Inside the upstream simulation set, local OMC (' + versions +
    ') completed ' + number(c.references) + ' runs. We compared ' + number(c.compared) +
    ' traces. Across this selection the comparator skipped ' + number(totals.skipped) +
    ' and found ' + number(totals.missing_trace) + ' missing traces. Failures before comparison are separate.';
  for (const message of results.problems) el('issues').append(node('li', message));
}

function detailsFor(m, library) {
  const detail = node('div', '', 'detail');
  const upstream = library.roster.upstream.excluded[m.name];
  const balance = m.balanced == null ? 'unknown' : m.balanced ? 'yes' : 'no';
  const error = m.max_channel_bounded_normalized_l1;
  detail.append(node('b', m.name),
    node('p', 'Upstream ' + (upstream ? upstream + ' failed' : 'simulated') +
      ' · Balanced ' + balance + ' · Channels ' + (m.compared_variables ?? '—') +
      ' · Max L1 ' + (Number.isFinite(error) ? error.toExponential(3) : '—')));
  if (m.detail) detail.append(node('p', m.detail));
  const cmd = command(library.id, m.name);
  if (cmd) {
    detail.append(node('p', 'Recheck this model against the current upstream roster'), node('code', cmd));
    if (navigator.clipboard) {
      const copy = node('button', 'Copy command');
      copy.onclick = async () => {
        try {
          await navigator.clipboard.writeText(cmd);
          copy.textContent = 'Copied';
        } catch {
          copy.textContent = 'Select the command above to copy';
        }
      };
      detail.append(copy);
    }
  }
  return detail;
}

function row(m, library, index) {
  const tr = node('tr');
  const first = node('td');
  const name = node('button', m.name.replace(library.package + '.', ''), 'model');
  const expansion = node('tr');
  expansion.hidden = true;
  expansion.id = 'details-' + index;
  name.setAttribute('aria-controls', expansion.id);
  name.setAttribute('aria-expanded', 'false');
  name.onclick = () => {
    if (!expansion.firstChild) {
      const cell = node('td');
      cell.colSpan = 6;
      cell.append(detailsFor(m, library));
      expansion.append(cell);
    }
    expansion.hidden = !expansion.hidden;
    name.setAttribute('aria-expanded', String(!expansion.hidden));
  };
  first.append(name);
  tr.append(first);
  for (const status of [m.phase, m.rumoca, m.omc, m.band]) {
    const cell = node('td');
    cell.dataset.label = document.querySelectorAll("th")[tr.children.length].textContent;
    const good = ['Success', 'sim_ok', 'success', 'high'].includes(status);
    const neutral = ['', 'unattempted', 'absent', 'unmeasured', 'unreported'].includes(status);
    const text = neutral ? '—' : good && status !== 'high' ? 'OK' : status;
    cell.append(node('span', text, good ? 'good' : neutral ? 'muted' : 'warn'));
    tr.append(cell);
  }
  const reason = node('td', m.reason || '—', 'reason');
  reason.dataset.label = 'Reason';
  tr.append(reason);
  return [tr, expansion];
}

function tables({ library, results }) {
  const { excluded } = library.roster.upstream;
  const groups = blockers(results.models, excluded);
  let page = 0;
  let selected = '';
  const query = el('query');
  const outcome = el('outcome');
  const scope = el('scope');
  const messages = el('diagnostic');

  function render() {
    const filter = { selected, query: query.value, scope: scope.value, outcome: outcome.value };
    const candidates = results.models.filter(m => matches(m, excluded, filter));
    const options = frequencies(candidates, diagnostic);
    const choice = messages.value;
    messages.replaceChildren(new Option('All compiler messages', ''));
    for (const [label, count] of options) {
      messages.add(new Option(number(count) + ' · ' + label, label, false, label === choice));
    }
    messages.disabled = !options.length;
    const rows = messages.value ? candidates.filter(m => diagnostic(m) === messages.value) : candidates;
    const start = page * pageSize;
    const range = rows.slice(start, start + pageSize);
    el('rows').replaceChildren(...range.flatMap((m, index) => row(m, library, index)));
    el('prev').disabled = page === 0;
    el('next').disabled = start + pageSize >= rows.length;
    el('empty').hidden = rows.length > 0;
    const span = rows.length ? number(start + 1) + '–' + number(start + range.length) + ' of ' : '';
    el('count').textContent = (selected ? selected + ' · ' : '') + span + number(rows.length) + ' models';
    for (const button of el('blockers').children) {
      button.setAttribute('aria-pressed', String(selected === button.dataset.group));
    }
  }

  function reset(groupName) {
    selected = groupName;
    page = 0;
    query.value = '';
    messages.value = '';
    scope.value = selected ? 'simulated' : 'all';
    outcome.value = 'all';
    render();
  }

  if (!groups.length) {
    el('blockers').textContent = 'No reported blockers in this selection.';
  }
  for (const [label, count] of groups.slice(0, 5)) {
    const item = node('button', '', 'blocker');
    item.dataset.group = label;
    item.append(node('span', label), node('b', number(count)));
    item.onclick = () => {
      reset(selected === label ? '' : label);
      el('models').focus({ preventScroll: true });
      el('models').scrollIntoView({ block: 'start' });
    };
    el('blockers').append(item);
  }
  messages.onchange = () => { page = 0; render(); };
  for (const input of [scope, outcome, query]) {
    input.oninput = () => {
      if (input !== query) selected = '';
      page = 0;
      render();
    };
  }
  el('clear').onclick = () => reset('');
  el('prev').onclick = () => { page--; render(); };
  el('next').onclick = () => { page++; render(); };
  reset('');
}

async function load() {
  const embedded = JSON.parse(el('snapshot').textContent);
  if (embedded) return { data: checked(embedded, false) };
  for (const url of [live, 'results.json']) {
    try {
      const response = await fetch(url, { credentials: 'omit', signal: AbortSignal.timeout(8000) });
      if (!response.ok) continue;
      const data = checked(await response.json(), true);
      return { data, url };
    } catch {
      // An unreachable or incompatible live report can use the Pages snapshot.
    }
  }
  throw new Error('Report unavailable');
}

async function start() {
  try {
    const { data, url } = await load();
    const entry = data.libraries[0];
    describe(data, entry.library, entry.results);
    tables(entry);
    const notes = [];
    if (url) el('download').href = url;
    if (url === 'results.json') notes.push('Live data unavailable. Showing the copy saved when the site was built.');
    if (data.problems) notes.push('Incomplete run. Missing results remain in the coverage totals.');
    if (notes.length) {
      el('notice').textContent = notes.join(' ');
      el('notice').hidden = false;
    }
    el('loading').hidden = true;
    el('report').hidden = false;
  } catch {
    el('loading').replaceChildren('No usable report is available here yet. Check the ',
      link('nightly workflow', repo + '/actions/workflows/nightly.yml'), ' for the latest results.');
  }
}

if (typeof document !== 'undefined') start();
if (typeof module !== 'undefined') module.exports = { blockers, checked, command, diagnostic, frequencies, matches, problem };
