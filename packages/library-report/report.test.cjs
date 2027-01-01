const test = require('node:test');
const assert = require('node:assert/strict');
const { blockers, checked, command, diagnostic, frequencies, matches, problem } = require('./report.js');

const rows = [
  {name: 'Example.A', phase: 'Resolve', reason: 'ER070'},
  {name: 'Example.B', phase: 'Success', rumoca: 'sim_ok', omc: 'success', band: 'high'},
  {name: 'Example.C', phase: 'Success', rumoca: 'sim_ok', omc: 'error', band: 'absent'},
  {name: 'Example.D', phase: 'unreported'},
  {name: 'Example.E', phase: 'Success', rumoca: 'sim_timeout'},
  {name: 'Example.F', phase: 'Resolve', reason: 'ER070'},
];
const excluded = { 'Example.C': 'simulation', 'Example.F': 'compilation' };

test('failed jobs and excluded cases stay out of the blocker ranking', () => {
  assert.deepEqual(blockers(rows, excluded), [['Resolve · ER070', 1], ['sim_timeout', 1]]);
  assert.deepEqual(rows.map(problem), ['compile','high','reference','unreported','sim','compile']);
});

test('scope, outcome and multiword search compose', () => {
  const names = (scope, outcome = 'all', query = '') =>
    rows.filter(m => matches(m, excluded, {scope, outcome, query})).map(m => m.name);
  assert.deepEqual(names('compiled', 'compile', 'example er070'), ['Example.A']);
  assert.deepEqual(names('compiled', 'reference'), ['Example.C']);
  assert.deepEqual(names('simulated', 'reference'), []);
  assert.deepEqual(names('simulated', 'unreported'), ['Example.D']);
  assert.deepEqual(names('excluded'), ['Example.C', 'Example.F']);
});

test('only identifiers become shell arguments', () => {
  assert.equal(command('Buildings_latest', 'Buildings.A.B'),
    'cargo xtask verify library-survey run --only Buildings_latest --model Buildings.A.B');
  for (const value of ['A;run', 'A B', 'A/B', 'A..B', '.A', 'A.$HOME']) {
    assert.equal(command('Buildings_latest', value), '');
  }
  assert.equal(command('X && x', 'X.A'), '');
});

test('the live view rejects stale schemas, focused runs and missing rows', () => {
  const data = { schema: 1, generated_at: 100, commit: 'a'.repeat(40), run: 42, focused: false,
    libraries: [{ library: { id: 'Buildings_latest', roster: {
      models: rows.map(m => m.name), upstream: {excluded} } }, results: {models: [...rows], cohort: {}} }] };
  assert.equal(checked(data, true), data);
  assert.throws(() => checked({...data, schema: 2}, true));
  assert.throws(() => checked({...data, focused: true}, true));
  data.libraries[0].results.models.pop();
  assert.throws(() => checked(data, true));
});

test('compiler message groups distinguish causes under one code and count only matching rows', () => {
  const flat = (op, name) => ({phase: 'Flatten', reason: 'EF004', name,
    detail: 'unsupported equation form: ' + op + ': ' + name});
  const affected = [flat('inStream()', 'a'), flat('inStream()', 'b'), flat('other()', 'c')];
  const input = [...affected, ...rows];
  const counts = frequencies(input, diagnostic);
  assert.equal(counts.length, 3);
  assert.deepEqual(counts.find(([k]) => k.includes('inStream()')),
    ['EF004 · unsupported equation form · inStream()', 2]);
  assert.equal(diagnostic(rows[1]), '');
  assert.equal(diagnostic(rows[3]), '');
});
