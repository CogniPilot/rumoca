import assert from 'node:assert/strict';
import test from 'node:test';
import {fmuFrame} from '../viewer/fmu-session.mjs';
import {bindMicroduck} from '../viewer/microduck-physics.mjs';

// A MicroDuck model that keeps what it is given, by input name.
function duck(names) {
  const given = {};
  const session = bindMicroduck({
    bind_inputs: json => JSON.parse(json), bind_outputs: json => JSON.parse(json), time: () => 0,
    write_bound(inputs, values) { fmuFrame(values, inputs.length, 'input'); inputs.forEach((name, i) => { given[name] = values[i]; }); },
  }, {terrain: false, rollers: false, tensor: values => values, scalarNames: () => [],
    variables: names.map(name => ({name, dimensions: [3]}))});
  return {given, session};
}

test('a model with a wind input is given the wind the page samples', () => {
  const {given, session} = duck(['windENU']);
  session.setWind([3, -4, 0]);
  assert.deepEqual(given, {'windENU[1]': 3, 'windENU[2]': -4, 'windENU[3]': 0});
});

test('a model without a wind input is given none', () => {
  const {given, session} = duck([]);
  session.setWind([3, -4, 0]);
  assert.deepEqual(given, {});
});
