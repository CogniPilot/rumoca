import assert from 'node:assert/strict';
import test from 'node:test';
import {scalarTable} from '../viewer/fmu-session.mjs';
import {withWorldComponentObservations} from '../viewer/ocean-world-observations.mjs';

test('Ocean workers resolve nested Modelica observations to their FMI references', () => {
  const index = {variables: [
    {name: 'waves.dt', vr: 1},
    {name: 'world.waves.dt', vr: 2},
    {name: 'world.wind.field', vr: 3, dimensions: [2, 3]},
  ]};
  const observations = withWorldComponentObservations(index);
  const fields = scalarTable(observations.variables);
  assert.equal(fields.get('waves.dt').variable.vr, 1);
  assert.equal(fields.get('world.waves.dt').variable.vr, 2);
  const gust = fields.get('wind.field[2,3]');
  assert.equal(gust.variable.vr, fields.get('world.wind.field[2,3]').variable.vr);
  assert.equal(gust.offset, 5);
  assert.equal(index.variables.length, 3);
  assert.equal(withWorldComponentObservations(observations), observations);
});
