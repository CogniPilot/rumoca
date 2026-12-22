import {scalarTable} from './fmu-session.mjs';

const scalarTypes = new Set(['Float64', 'Int64', 'Enumeration', 'Boolean']);

function parameterField(session, variable, control) {
  const names = JSON.stringify([variable.name]);
  const read = () => session.read_values(names)[0];
  const label = control?.label ?? variable.name;
  if (control && variable.type === 'Float64' && variable.causality === 'parameter' && variable.variability === 'tunable') {
    const bound = session.bind_tunables(names);
    const {min, max, step} = control;
    return {label, unit:control.unit, range:{min,max,step}, read, write(value) {
      if (!Number.isFinite(value) || value < min || value > max) throw Error('Value is out of range.');
      session.write_bound(bound, Float64Array.of(value));
    }};
  }
  return {label, read: variable.type === 'Boolean' ? () => read() ? 'true' : 'false' : read};
}

export function inspectParameters(session, index, path, declared = []) {
  const prefix = path + '.';
  const controls = new Map(declared.map(control => [prefix + control.name, control]));
  const fields = index.variables.flatMap(variable => {
    if (!variable.name.startsWith(prefix) || !/parameter/i.test(variable.causality)) return [];
    if (!scalarTypes.has(variable.type)) return [{label: variable.name, read: () => variable.start ?? variable.type}];
    if (variable.dimensions?.length) {
      const names = [...scalarTable([variable]).keys()];
      const preview = JSON.stringify(names.slice(0, 8));
      return [{
        label: variable.name + ' [' + variable.dimensions.join(' × ') + ']',
        read: () => Array.from(session.read_values(preview), value => variable.type === 'Boolean' ? Boolean(value) : value)
          .join(', ') + (names.length > 8 ? ', …' : ''),
      }];
    }
    return [parameterField(session, variable, controls.get(variable.name))];
  });
  return {properties:fields.filter(field=>field.write), fixed:fields.filter(field=>!field.write)};
}
