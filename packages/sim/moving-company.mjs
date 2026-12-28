import {readFile} from 'node:fs/promises';

const world = new URL('../../modelica/packs/RumPakStd/Worlds/MovingCompany/', import.meta.url);

// Only accept the literal SI data tables in this pack. Reject expressions
// instead of inferring a default if the author changes the representation.
function literal(source, name, shape) {
  const pattern = new RegExp('^\\s*constant Real ' + name + '(?:\\[[\\d,]+\\]|\\(unit="kg"\\))\\s*=\\s*([\\s{},.\\d+-]+)(?:\\s*"[^"]*")?;', 'm');
  const text = source.match(pattern)?.[1];
  if (!text) throw Error('Missing literal in MovingCompany.' + name);
  const data = JSON.parse(text.replaceAll('{', '[').replaceAll('}', ']'));
  function valid(value, dims) {
    if (!dims.length) return Number.isFinite(value);
    return Array.isArray(value) && (dims[0] == null || value.length === dims[0])
      && value.length > 0 && value.every(v => valid(v, dims.slice(1)));
  }
  if (!valid(data, shape)) throw Error('Invalid shape in MovingCompany.' + name);
  return data;
}

export async function movingCompany() {
  const flight = await readFile(new URL('Flight.mo', world), 'utf8');
  const layout = await readFile(new URL('Layout.mo', world), 'utf8');
  const steps = literal(flight, 'steps', [null, 7]);
  const [landing] = literal(layout, 'landing', [1, 7]);
  for (const row of [...steps, landing]) {
    if (row[6] !== 0 || row[2] !== row[5] || row.slice(3, 6).some(x => x <= 0))
      throw Error('Expected upright ground-supported collision boxes in MovingCompany');
  }
  return {steps, landing, approach: literal(layout,'approach',[2]),
    pickup: literal(layout,'pickup',[2]), destination: literal(layout,'destination',[2]),
    handhold: literal(layout,'handhold',[4]), cartonSizes: literal(layout,'cartonSizes',[6,3]),
    cartonSize: literal(layout,'cartonSize',[3]), cartonMass: literal(layout,'cartonMass',[])};
}
