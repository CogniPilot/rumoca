import {readFile} from 'node:fs/promises';
import {join, resolve} from 'node:path';
import {pathToFileURL} from 'node:url';
import {loadFmuIndex, openFmuSession} from './viewer/fmu-session.mjs';

import {requireBuiltFrom} from './runtime-provenance.mjs';

export async function openCoastalSurface(directory, builtFrom) {
  const manifest = pathToFileURL(join(resolve(directory), 'manifest.json'));
  const base = new URL('.', manifest);
  const {index: indexPath, sha256} = JSON.parse(await readFile(manifest, 'utf8'));
  if (!builtFrom) throw Error('The drive runtime has no build provenance.');
  const fetch = async url => new Response(await readFile(new URL(url)));
  const index = await loadFmuIndex(new URL(indexPath, base), sha256, {fetch});
  requireBuiltFrom(index, builtFrom, 'The Coastal Drive surface runtime');
  if (index.modelName !== 'RumPakStd_Worlds_Outdoor_CoastalDrive_Surface') throw Error('Expected the RumPakStd.Worlds.Outdoor.CoastalDrive.Surface runtime.');
  const session = await openFmuSession({index, base, fetch, instanceName:'coastal-surface'});
  const input = session.bind_inputs('["east","north"]');
  const output = session.bind_outputs('["elevation","shorelineEast","meanWaterHeight","beachSlope"]');
  const values = new Float64Array(2);
  function sample(east, north) {
    values[0] = east;
    values[1] = north;
    session.write_bound(input, values);
    session.step(.001);
    const result = session.read_bound(output);
    if (!result.every(Number.isFinite)) throw Error('Invalid Modelica terrain sample at ' + east + ', ' + north);
    return result;
  }
  return {sample, close: () => session.free()};
}
