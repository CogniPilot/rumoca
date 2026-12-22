import {loadFmuIndex, openFmuSession} from '../../fmu-session.mjs';

// City's runtime, as published with /sim: the City page drives it, and the
// deploy smoke (check-worlds-open) opens it the same way without a page.
// Returns the session and its index, whose variables say what the world renders.
export async function openRuntime(world = 'city') {
  const empty = world === 'empty';
  const base = new URL(empty ? '../../runtime/empty/' : '../../runtime/', import.meta.url).href;
  const reply = await fetch(new URL('manifest.json', base));
  if (!reply.ok) throw new Error('This server has no runtime for ' + world + '.');
  const entry = await reply.json();
  const index = await loadFmuIndex(new URL(entry.index, base).href, entry.sha256);
  const model = empty ? 'RumPakStd_Worlds_Utility_Empty_DefenderDrive' : 'RumPakStd_Worlds_Outdoor_City_DefenderDrive';
  if (index.modelName !== model) throw new Error('The served runtime does not match ' + world + '.');
  return {session: await openFmuSession({index, base, instanceName: world}), index};
}
