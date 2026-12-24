import {loadFmuIndex, openFmuSession} from '../../fmu-session.mjs';

// City's runtime, as published with /sim: the City page drives it, and the
// deploy smoke (check-worlds-open) opens it the same way without a page.
// Returns the session and its index, whose variables say what the world renders.
export async function openRuntime(world = 'city', parameters) {
  const base = new URL(world === 'city' ? '../../runtime/' : '../../runtime/' + world + '/', import.meta.url).href;
  const reply = await fetch(new URL('manifest.json', base));
  if (!reply.ok) throw new Error('This server has no runtime for ' + world + '.');
  const entry = await reply.json();
  const index = await loadFmuIndex(new URL(entry.index, base).href, entry.sha256);
  const folder = {empty: 'Empty', city: 'City', indianapolis: 'Indianapolis'}[world];
  const model = 'RumPakStd_Worlds_' + folder + '_DefenderDrive';
  if (index.modelName !== model) throw new Error('The served runtime does not match ' + world + '.');
  return {session: await openFmuSession({index, base, parameters, instanceName: world}), index};
}
