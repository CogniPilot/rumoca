import {loadFmuIndex, openFmuSession} from '../../fmu-session.mjs';

// City's runtime, as published with /sim: the City page drives it, and the
// deploy smoke (check-worlds-open) opens it the same way without a page.
// Returns the session and its index, whose variables say what the world renders.
export async function openRuntime() {
  const base = new URL('../../runtime/', import.meta.url).href;
  const reply = await fetch(new URL('manifest.json', base));
  if (!reply.ok) throw new Error('This server has no City runtime.');
  const entry = await reply.json();
  const index = await loadFmuIndex(new URL(entry.index, base).href, entry.sha256);
  if (index.modelName !== 'Rumoca_Worlds_City_DefenderDrive') throw new Error('The served runtime is not the City Defender.');
  return {session: await openFmuSession({index, base, instanceName: 'city'}), index};
}
