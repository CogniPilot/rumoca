// Firmware from autopilot_wasm's builds list, at its fixed address only (never from the page's address). Both
// firmware Workers use this: a build's files are fetched and checked against their SHA-256 in the list, and a
// pinned build also against the page's own pin, so a changed list cannot change what runs by default.
import {buildsUrl} from './pinned.mjs';

export async function sha256(bytes) {
  return [...new Uint8Array(await crypto.subtle.digest('SHA-256', bytes))].map(b => b.toString(16).padStart(2, '0')).join('');
}

/** The list's entry for build `id` of `firmware` (and `vehicle`, if given). */
export async function findBuild(firmware, id, vehicle) {
  const response = await fetch(buildsUrl);
  if (!response.ok) throw new Error(buildsUrl + ': ' + response.status);
  const entry = (await response.json()).builds.find(b => b.firmware === firmware && (!vehicle || b.vehicle === vehicle) && b.id === id);
  if (!entry) throw new Error('no ' + firmware + ' build ' + id + ' in ' + buildsUrl);
  if (!/^[0-9a-f]{40}$/.test(entry.commit)) throw new Error(id + ' does not name a full upstream commit');
  return {entry, base: new URL(entry.path, buildsUrl)};
}

/** The build's module and wasm bytes, each matching the list (and `pin`, a {file: sha256} map, when given). */
export function fetchChecked({entry, base}, pin) {
  return Promise.all([entry.module, entry.wasm].map(async name => {
    const expected = pin ? pin[name] : entry.files[name]?.sha256;
    const response = await fetch(new URL(name, base));
    if (!response.ok) throw new Error(name + ': ' + response.status);
    const bytes = await response.arrayBuffer();
    const digest = await sha256(bytes);
    if (!expected || digest !== expected || digest !== entry.files[name]?.sha256)
      throw new Error(name + ' does not match its SHA-256' + (pin ? ' pinned for ' + entry.id : ' in ' + buildsUrl));
    return bytes;
  }));
}

/** The build's extra file with `role` (PX4's startup script), matching the list (and `pin`, when given). */
export async function fetchExtra({entry, base}, role, pin) {
  const [name, listed] = Object.entries(entry.extraFiles ?? {}).find(([, file]) => file.role === role) ?? [];
  if (!name) throw new Error(entry.id + ' lists no ' + role + ' file in ' + buildsUrl);
  const response = await fetch(new URL(name, base));
  if (!response.ok) throw new Error(name + ': ' + response.status);
  const bytes = await response.arrayBuffer(), digest = await sha256(bytes), expected = pin ? pin[name] : listed.sha256;
  if (!expected || digest !== expected || digest !== listed.sha256)
    throw new Error(name + ' does not match its SHA-256' + (pin ? ' pinned for ' + entry.id : ' in ' + buildsUrl));
  return bytes;
}
