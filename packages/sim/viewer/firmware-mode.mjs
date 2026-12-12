// The game's isolated mode, for a firmware that flies in it. fw/sw.js serves the game under fw/ with the
// cross-origin isolation headers; the same game at its usual address is left as it is. These functions say
// which mode a page is in and move between the two, keeping the rest of the address (room, boat, settings).

/** The firmware build an address asks for, and whether that address is the isolated copy under fw/. */
export function firmwareMode(href) {
  const url = new URL(href), isolated = /\/fw\/[^/]*$/.test(url.pathname);
  return {isolated, build: url.searchParams.get('fw')};
}

/** The usual address of a page: out of fw/, without the build. Links to share and the way back use it. */
export function usualAddress(href) {
  const url = new URL(href);
  url.pathname = url.pathname.replace(/\/fw\/([^/]*)$/, '/$1');
  url.searchParams.delete('fw');
  return url.href;
}

/** The isolated address of a page, flying `build`. */
export function isolatedAddress(href, build) {
  const url = new URL(usualAddress(href));
  url.pathname = url.pathname.replace(/\/([^/]*)$/, '/fw/$1');
  url.searchParams.set('fw', build);
  return url.href;
}

/** What stops this browser from isolating a page, or nothing. */
export function isolationBlocker(nav = globalThis.navigator, scope = globalThis) {
  if (!nav?.serviceWorker) return 'This browser has no service workers here (a private window can turn them off), so it cannot isolate the game for a firmware.';
  if (typeof scope.Atomics !== 'object' || typeof scope.WebAssembly !== 'object') return 'This browser has no WebAssembly threads, so a firmware cannot run in it.';
  return null;
}

/**
 * Open the game isolated, flying `build`: install fw/sw.js for fw/ (once per browser), then go there.
 * `say(text, share)` reports each stage to the loading screen. Throws with a reason the player can read.
 */
export async function enterFirmware(build, say = () => {}, where = globalThis.location) {
  const blocker = isolationBlocker();
  if (blocker) throw new Error(blocker);
  say('Preparing an isolated copy of the game for the firmware…', 0.1);
  await installIsolation(new URL('./', import.meta.url));
  say('Restarting the game in isolated mode…', 0.3);
  where.assign(isolatedAddress(where.href, build));
}

/**
 * Install fw/sw.js for `base`/fw/ and wait until it is active. (navigator.serviceWorker.ready would wait for a
 * worker of the calling page's own scope, which the usual game is not in.)
 */
export async function installIsolation(base) {
  // ?gz=1 names the worker that fetches the site's gzipped WebAssembly; an older one at fw/sw.js is replaced.
  const registration = await navigator.serviceWorker.register(new URL('fw/sw.js?gz=1', base), {scope: new URL('fw/', base).pathname});
  const worker = registration.installing ?? registration.waiting ?? registration.active;
  if (worker.state !== 'activated') await new Promise((done, fail) => {
    worker.addEventListener('statechange', () => { if (worker.state === 'activated') done(); else if (worker.state === 'redundant') fail(new Error('The isolation worker could not start.')); });
  });
}

/** Back to the game at its usual address. */
export function leaveFirmware(where = globalThis.location) {
  where.assign(usualAddress(where.href));
}
