// Cross-origin isolation for the game, on demand. A firmware that flies in the game is WebAssembly on threads,
// which a browser allows only in a cross-origin isolated page, and GitHub Pages cannot send the headers that
// turn it on. This service worker lives in fw/, so its scope is this folder at most (as sitl/sw.js is held to
// sitl/), and the folder holds no game files: it serves fw/X from X, same-origin only, with the isolation headers
// added. So the game opened under fw/ (every page, worker and module it loads by a relative address) is isolated,
// and the game opened as usual is never under this worker.
// The site publishes its WebAssembly gzipped: fetchModule answers x.wasm from x.wasm.gz.
importScripts('../../wasm-gzip.js');
const scope = new URL('./', self.location).href, root = new URL('../', self.location).href;
self.addEventListener('install', () => self.skipWaiting());
self.addEventListener('activate', event => event.waitUntil(self.clients.claim()));
self.addEventListener('fetch', event => {
  const request = event.request;
  if (!request.url.startsWith(scope) || request.method !== 'GET') return;
  if (request.cache === 'only-if-cached' && request.mode !== 'same-origin') return;
  const target = root + request.url.slice(scope.length);
  event.respondWith(self.fetchModule(target, {headers: request.headers, credentials: 'same-origin', cache: request.cache === 'only-if-cached' ? 'default' : request.cache,
    integrity: request.integrity, signal: request.signal}).then(response => {
    // Only a plain same-origin answer is served as part of the isolated game: one that a redirect took to
    // another origin (and that might be readable there) is refused, not re-served here as this site's own.
    // fetchModule builds a decompressed module's answer itself ('default'), from such a plain same-origin answer.
    if (response.type !== 'default' && (response.type !== 'basic' || new URL(response.url).origin !== self.location.origin)) return Response.error();
    const headers = new Headers(response.headers);
    headers.set('Cross-Origin-Opener-Policy', 'same-origin');
    headers.set('Cross-Origin-Embedder-Policy', 'require-corp');
    headers.set('Cross-Origin-Resource-Policy', 'same-origin');
    return new Response(response.body, {status: response.status, statusText: response.statusText, headers});
  }));
});
