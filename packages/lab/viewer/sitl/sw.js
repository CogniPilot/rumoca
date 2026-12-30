// Cross-origin isolation for the software-in-the-loop page only. The firmware WebAssembly builds run on
// threads, which a browser allows only in a cross-origin isolated page, and GitHub Pages cannot send the
// headers that turn it on. This service worker adds them to same-origin responses. It lives in sitl/, so
// its scope is this folder at most: the game and multiplayer pages are never under it.
// The site publishes its WebAssembly gzipped: fetchModule answers x.wasm from x.wasm.gz.
importScripts('../../wasm-gzip.js');
self.addEventListener('install', () => self.skipWaiting());
self.addEventListener('activate', event => event.waitUntil(self.clients.claim()));
self.addEventListener('fetch', event => {
  const request = event.request;
  if (new URL(request.url).origin !== self.location.origin) return;
  if (request.cache === 'only-if-cached' && request.mode !== 'same-origin') return;
  event.respondWith(self.fetchModule(request).then(response => {
    if (response.status === 0) return response;
    const headers = new Headers(response.headers);
    headers.set('Cross-Origin-Opener-Policy', 'same-origin');
    headers.set('Cross-Origin-Embedder-Policy', 'require-corp');
    headers.set('Cross-Origin-Resource-Policy', 'same-origin');
    return new Response(response.body, {status: response.status, statusText: response.statusText, headers});
  }));
});
