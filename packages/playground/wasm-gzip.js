// The site publishes each WebAssembly module only gzip-compressed, as x.wasm.gz.
// A service worker of the site imports this script and fetches a module with
// fetchModule: a same-origin request for x.wasm is answered from x.wasm.gz,
// decompressed, and a host that serves the plain module (a development
// server) is asked for that instead. Any other request is fetched as it is.
// The site's three workers use it: the one at the site's root, and the
// isolation workers of /sim's fw/ and sitl/ folders.
self.fetchModule = async (input, init) => {
    const request = input instanceof Request && init === undefined ? input : new Request(input, init);
    const url = new URL(request.url);
    if (request.method !== "GET" || url.origin !== self.location.origin || !url.pathname.endsWith(".wasm")) {
        return fetch(request);
    }
    url.pathname += ".gz";
    // The compressed bytes cannot match an integrity digest of the module.
    const packed = await fetch(url, {credentials: request.credentials, cache: request.cache, signal: request.signal});
    if (!packed.ok) return fetch(request);
    // Only a plain same-origin answer is the site's own module: one a redirect
    // took to another origin is refused, not served as this site's.
    if (packed.type !== "basic" || new URL(packed.url).origin !== self.location.origin) return Response.error();
    return new Response(packed.body.pipeThrough(new DecompressionStream("gzip")), {
        status: 200,
        headers: {"Content-Type": "application/wasm"},
    });
};
