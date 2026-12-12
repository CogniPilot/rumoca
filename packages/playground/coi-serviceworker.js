/*! coi-serviceworker v0.1.7 - Guido Zuidhof and contributors, licensed under MIT */
// Modified for Rumoca's site: the site publishes each WebAssembly module only
// gzip-compressed, as x.wasm.gz, and this worker answers every same-origin
// request for x.wasm by decompressing it. The cross-origin isolation headers
// go only to the playground (the page at this worker's own folder) and what
// it loads; every other page, /sim among them, is served as the host serves
// it, not isolated. Any other page that loads this script registers the worker
// and, the first time, reloads once under it.
let coepCredentialless = false;
if (typeof window === 'undefined') {
    // fetchModule: x.wasm from x.wasm.gz (shared with /sim's fw/ and sitl/ workers).
    importScripts("wasm-gzip.js");
    self.addEventListener("install", () => self.skipWaiting());
    self.addEventListener("activate", (event) => event.waitUntil(self.clients.claim()));

    self.addEventListener("message", (ev) => {
        if (!ev.data) {
            return;
        } else if (ev.data.type === "deregister") {
            self.registration
                .unregister()
                .then(() => {
                    return self.clients.matchAll();
                })
                .then(clients => {
                    clients.forEach((client) => client.navigate(client.url));
                });
        } else if (ev.data.type === "coepCredentialless") {
            coepCredentialless = ev.data.value;
        }
    });

    // The isolated page: the playground, at this worker's own folder.
    const isolatedPage = (address) => {
        const url = new URL(address);
        const scope = self.registration.scope;
        const page = url.origin + url.pathname;
        return page === scope || page === scope + "index.html";
    };

    // Whether a response belongs to the isolated page: the page itself, or
    // something it requests (its worker scripts and its subresources). A
    // request made by a worker gets no isolation headers: the playground
    // starts its compiler worker from the page, and the published compiler
    // starts no thread pool. A worker started by a worker would need them.
    //
    // The requesting page is looked up among the window clients, never with
    // clients.get: that waits until its client is execution ready, and a
    // module worker is not ready until the very imports it is requesting have
    // loaded. Firefox honours the wait, so every module worker's startup
    // deadlocked there, silently (/sim's ocean worlds never answered).
    const forIsolatedPage = async (event) => {
        if (event.request.mode === "navigate") return isolatedPage(event.request.url);
        if (!event.clientId) return false;
        const windows = await self.clients.matchAll({type: "window"});
        const client = windows.find((candidate) => candidate.id === event.clientId);
        return Boolean(client) && isolatedPage(client.url);
    };

    const isolate = (response) => {
        if (response.status === 0) {
            return response;
        }

        const newHeaders = new Headers(response.headers);
        newHeaders.set("Cross-Origin-Embedder-Policy",
            coepCredentialless ? "credentialless" : "require-corp"
        );
        if (!coepCredentialless) {
            newHeaders.set("Cross-Origin-Resource-Policy", "cross-origin");
        }
        newHeaders.set("Cross-Origin-Opener-Policy", "same-origin");

        return new Response(response.body, {
            status: response.status,
            statusText: response.statusText,
            headers: newHeaders,
        });
    };

    self.addEventListener("fetch", function (event) {
        const r = event.request;
        if (r.cache === "only-if-cached" && r.mode !== "same-origin") {
            return;
        }

        event.respondWith((async () => {
            if (!await forIsolatedPage(event)) {
                return self.fetchModule(r);
            }
            const request = (coepCredentialless && r.mode === "no-cors")
                ? new Request(r, {
                    credentials: "omit",
                })
                : r;
            return isolate(await self.fetchModule(request));
        })().catch((e) => {
            console.error(e);
            return Response.error();
        }));
    });

} else {
    (() => {
        const script = new URL(window.document.currentScript.src);
        // This worker registers as coi-serviceworker.js?gz=1, an address a page
        // can check: a browser may still have an older worker of the site
        // controlling the page, one that asks the host for x.wasm.
        const worker = new URL(script);
        worker.search = "?gz=1";
        const folder = new URL("./", script).href;
        const page = window.location.origin + window.location.pathname;
        const controller = navigator.serviceWorker && navigator.serviceWorker.controller;
        if ((page !== folder && page !== folder + "index.html") || (controller && !siteWorker(controller))) {
            // A page whose tag says data-readable (the books) is read without
            // the worker; only its live examples need it.
            underSiteWorker(worker, "readable" in window.document.currentScript.dataset);
            return;
        }

        const reloadedBySelf = window.sessionStorage.getItem("coiReloadedBySelf");
        window.sessionStorage.removeItem("coiReloadedBySelf");
        const coepDegrading = (reloadedBySelf == "coepdegrade");

        // You can customize the behavior of this script through a global `coi` variable.
        const coi = {
            shouldRegister: () => !reloadedBySelf,
            shouldDeregister: () => false,
            coepCredentialless: () => true,
            coepDegrade: () => true,
            doReload: () => window.location.reload(),
            quiet: false,
            ...window.coi
        };

        const n = navigator;
        const controlling = n.serviceWorker && n.serviceWorker.controller;

        // Record the failure if the page is served by serviceWorker.
        if (controlling && !window.crossOriginIsolated) {
            window.sessionStorage.setItem("coiCoepHasFailed", "true");
        }
        const coepHasFailed = window.sessionStorage.getItem("coiCoepHasFailed");

        if (controlling) {
            // Reload only on the first failure.
            const reloadToDegrade = coi.coepDegrade() && !(
                coepDegrading || window.crossOriginIsolated
            );
            n.serviceWorker.controller.postMessage({
                type: "coepCredentialless",
                value: (reloadToDegrade || coepHasFailed && coi.coepDegrade())
                    ? false
                    : coi.coepCredentialless(),
            });
            if (reloadToDegrade) {
                window.sessionStorage.setItem("coiReloadedBySelf", "coepdegrade");
                coi.doReload("coepdegrade");
            }

            if (coi.shouldDeregister()) {
                n.serviceWorker.controller.postMessage({ type: "deregister" });
            }
        }

        // If we're already coi: do nothing. Perhaps it's due to this script doing its job, or COOP/COEP are
        // already set from the origin server. Also if the browser has no notion of crossOriginIsolated, just give up here.
        if (window.crossOriginIsolated !== false || !coi.shouldRegister()) return;

        if (!window.isSecureContext) {
            return;
        }

        // In some environments (e.g. Firefox private mode) this won't be available
        if (!n.serviceWorker) {
            !coi.quiet && console.error("COOP/COEP Service Worker not registered, perhaps due to private mode.");
            return;
        }

        n.serviceWorker.register(worker.href).then(
            (registration) => {

                registration.addEventListener("updatefound", () => {
                    window.sessionStorage.setItem("coiReloadedBySelf", "updatefound");
                    coi.doReload();
                });

                // If the registration is active, but it's not controlling the page
                if (registration.active && !n.serviceWorker.controller) {
                    window.sessionStorage.setItem("coiReloadedBySelf", "notcontrolling");
                    coi.doReload();
                }
            },
            (err) => {
                !coi.quiet && console.error("COOP/COEP Service Worker failed to register:", err);
            }
        );
    })();
}

// Whether a controlling worker is this one (registered with ?gz=1).
function siteWorker(controller) {
    return Boolean(controller) && new URL(controller.scriptURL).searchParams.get("gz") === "1";
}

// A page that is not under this worker yet, and any page but the playground:
// its WebAssembly is published gzipped, so it runs only under this worker. A
// page that some other worker or none controls registers this one, waits
// until it takes the page over, and reloads once (the address, with its query,
// is kept). A page that is nothing without its modules (/sim) stops first, so
// it loads nothing before then; a readable page (a book) keeps loading, and
// only its live examples wait for the reload. Where there is no worker to
// register, or it does not take over within 15 s, the page says so instead of
// failing on a missing file, and a readable page keeps its content.
function underSiteWorker(worker, readable) {
    const n = navigator;
    if (n.serviceWorker && siteWorker(n.serviceWorker.controller)) {
        window.sessionStorage.removeItem("rumocaWorkerReload");
        return;
    }
    const explain = () => {
        const note = document.createElement("p");
        note.setAttribute("role", "alert");
        note.style.cssText = "margin:2em auto;max-width:36em;padding:1em;font:16px/1.5 system-ui,sans-serif;"
            + "background:#fff3cd;color:#3d2c00;border:1px solid #c9a227;border-radius:6px";
        note.textContent = (readable
            ? "The live examples on this page need a service worker, and this browser did not start one. "
            : "This page needs a service worker to load its simulations, and this browser did not start one. ")
            + "Service workers are off in some private windows and when a site's storage is blocked. "
            + "Allow them for this site, then reload the page.";
        (document.body || document.documentElement).prepend(note);
    };
    const reloaded = window.sessionStorage.getItem("rumocaWorkerReload");
    if (!window.isSecureContext || !n.serviceWorker || reloaded) {
        window.sessionStorage.removeItem("rumocaWorkerReload");
        if (document.readyState === "loading") document.addEventListener("DOMContentLoaded", explain, {once: true});
        else explain();
        return;
    }
    // Nothing else of a page that needs its modules loads until it runs under
    // this worker.
    if (!readable) window.stop();
    const takenOver = new Promise((done) => {
        n.serviceWorker.addEventListener("controllerchange", () => {
            if (siteWorker(n.serviceWorker.controller)) done();
        });
    });
    const stalled = new Promise((_, reject) => setTimeout(() => reject(new Error("The worker did not start.")), 15000));
    // Already active (a reload that bypassed it, such as Shift+reload): an
    // ordinary reload runs under it. Otherwise wait for it to take over.
    n.serviceWorker.register(worker.href).then((registration) => {
        if (registration.active && siteWorker(registration.active)) return undefined;
        return Promise.race([takenOver, stalled]);
    }).then(() => {
        window.sessionStorage.setItem("rumocaWorkerReload", "1");
        window.location.reload();
    }, explain);
}
