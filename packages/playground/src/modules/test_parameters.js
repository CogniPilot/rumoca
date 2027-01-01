// The browser smoke test drives the playground through its address. Its
// parameters count only on the machine that serves the page.
const LOOPBACK_HOSTS = new Set(['127.0.0.1', 'localhost', '[::1]']);

export function testParameters(location) {
    return new URLSearchParams(LOOPBACK_HOSTS.has(location.hostname) ? location.search : '');
}
