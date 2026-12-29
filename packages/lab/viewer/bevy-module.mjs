// Keep the Wasm binary and its generated bindings on the same site revision.
export async function bevyModule(bindings) {
  const url = new URL(bindings);
  const api = await import(url.href);
  url.pathname = url.pathname.replace(/\.js$/, '_bg.wasm');
  await api.default({module_or_path: url});
  return api;
}
