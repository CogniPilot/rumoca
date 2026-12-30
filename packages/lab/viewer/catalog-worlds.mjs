// SPDX-License-Identifier: Apache-2.0

export function geographicWorld(item) {
  return item.kind === 'Worlds' && item.tags?.includes('Geographic');
}

// A static library has no terrain service. A geographic host publishes
// its world and the catalog IDs it supplies in place of local maps.
export function installedCatalog(items) {
  const providers = items.filter(geographicWorld);
  if (!providers.length) return items;
  const retired = new Set(providers.flatMap(item => item.replaces ?? []));
  return items.filter(item => item.kind !== 'Worlds' || geographicWorld(item) ||
    !(item.preview?.terrainId || retired.has(item.id) || retired.has(item.model)));
}
