import {GLTFLoader} from '../../vendor/gltf-loader.mjs';
import {streamTiles} from '../../world-tile-streaming.mjs';

function release(root) {
  const resources = new Set();
  root.traverse(node => {
    if (!node.isMesh) return;
    resources.add(node.geometry);
    for (const material of [node.material].flat()) {
      resources.add(material);
      for (const value of Object.values(material)) if (value?.isTexture) resources.add(value);
    }
  });
  root.removeFromParent();
  for (const item of resources) item.dispose();
}

export function mountDistricts(scene, map, assetUrl, signal) {
  const loader = new GLTFLoader();
  const tiles = streamTiles(map.tiles, {
    async load(tile, level, signal) {
      const address = assetUrl(tile[level]);
      const response = await fetch(address, {signal});
      if (!response.ok) throw Error('The district tile could not be loaded.');
      const {scene: tileScene} = await loader.parseAsync(await response.arrayBuffer(), new URL('.', address).href);
      return tileScene;
    },
    mount: tile => scene.add(tile),
    release,
  });
  signal.addEventListener('abort', () => tiles.close(), {once: true});
  return {
    ...tiles,
    obstacles(east, north, capacity) {
      const nearby = [];
      for (const tile of map.tiles) {
        const z = -north;
        if (east < tile.minX - 120 || east > tile.maxX + 120 || z < tile.minZ - 120 || z > tile.maxZ + 120) continue;
        for (const box of tile.obstacles) {
          const distance = Math.hypot(east - box[0], north - box[1]) - Math.hypot(box[3], box[4]);
          if (distance < 24) nearby.push({box, distance});
        }
      }
      return nearby.sort((a,b) => a.distance - b.distance).slice(0,capacity).map(row => row.box);
    },
  };
}
