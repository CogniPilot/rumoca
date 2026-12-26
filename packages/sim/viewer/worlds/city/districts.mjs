import {Box3, Frustum, LoadingManager, Matrix4, TextureLoader, Vector3} from '../../vendor/three.module.mjs';
import {GLTFLoader} from '../../vendor/gltf-loader.mjs';
import {modelBytes} from '../../library-model.mjs';
import {streamTiles} from '../../world-tile-streaming.mjs';

function release(root) {
  const resources = new Set();
  root.traverse(node => {
    if (!node.isMesh) return;
    resources.add(node.geometry);
    if (node.isInstancedMesh) node.dispose();
    for (const material of [node.material].flat()) {
      resources.add(material);
      for (const value of Object.values(material)) if (value?.isTexture) resources.add(value);
    }
  });
  root.removeFromParent();
  for (const item of resources) item.dispose();
}

function sharedTileLoader(signal) {
  const manager = new LoadingManager();
  const loader = new TextureLoader(manager);
  const sources = new Map();
  manager.addHandler(/\.(?:jpg|png)$/i, {
    load(url, onLoad, _progress, onError) {
      if (signal.aborted) return onError(signal.reason);
      if (!sources.has(url)) {
        const pending = new Promise((resolve, reject) => loader.load(url, resolve, undefined, reject));
        sources.set(url, pending);
        void pending.catch(() => sources.delete(url));
      }
      // Each glTF can set its own sampling and color space. The clones share
      // one decoded image and can be disposed as their tiles are unloaded.
      void sources.get(url).then(base => {
        const texture = base.clone();
        texture.needsUpdate = true;
        onLoad(texture);
      }, onError);
    },
  });
  signal.addEventListener('abort', () => sources.clear(), {once: true});
  return new GLTFLoader(manager);
}

export function mountDistricts(scene, map, assetUrl, signal, sceneChanged, prepareTile) {
  const loader = sharedTileLoader(signal);
  const streaming = map.streaming;
  const tiles = streamTiles(map.tiles, {
    near: streaming?.near,
    far: streaming?.far,
    async load(tile, level, signal) {
      const address = assetUrl(tile[level]);
      const {scene: tileScene} = await loader.parseAsync(await modelBytes(address, {signal}), new URL('.', address).href);
      tileScene.traverse(mesh => {
        if (!mesh.isMesh) return;
        const materials = [mesh.material].flat();
        mesh.castShadow = materials.some(material => material.userData.castsShadow);
        mesh.receiveShadow = materials.some(material => material.userData.receivesShadow);
        for (const material of materials) {
          for (const texture of [material.map, material.normalMap, material.roughnessMap]) {
            if (texture) texture.anisotropy = 4;
          }
        }
      });
      prepareTile?.(tileScene);
      return tileScene;
    },
    mount(tile) {
      scene.add(tile);
      sceneChanged?.();
    },
    release(tile) {
      release(tile);
      sceneChanged?.();
    },
  });
  signal.addEventListener('abort', () => tiles.close(), {once: true});
  const frustum = new Frustum();
  const projection = new Matrix4();
  const bounds = streaming?.frustum && new Map(map.tiles.map(tile => [tile.id, new Box3(
    new Vector3(tile.minX - 100, -100, tile.minZ - 100),
    new Vector3(tile.maxX + 100, 240, tile.maxZ + 100),
  )]));
  return {
    ...tiles,
    update(x, z, cameraX, cameraZ, lookahead, camera) {
      if (!bounds) {
        tiles.update(x,z,cameraX,cameraZ,lookahead);
        return;
      }
      camera.updateMatrixWorld();
      frustum.setFromProjectionMatrix(projection.multiplyMatrices(camera.projectionMatrix, camera.matrixWorldInverse));
      tiles.update(x,z,cameraX,cameraZ,lookahead,{
        high: camera.position.y > streaming.height,
        visible: tile => frustum.intersectsBox(bounds.get(tile.id)),
      });
    },
    obstacles(east, north, capacity) {
      return districtObstacles(map, east, north, capacity);
    },
  };
}

export function districtObstacles(map, east, north, capacity) {
  const nearby = [];
  const z = -north;
  for (const tile of map.tiles) {
    if (east < tile.minX - 120 || east > tile.maxX + 120 || z < tile.minZ - 120 || z > tile.maxZ + 120) continue;
    for (const box of tile.obstacles ?? []) {
      const distance = Math.hypot(east - box[0], north - box[1]) - Math.hypot(box[3], box[4]);
      if (distance < 24) nearby.push({box, distance});
    }
  }
  return nearby.sort((a,b) => a.distance - b.distance).slice(0,capacity).map(row => row.box);
}
