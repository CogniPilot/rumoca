import {AttachedBindMode, Float32BufferAttribute, Vector3} from './vendor/three.module.mjs';

// The viewport adapters consume local vertices after skinning and morphing.
// Keep this separate from the asset so Three.js can still skin its original buffers.
export function presentedGeometry({normals = true} = {}) {
  const cache = new WeakMap(), point = new Vector3();
  return mesh => {
    const source = mesh.geometry;
    if (!mesh.isSkinnedMesh && !mesh.morphTargetInfluences?.length) return source;
    let saved = cache.get(mesh);
    if (saved?.source !== source) {
      saved?.geometry.dispose();
      const geometry = source.clone();
      geometry.setAttribute('position', new Float32BufferAttribute(
        new Float32Array(3 * source.getAttribute('position').count), 3));
      geometry.deleteAttribute('normal');
      saved = {source, geometry};
      cache.set(mesh, saved);
      source.addEventListener('dispose', function release() {
        geometry.dispose();
        source.removeEventListener('dispose', release);
        if (cache.get(mesh) === saved) cache.delete(mesh);
      });
    }
    // The adapters update matrixWorld with updateWorldMatrix, which bypasses
    // the SkinnedMesh override of updateMatrixWorld.
    if (mesh.isSkinnedMesh && mesh.bindMode === AttachedBindMode)
      mesh.bindMatrixInverse.copy(mesh.matrixWorld).invert();
    const positions = saved.geometry.getAttribute('position');
    for (let index = 0; index < positions.count; index++) {
      mesh.getVertexPosition(index, point);
      positions.setXYZ(index, point.x, point.y, point.z);
    }
    positions.needsUpdate = true;
    if (normals) saved.geometry.computeVertexNormals();
    if (saved.geometry.boundingSphere) saved.geometry.computeBoundingSphere();
    return saved.geometry;
  };
}
