import {sceneKit as T} from './frames.mjs';

const empty = new Float32Array(0);

function bindSkin(mesh, normals) {
  if (!T.native?.Skin || !mesh.skeleton || !Object.hasOwn(mesh.skeleton, 'inverses')) return;
  const source = mesh.geometry, {position, normal, skinIndex, skinWeight} = source.attributes;
  const skin = new T.native.Skin(mesh.matrixWorld, position.array, normals && normal ? normal.array : empty,
    skinIndex.array, skinWeight.array, mesh.skeleton.inverses ?? empty,
    normals && !normal ? source.getIndex()?.array ?? [] : []);
  for (const bone of mesh.skeleton.bones) skin.bind(bone.matrixWorld);
  return skin;
}

// Preserve the authored buffers. A skin retains live world-transform handles,
// so the viewport only passes destination arrays after the initial bind.
export function presentedGeometry({normals = true} = {}) {
  const cache = new WeakMap();
  let point;
  function prepare(mesh) {
    const source = mesh.geometry;
    const skin = bindSkin(mesh, normals);
    const geometry = source.clone();
    const fresh = () => new T.Float32BufferAttribute(new Float32Array(3 * source.getAttribute('position').count), 3);
    geometry.setAttribute('position', fresh());
    if (normals && skin) geometry.setAttribute('normal', fresh());
    else delete geometry.attributes.normal;
    const saved = {source, geometry, skin, skeleton:mesh.skeleton, release};
    function release() {
      source.removeEventListener('dispose', release);
      if (cache.get(mesh) === saved) cache.delete(mesh);
      geometry.dispose();
      skin?.free();
    }
    cache.set(mesh, saved);
    source.addEventListener('dispose', release);
    return saved;
  }
  return mesh => {
    const source = mesh.geometry;
    if (!mesh.isSkinnedMesh && !mesh.morphTargetInfluences?.length) return source;
    let saved = cache.get(mesh);
    if (saved?.source !== source || saved.skeleton !== mesh.skeleton) {
      saved?.release();
      saved = prepare(mesh);
    }
    const {geometry, skin} = saved;
    const positions = geometry.getAttribute('position');
    if (skin) {
      const normal = geometry.getAttribute('normal');
      skin.deform(positions.array, normal?.array ?? empty);
      if (normal) normal.needsUpdate = true;
    } else {
      // Three's attached bind matrix follows updateMatrixWorld, while these
      // viewports update their object graph with updateWorldMatrix.
      if (mesh.isSkinnedMesh && mesh.bindMode === T.AttachedBindMode)
        mesh.bindMatrixInverse.copy(mesh.matrixWorld).invert();
      point ??= new T.Vector3();
      for (let i = 0; i < positions.count; i++) {
        mesh.getVertexPosition(i, point);
        positions.setXYZ(i, point.x, point.y, point.z);
      }
      if (normals) geometry.computeVertexNormals();
    }
    positions.needsUpdate = true;
    if (geometry.boundingSphere || geometry.boundingBox) geometry.computeBoundingSphere();
    return geometry;
  };
}
