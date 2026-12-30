import {sceneKit as T} from './frames.mjs';

const identity = new T.Matrix4();

// Survey GLBs use interleaved vertex streams and may share one position
// accessor between lawn and paving. Only submit triangles of this material.
function worldPositions(attribute, matrix) {
  const direct = matrix.equals(identity);
  if (direct && !attribute.isInterleavedBufferAttribute && attribute.array instanceof Float32Array) {
    return attribute.array;
  }
  const values = new Float32Array(attribute.count * 3);
  const point = new T.Vector3();
  for (let i = 0; i < attribute.count; ++i) {
    point.fromBufferAttribute(attribute,i);
    if (!direct) point.applyMatrix4(matrix);
    point.toArray(values,3*i);
  }
  return values;
}

function triangles({attributes, index, drawRange}, group) {
  const total = index?.count ?? attributes.position.count;
  const start = Math.max(drawRange.start,group.start);
  const end = Math.min(total,drawRange.start+drawRange.count,group.start+group.count);
  if (end <= start) return;
  if (!index) return Uint32Array.from({length:end-start},(_,i) => start+i);
  const slice = index.array.subarray(start,end);
  return slice instanceof Uint32Array ? slice : new Uint32Array(slice);
}

function patchGeometry(patch, positions) {
  const geometry = new T.BufferGeometry();
  geometry.setAttribute('position',new T.BufferAttribute(positions,3));
  geometry.setAttribute('color',new T.BufferAttribute(patch.colors(),4));
  geometry.setAttribute('normal',new T.BufferAttribute(patch.normals(),3));
  geometry.setAttribute('uv',new T.BufferAttribute(patch.uv(),2));
  geometry.setIndex(new T.BufferAttribute(patch.indices(),1));
  return geometry;
}

export function mountTurf(scene, Turf, prepare) {
  const turf = new Turf();
  const sources = new Map(), patches = new Map();
  const material = new T.MeshStandardMaterial({name:'Lawn sprouts',color:0xffffff,vertexColors:true,side:T.DoubleSide});
  material.userData.treeMotion = 3;
  let next = 1;

  function register(mesh, ids) {
    if (!mesh.isMesh) return;
    const {geometry,material} = mesh;
    const groups = Array.isArray(material) ? geometry.groups : [geometry.drawRange];
    for (const group of groups) {
      const name = Array.isArray(material) ? material[group.materialIndex]?.name
        : mesh.userData.surveyMaterialName ?? material?.name;
      if (!name || !Turf.accepts(name)) continue;
      const indices = triangles(geometry,group);
      if (!indices) continue;
      mesh.updateWorldMatrix(true,false);
      const matrix = mesh.isInstancedMesh ? new T.Matrix4() : mesh.matrixWorld;
      for (let i=0; i<(mesh.isInstancedMesh ? mesh.count : 1); ++i) {
        if (mesh.isInstancedMesh) {
          mesh.getMatrixAt(i,matrix);
          matrix.premultiply(mesh.matrixWorld);
        }
        const positions = worldPositions(geometry.attributes.position,matrix);
        try {
          turf.add(next,name,positions,indices);
          ids.push(next++);
        } catch (error) {
          console.warn('Could not sample survey material',name,error);
        }
      }
    }
  }

  function remove(root) {
    for (const id of sources.get(root) ?? []) turf.remove(id);
    sources.delete(root);
  }
  function add(root) {
    const ids = [];
    sources.set(root,ids);
    try {
      root.traverse(mesh => register(mesh,ids));
    } catch (error) {
      remove(root);
      throw error;
    }
  }

  function retire(key) {
    const mesh = patches.get(key);
    if (!mesh) return;
    mesh.removeFromParent();
    mesh.geometry.dispose();
    patches.delete(key);
  }
  function update({x,y,z}) {
    const changes = turf.update(x,y,z);
    try {
      for (const patch of changes) {
        const key = patch.key(), positions = patch.positions();
        retire(key);
        if (!positions.length) continue;
        const mesh = new T.Mesh(patchGeometry(patch,positions),material);
        mesh.castShadow = false;
        mesh.receiveShadow = true;
        mesh.userData.sceneryDetail = true;
        patches.set(key,mesh);
        prepare?.(mesh);
        scene.add(mesh);
      }
    } finally {
      for (const patch of changes) patch.free();
    }
  }
  function dispose() {
    for (const root of sources.keys()) remove(root);
    for (const key of patches.keys()) retire(key);
    material.dispose();
    turf.free();
  }
  return {add,remove,update,dispose};
}
