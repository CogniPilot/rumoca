// Only cull individual details below a pixel. Preserve lights and the silhouette
// even beyond visual range, and leave the pilot's own instruments untouched.
export function remoteDetail(bodies,api) {
  function bright({emissive,emissiveIntensity}) {
    return emissive && api.partLit(emissive.r,emissive.g,emissive.b,emissiveIntensity);
  }
  const subjects=bodies.map(body=>{
    body.updateWorldMatrix(true,true);
    const parts=[];
    body.traverse(mesh=>{
      if (!mesh.isMesh || mesh.isInstancedMesh || mesh.isSkinnedMesh || mesh.morphTargetInfluences) return;
      const {geometry,material}=mesh;
      if (mesh.children.length || Array.isArray(material)) return;
      if (!geometry.boundingSphere) geometry.computeBoundingSphere();
      const size=api.partDiameter(geometry.boundingSphere.radius,mesh.matrixWorld.getMaxScaleOnAxis());
      if (size>0) parts.push({mesh,size});
    });
    parts.sort((a,b)=>a.size-b.size);
    return {body,parts,extent:parts.at(-1)?.size??0};
  });
  const hidden=[];
  const direction=bodies[0]?.position.clone(),delta=direction?.clone();
  function restore() {
    for (const mesh of hidden) mesh.visible=true;
    hidden.length=0;
  }
  return (camera,height)=>{
    if (!direction || !camera.isPerspectiveCamera || !(height>0)) return;
    camera.getWorldDirection(direction);
    for (const {body,parts,extent} of subjects) {
      if (!body.visible) continue;
      delta.subVectors(body.position,camera.position);
      const cutoff=api.remoteCutoff([delta.x,delta.y,delta.z],[direction.x,direction.y,direction.z],
        extent,height,camera.projectionMatrix.elements[5]);
      for (const {mesh,size} of parts) {
        if (size>=cutoff) break;
        if (!mesh.visible || mesh.children.length || bright(mesh.material)) continue;
        mesh.visible=false;
        hidden.push(mesh);
      }
    }
    return restore;
  };
}
