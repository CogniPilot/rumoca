// Bound the rendered skin in longitudinal sections. Assign complete triangles
// to a section so a surface between two vertices is covered as well.
export function skinCameraGuard(T, group, presentation) {
  const {settings, cameraBand, cameraClearance, cameraStep} = presentation;
  const sections = Array.from({length: settings.cameraSections}, () => ({parts: [], box: new T.Box3()}));
  const point = new T.Vector3(), delta = new T.Vector3();
  group.traverse(mesh => {
    if (!mesh.isSkinnedMesh) return;
    const geometry = mesh.geometry;
    const {position, skinIndex, skinWeight} = geometry.attributes;
    geometry.computeBoundingBox();
    const {min, max} = geometry.boundingBox;
    const members = sections.map(() => new Uint8Array(position.count));
    const indices = geometry.index?.array;
    for (let i = 0; i < (indices?.length ?? position.count); i += 3) {
      const a = indices?.[i] ?? i, b = indices?.[i+1] ?? i+1, c = indices?.[i+2] ?? i+2;
      const {band} = cameraBand({za: position.getZ(a), zb: position.getZ(b), zc: position.getZ(c),
        startZ: min.z, endZ: max.z, count: sections.length});
      members[band][a] = members[band][b] = members[band][c] = 1;
    }
    const parts = sections.map(() => new Map());
    const morph = geometry.morphAttributes.position?.[mesh.morphTargetDictionary?.[settings.cameraMorph]];
    for (let i = 0; i < position.count; i++) {
      point.fromBufferAttribute(position, i);
      if (morph) {
        delta.fromBufferAttribute(morph, i);
        if (geometry.morphTargetsRelative) delta.add(point);
      }
      for (let w = 0; w < skinWeight.itemSize; w++) {
        if (skinWeight.getComponent(i, w) <= 0) continue;
        const bone = skinIndex.getComponent(i, w);
        for (let band = 0; band < sections.length; band++) {
          if (!members[band][i]) continue;
          let box = parts[band].get(bone);
          if (!box) {
            box = new T.Box3();
            parts[band].set(bone, box);
            sections[band].parts.push({mesh, bone, box});
          }
          box.expandByPoint(point);
          if (morph) box.expandByPoint(delta);
        }
      }
    }
  });
  const frame = new T.Matrix4(), transform = new T.Matrix4(), posed = new T.Box3();
  const ray = new T.Ray(), exit = new T.Vector3();
  return camera => {
    group.updateMatrixWorld(true);
    frame.copy(group.matrixWorld).invert();
    ray.origin.copy(camera.position).applyMatrix4(frame);
    camera.getWorldDirection(ray.direction).negate().transformDirection(frame);
    const {padding} = cameraClearance({fovDegrees: camera.fov, zoom: camera.zoom,
      nearDistance: camera.near, aspect: camera.aspect});
    let moved = false;
    for (const {parts,box} of sections) {
      box.makeEmpty();
      for (const {mesh,bone,box:rest} of parts) {
        const rig = mesh.skeleton;
        transform.multiplyMatrices(frame,mesh.matrixWorld).multiply(mesh.bindMatrixInverse)
          .multiply(rig.bones[bone].matrixWorld).multiply(rig.boneInverses[bone]).multiply(mesh.bindMatrix);
        box.union(posed.copy(rest).applyMatrix4(transform));
      }
      box.expandByScalar(padding);
    }
    // Walk through overlapping sections in the viewing direction back toward
    // the eye. This keeps panning and orbiting usable at the zoom limit.
    for (let pass = 0; pass < sections.length; pass++) {
      let step = 0;
      for (const {box} of sections) {
        if (box.containsPoint(ray.origin) && ray.intersectBox(box,exit))
          step = cameraStep({farthest: step, exitDistance: exit.distanceTo(ray.origin)}).distance;
      }
      if (!step) break;
      ray.origin.addScaledVector(ray.direction, step);
      moved = true;
    }
    if (moved) camera.position.copy(ray.origin).applyMatrix4(group.matrixWorld);
  };
}
