// A body-ordered mesh rig shared by different Modelica link-pose sources.
export function createMultibodyRig(THREE, name, bodyNames, physics) {
  const group = new THREE.Group();
  group.name = name;
  const bodies = bodyNames.map(bodyName => {
    const body = new THREE.Group();
    body.name = bodyName;
    group.add(body);
    return body;
  });
  if (physics) {
    group.userData.physicsBodies = physics.links.map(({parent, center, joint}, index) => {
      const frame = bodies[index];
      if (joint) frame.userData.physicsJoint = {axis: joint.axis, label: joint.name, parent: bodies[parent - 1]};
      return {frame, center, label: frame.name};
    });
    group.userData.physicsJointLength = .07;
    group.userData.multibodySpheres = physics.spheres.map(({body, center, radius}) => ({frame: bodies[body - 1], center, radius}));
    group.userData.multibodyHulls = physics.colliders?.map(({body, points, radius}) =>
      ({frame: bodies[body - 1], vertices: points.flat(), radius}));
  }
  return {group, bodies};
}

export function addMultibodyToScene(scene, group) {
  scene.add(group);
  if (!group.userData.multibodySpheres?.length && !group.userData.multibodyHulls?.length) return;
  const rigs = scene.userData.multibodyCollisionRigs ??= new Set();
  rigs.add(group);
  group.addEventListener('removed', () => rigs.delete(group));
}

export function attachLinkVisual(THREE, body, geometry, material, visual) {
  const mesh = new THREE.Mesh(geometry, material);
  mesh.name = visual.mesh;
  mesh.position.fromArray(visual.position);
  mesh.scale.fromArray(visual.scale);
  const [w, x, y, z] = visual.quaternion;
  mesh.quaternion.set(x, y, z, w).normalize();
  body.add(mesh);
  return mesh;
}

// Ocean already uses ENU as its three.js scene frame. The Modelica pose is
// [east, north, up, w, x, y, z], with scalar-first orientation.
export function drawEnuLinkPoses(bodies, prior, following, fraction, target) {
  const interpolate = fraction > 0 && prior !== following;
  for (let i = 0; i < bodies.length; i++) {
    const body = bodies[i];
    const k = i * 7;
    body.position.fromArray(prior, k);
    body.quaternion.set(prior[k + 4], prior[k + 5], prior[k + 6], prior[k + 3]);
    if (interpolate) {
      target.position.fromArray(following, k);
      target.quaternion.set(following[k + 4], following[k + 5], following[k + 6], following[k + 3]);
      body.position.lerp(target.position, fraction);
      body.quaternion.slerp(target.quaternion, fraction);
    }
  }
}
