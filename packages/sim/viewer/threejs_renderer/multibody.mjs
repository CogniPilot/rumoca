import {registerModelContacts} from '../model-contacts.mjs';

// A body-ordered mesh rig shared by Modelica RenderedPort link-pose sources.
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
    group.userData.collisionShapes = physics.spheres.map(({body, center, radius}) => ({
      kind: 'Sphere', frame: bodies[body - 1], center, radius,
    }));
    if (physics.colliders) setMultibodyCollisionPrimitives(THREE, group, bodies, physics.colliders);
    if (physics.spatialInertia) setMultibodySpatialInertia(group,bodies,physics.spatialInertia);
  }
  return {group, bodies};
}

export function addMultibodyToScene(scene, group) {
  scene.add(group);
  const remove = registerModelContacts(scene, group, {
    frame: group,
    geometry: () => group.userData.collisionShapes ?? [],
    bodyInertia: () => group.userData.physicsBodies ?? [],
  });
  group.addEventListener('removed', remove);
}

export function setMultibodyCollisionPrimitives(THREE, group, bodies, shapes) {
  group.userData.collisionShapes = shapes.map(({body, center, points, faces, radius, kind = radius > 0 ? 'Capsule' : 'Box'}) => {
    const frame = bodies[body - 1];
    if (kind === 'Sphere') return {kind,frame,center,radius};
    if (kind === 'Capsule') return {kind,frame,row:[...points[0],...points[1],radius]};
    if (kind === 'Box') return {kind,frame,points};
    const geometry = new THREE.BufferGeometry().setAttribute('position',new THREE.Float32BufferAttribute(points.flat(),3));
    geometry.setIndex(faces.flat().map(index=>index-1));
    const edges=new THREE.EdgesGeometry(geometry,8);
    const coords=edges.getAttribute('position').array;
    edges.dispose();geometry.dispose();
    return {kind:'Wire',frame,coords};
  });
}

// MultiBodyLie spatial inertia stores angular first and is taken about the body origin.
export function spatialInertiaProperties(matrix, offset = 0) {
  const mass = matrix[offset + 21];
  if (!(mass > 0)) return {};
  const center = [matrix[offset + 11] / mass, -matrix[offset + 5] / mass, matrix[offset + 4] / mass];
  const squared = center.reduce((sum, x) => sum + x*x, 0);
  const tensor = center.flatMap((x, i) => center.map((y, j) =>
    matrix[offset + 6*i + j] - mass*((i === j ? squared : 0) - x*y)));
  return {mass, center, tensor};
}

export function setMultibodySpatialInertia(group, bodies, matrix) {
  const previous = group.userData.physicsBodies;
  group.userData.physicsBodies = bodies.map((frame, i) => ({
    ...(previous?.[i] ?? {frame, label: frame.name}), ...spatialInertiaProperties(matrix, 36*i),
  }));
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

export function attachInteractionViews(THREE, bodies, views) {
  return new Map(views.map(view => {
    const anchor = new THREE.Object3D();
    anchor.position.fromArray(view.position);
    if (view.kind === 'mounted') {
      const [w,x,y,z] = view.quaternion;
      anchor.quaternion.set(x,y,z,w);
    }
    bodies[view.body-1].add(anchor);
    return [view.id,{...view,anchor}];
  }));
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
