// glTF primitives carry optional shadow roles in material extras. The airfield
// mask also omits unlit displays and lights unless the asset opts them in.
export function vehicleShadowRoles(mesh, projected = false) {
  let cast = false, receive = false;
  const materials = Array.isArray(mesh.material) ? mesh.material : [mesh.material];
  for (const m of materials) {
    if (!m || m.wireframe || m.colorWrite === false || m.opacity === 0) continue;
    cast ||= m.userData?.castsShadow ?? (!m.transparent && !(projected && m.isMeshBasicMaterial));
    receive ||= m.userData?.receivesShadow ?? true;
  }
  return {cast, receive};
}

export function bindVehicleShadows(root) {
  // Hidden links can become visible later, e.g. sharp and swept rotor states.
  root.traverse(mesh => {
    if (!mesh.isMesh || mesh.userData.spawnWire) return;
    const {cast, receive} = vehicleShadowRoles(mesh);
    mesh.castShadow = cast;
    mesh.receiveShadow = receive;
  });
}
