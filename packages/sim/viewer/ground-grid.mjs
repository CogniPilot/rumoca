import * as T from './vendor/three.module.mjs';
import {ground} from './ground-buffers.mjs';

export function groundGrid(settings, Material = T.MeshStandardMaterial) {
  const group = new T.Group();
  group.rotation.x = -Math.PI / 2;
  for (const {position, normal, triangle, color} of ground(settings)) {
    const geometry = new T.BufferGeometry();
    geometry.setAttribute('position', new T.BufferAttribute(position, 3));
    geometry.setAttribute('normal', new T.BufferAttribute(normal, 3));
    geometry.setIndex(new T.BufferAttribute(triangle, 1));
    group.add(new T.Mesh(geometry, new Material({color: new T.Color().fromArray(color)})));
  }
  group.dispose = () => {
    group.removeFromParent();
    for (const mesh of group.children) {
      mesh.geometry.dispose();
      mesh.material.dispose();
    }
  };
  return group;
}
