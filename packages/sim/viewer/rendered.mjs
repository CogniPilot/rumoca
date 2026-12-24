import * as T from './vendor/three.module.mjs';
import {poseToScene} from './frames.mjs';
import {entityLinks, entityMeshId, entityPose} from './render-system.mjs';

export {entityLinks, entityPose, renderPrefix, renderedLayout, scalarOutputs, yawOf} from './render-system.mjs';

// A placeholder for an entity with no mesh: a box 4 m long (forward), 1.6 m
// tall, 2 m wide, standing 0.4 m above its origin, with a darker nose so its
// heading reads. In the object's own axes, forward is x, up is y and left is -z
// (frames.mjs's ENU-to-scene turn).
function placeholderBody(color) {
  const body = new T.Mesh(new T.BoxGeometry(4, 1.6, 2), new T.MeshStandardMaterial({color, roughness: 0.6, metalness: 0.2}));
  body.position.y = 1.2;
  const nose = new T.Mesh(new T.BoxGeometry(0.3, 0.6, 1.6), new T.MeshStandardMaterial({color: 0x1b222b}));
  nose.position.set(2, 0.2, 0);
  body.add(nose);
  return body;
}

// A placeholder link: a disc on the link's left axis (scene -z in its own
// axes), which reads as a wheel, a rotor or a joint.
const linkGeometry = new T.CylinderGeometry(0.4, 0.4, 0.25, 20).rotateX(Math.PI / 2);
const linkMaterial = new T.MeshStandardMaterial({color: 0x16181b, roughness: 0.9});

/**
 * Everything a world renders, in a three.js scene. `loadMesh(meshId)` resolves
 * a body mesh with optional named link nodes (or rejects and keeps the placeholder).
 * Optional `visuals` factories supply a body and link meshes in render-slot
 * order. `update(values)` places every entity and its links from one read.
 */
export function renderedScene(scene, layout, {loadMesh, visuals = [], color = 0x6f7f5a, shadows = false} = {}) {
  const inverse = new T.Quaternion();
  const linkPose = new T.Object3D();
  function lightMeshes(root) {
    if (!shadows) return;
    root.traverse(mesh => {
      if (!mesh.isMesh) return;
      mesh.receiveShadow = true;
      mesh.castShadow = [mesh.material].flat().some(material => !material.transparent);
    });
  }
  const entities = layout.entities.map(({scale}, index) => {
    const visual = visuals[index]?.();
    const body = new T.Group();
    const placeholder = visual?.body ?? placeholderBody(color);
    visual?.body.scale.setScalar(scale);
    body.add(placeholder);
    lightMeshes(body);
    scene.add(body);
    const links = Array.from({length: layout.maxLinks}, (_, index) => {
      const link = new T.Group();
      link.add(visual?.links[index] ?? new T.Mesh(linkGeometry, linkMaterial));
      if (visual?.links[index]) link.scale.setScalar(scale);
      link.visible = false;
      lightMeshes(link);
      scene.add(link);
      return link;
    });
    // The mesh replaces the placeholder once it loads. It is asked for once,
    // at the first step that names one: a world may set meshId after its first step.
    let asked = false, mounted;
    const mesh = meshId => {
      if (asked || !(meshId > 0) || !loadMesh) return;
      asked = true;
      loadMesh(meshId).then(asset => {
        mounted = asset;
        mounted.body.scale.setScalar(scale);
        body.remove(placeholder);
        body.add(mounted.body);
        lightMeshes(mounted.body);
      }, () => {});
    };
    function placeLinks(active) {
      links.forEach((link, k) => {
        const node = mounted?.poseLinks[k];
        link.visible = !node && k < active.length;
        if (link.visible) poseToScene(active[k], link);
        if (!node) return;
        node.visible = k < active.length;
        if (!node.visible) return;
        poseToScene(active[k], linkPose);
        node.position.copy(node.parent.worldToLocal(linkPose.position));
        node.quaternion.copy(node.parent.getWorldQuaternion(inverse).invert().multiply(linkPose.quaternion));
      });
      mounted?.update();
    }
    return {body, links, mesh, placeLinks, lights: visual?.lights};
  });
  return {
    update(values) {
      entities.forEach(({body, mesh, placeLinks}, index) => {
        mesh(entityMeshId(layout, values, index));
        poseToScene(entityPose(layout, values, index), body);
        placeLinks(entityLinks(layout, values, index));
      });
    },
    /** Entity `index`'s placed body, for a camera to follow. */
    body(index) {
      return entities[index].body;
    },
    lights(index, state) {
      entities[index].lights?.(state);
    },
    remove() {
      for (const {body, links} of entities) scene.remove(body, ...links);
    },
  };
}
