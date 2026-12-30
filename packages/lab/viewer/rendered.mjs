import {sceneKit as T, poseToScene, placeChild} from './frames.mjs';
import {renderedEntity} from './render-system.mjs';
import {sceneFallback} from './generated/scene-projections.mjs';

export {entityLinks, entityPose, renderPrefix, renderedLayout, scalarOutputs, yawOf} from './render-system.mjs';

const fallback = sceneFallback();
function placeholderBody(color) {
  const {length, height, width, center, roughness, metalness, noseLength, noseHeight, noseWidth, noseX, noseY, nosePaint} = fallback;
  const body = new T.Mesh(new T.BoxGeometry(length, height, width), new T.MeshStandardMaterial({color, roughness, metalness}));
  body.position.y = center;
  const nose = new T.Mesh(new T.BoxGeometry(noseLength, noseHeight, noseWidth), new T.MeshStandardMaterial({color: nosePaint}));
  nose.position.set(noseX, noseY, 0);
  body.add(nose);
  return body;
}

const {linkRadius, linkDepth, linkSides, linkTilt, linkPaint, linkRoughness} = fallback;
const linkGeometry = new T.CylinderGeometry(linkRadius, linkRadius, linkDepth, linkSides).rotateX(linkTilt);
const linkMaterial = new T.MeshStandardMaterial({color: linkPaint, roughness: linkRoughness});

/**
 * Everything a world renders, in a three.js scene. `loadMesh(meshId)` resolves
 * a body mesh with optional named link nodes (or rejects and keeps the placeholder).
 * Optional `visuals` factories supply a body and link meshes in render-slot
 * order. `update(values)` places every entity and its links from one read.
 */
export function renderedScene(scene, layout, {loadMesh, visuals = [], color = fallback.bodyPaint, shadows = false} = {}) {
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
        placeChild(node,linkPose,inverse);
      });
      mounted?.update();
    }
    return {body, links, mesh, placeLinks, lights: visual?.lights};
  });
  return {
    update(values) {
      entities.forEach(({body, mesh, placeLinks}, index) => {
        const entity = renderedEntity(layout, values, index);
        mesh(entity.meshId);
        poseToScene(entity, body);
        placeLinks(entity.links);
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
