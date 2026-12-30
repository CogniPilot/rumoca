// Present additional Modelica Render systems. Each slot is one ID and one ENU pose.
import {Group, poseToScene} from './frames.mjs';
import {poseAt} from './render-system.mjs';
import {scenePacketRows} from './generated/scene-projections.mjs';
import {loadModel} from './library-model.mjs';
import {modelAssetUrl} from './worlds.mjs';

function dispose(root) {
  const resources = new Set();
  root.traverse(node => {
    if (node.geometry) resources.add(node.geometry);
    for (const material of [node.material].flat()) {
      if (!material) continue;
      resources.add(material);
      for (const value of Object.values(material)) if (value?.isTexture) resources.add(value);
    }
  });
  for (const resource of resources) resource.dispose();
}

export function bindInstances(parent, sets, {surface, signal, redraw, stop}) {
  const nodes = [], sources = [];
  signal.addEventListener('abort', () => {
    for (const node of nodes) node.removeFromParent();
    for (const source of sources) dispose(source);
  }, {once:true});
  for (const {model, asset, first, count, path} of sets) {
    const group = Array.from({length:count}, (_, i) => {
      const node = new Group();
      node.name = path + ' [' + (first + i) + ']';
      node.visible = false;
      parent.add(node);
      nodes.push(node);
      return node;
    });
    loadModel(modelAssetUrl(model, asset), undefined, {signal}).then(({scene}) => {
      if (signal.aborted) return dispose(scene);
      sources.push(scene);
      surface?.apply(scene);
      for (const node of group) node.add(scene.clone(true));
      redraw();
    }).catch(error => { if (!signal.aborted) stop(error); });
  }
  const slots = nodes.map((_, i) => scenePacketRows(i));
  const length = scenePacketRows(nodes.length).identifier;
  return values => {
    if (values?.length !== length) throw Error('Incomplete ECS render frame');
    for (let i=0; i<nodes.length; ++i) {
      const node = nodes[i], id = values[slots[i].identifier];
      node.userData.entityId = id;
      node.visible = id > 0;
      if (node.visible) poseToScene(poseAt(values, 0, slots[i].root), node);
    }
  };
}
