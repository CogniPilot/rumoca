import {
  BufferAttribute, Frustum, Matrix4, MeshBasicMaterial, PerspectiveCamera, Vector3, WebGLRenderTarget,
} from './vendor/three.module.mjs';
import {cameraGlass, cameraMirror} from './generated/earth-materials.mjs';

function reflection(mesh, width, height) {
  const {columns, rows, intervalMs} = cameraGlass(width, height, 0, 0);
  const target = new WebGLRenderTarget(columns, rows);
  const {geometry, material} = mesh;
  const surface = geometry.clone();
  const positions = surface.getAttribute('position');
  const uv = new Float32Array(positions.count * 2);
  for (let vertex = 0; vertex < positions.count; vertex++) {
    const {u, v} = cameraGlass(width, height, positions.getX(vertex), positions.getY(vertex));
    uv[2 * vertex] = u;
    uv[2 * vertex + 1] = v;
  }
  surface.setAttribute('uv', new BufferAttribute(uv, 2));
  const display = new MeshBasicMaterial({map: target.texture});
  return {
    mesh, width, height, target, intervalMs,
    show() { mesh.geometry = surface; mesh.material = display; },
    dispose() {
      mesh.geometry = geometry;
      mesh.material = material;
      display.dispose();
      surface.dispose();
      target.dispose();
    },
  };
}

export function mirrorView(camera = new PerspectiveCamera()) {
  const center = new Vector3(), offset = new Vector3(), right = new Vector3();
  const normal = new Vector3(), aim = new Vector3(), scale = new Vector3();
  function place(mesh, eyePosition, width, height, far) {
    mesh.getWorldPosition(center);
    normal.setFromMatrixColumn(mesh.matrixWorld, 2).normalize();
    offset.subVectors(center, eyePosition);
    const up = aim.setFromMatrixColumn(mesh.matrixWorld, 1).normalize();
    const x = offset.dot(right.crossVectors(normal, up));
    const y = offset.dot(up);
    mesh.getWorldScale(scale);
    const view = cameraMirror(offset.dot(normal), x, y, width, height, scale.x, scale.y, far);
    if (!view.visible) return false;
    camera.position.copy(eyePosition).addScaledVector(normal, view.shift);
    camera.up.copy(up);
    camera.lookAt(aim.copy(camera.position).add(normal));
    camera.updateMatrixWorld();
    camera.near = view.nearDistance;
    camera.far = view.farDistance;
    camera.projectionMatrix.makePerspective(view.left, view.right, view.top, view.bottom, camera.near, camera.far);
    camera.projectionMatrixInverse.copy(camera.projectionMatrix).invert();
    return true;
  }
  return {camera, place};
}

export function mountPlanarMirrors(renderer, signal) {
  const view = mirrorView();
  const frustum = new Frustum(), projection = new Matrix4(), eyePosition = new Vector3();
  let body, surfaces = [], nextFrame = 0;
  function focus(owner) {
    if (owner === body) return;
    for (const surface of surfaces) surface.dispose();
    surfaces = [];
    body = owner;
    owner?.traverse(mesh => {
      const aperture = mesh.userData.planarMirror;
      if (mesh.isMesh && Array.isArray(aperture)) surfaces.push(reflection(mesh, ...aperture));
    });
    nextFrame = 0;
  }
  signal.addEventListener('abort', () => focus(undefined), {once: true});
  return function update(scene, eye, owner) {
    focus(owner);
    const now = performance.now();
    if (!surfaces.length || now < nextFrame) return;
    nextFrame = now + surfaces[0].intervalMs;

    eye.getWorldPosition(eyePosition);
    frustum.setFromProjectionMatrix(projection.multiplyMatrices(eye.projectionMatrix, eye.matrixWorldInverse));
    const previous = renderer.getRenderTarget();
    const visibility = surfaces.map(({mesh}) => mesh.visible);
    surfaces.forEach(({mesh}) => { mesh.visible = false; });
    try {
      surfaces.forEach((surface, index) => {
        const {mesh, width, height, target} = surface;
        mesh.updateWorldMatrix(true, false);
        if (!visibility[index] || !frustum.intersectsObject(mesh) ||
            !view.place(mesh, eyePosition, width, height, eye.far)) return;
        renderer.setRenderTarget(target);
        renderer.clear();
        renderer.render(scene, view.camera);
        surface.show();
      });
    } finally {
      renderer.setRenderTarget(previous);
      surfaces.forEach(({mesh}, index) => { mesh.visible = visibility[index]; });
    }
  };
}
