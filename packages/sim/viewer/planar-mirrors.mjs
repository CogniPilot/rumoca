import {
  BufferAttribute, Frustum, Matrix4, MeshBasicMaterial, PerspectiveCamera, Vector3, WebGLRenderTarget,
} from './vendor/three.module.mjs';

function reflection(mesh, width, height) {
  const target = new WebGLRenderTarget(384, Math.max(48, Math.round(384 * height / width)));
  const {geometry, material} = mesh;
  const surface = geometry.clone();
  const positions = surface.getAttribute('position');
  const uv = new Float32Array(positions.count * 2);
  for (let vertex = 0; vertex < positions.count; vertex++) {
    // The reflected eye views the mirror from behind its plane. Its screen
    // left corresponds to the positive local X edge of the physical mirror.
    uv[2 * vertex] = .5 - positions.getX(vertex) / width;
    uv[2 * vertex + 1] = .5 + positions.getY(vertex) / height;
  }
  surface.setAttribute('uv', new BufferAttribute(uv, 2));
  const display = new MeshBasicMaterial({map: target.texture});
  return {
    mesh, width, height, target,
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
    const distance = -offset.dot(normal);
    if (distance <= .01) return false;

    camera.position.copy(eyePosition).addScaledVector(normal, -2 * distance);
    camera.up.setFromMatrixColumn(mesh.matrixWorld, 1).normalize();
    camera.lookAt(aim.copy(camera.position).add(normal));
    camera.updateMatrixWorld();

    // Use the glass edges as the sides of the viewing volume. The near plane
    // lies just past the glass to clip things between it and the virtual eye.
    camera.near = distance + .001;
    camera.far = far;
    const x = offset.dot(right.crossVectors(normal, camera.up));
    const y = offset.dot(camera.up);
    mesh.getWorldScale(scale);
    const halfWidth = width * scale.x / 2, halfHeight = height * scale.y / 2;
    const nearScale = camera.near / distance;
    camera.projectionMatrix.makePerspective(
      (x - halfWidth) * nearScale, (x + halfWidth) * nearScale,
      (y + halfHeight) * nearScale, (y - halfHeight) * nearScale, camera.near, camera.far,
    );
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
    nextFrame = now + 1000 / 24;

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
            !view.place(mesh, eyePosition, width, height, Math.min(eye.far, 180))) return;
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
