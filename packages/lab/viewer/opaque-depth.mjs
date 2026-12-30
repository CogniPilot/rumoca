import {sceneKit} from './frames.mjs';

const captures = new WeakMap();

// Resolve the canvas depth once when a visible volume needs it. Auxiliary
// cameras render into their own targets and must never see the main camera's depth.
function depthCapture(T) {
  const texture = new T.DepthTexture(1, 1, T.UnsignedInt248Type);
  texture.format = T.DepthStencilFormat;
  const target = new T.WebGLRenderTarget(1, 1, {
    format: T.RedFormat, stencilBuffer: true, depthTexture: texture
  });
  let previous = -1;
  return {
    users: 0,
    resolve(renderer) {
      if (renderer.getRenderTarget() || !renderer.capabilities.isWebGL2) return null;
      const frame = renderer.info.render.frame;
      if (frame === previous) return texture;
      const gl = renderer.getContext();
      const {drawingBufferWidth: w, drawingBufferHeight: h} = gl;
      target.setSize(w, h);
      renderer.setRenderTarget(target);
      try {
        gl.bindFramebuffer(gl.READ_FRAMEBUFFER, null);
        gl.blitFramebuffer(0, 0, w, h, 0, 0, w, h, gl.DEPTH_BUFFER_BIT, gl.NEAREST);
      } finally {
        renderer.setRenderTarget(null);
      }
      previous = frame;
      return texture;
    },
    dispose() { target.dispose(); }
  };
}

export function bindOpaqueDepth(scene, mesh, T=sceneKit) {
  let capture = captures.get(scene);
  if (!capture) {
    capture = depthCapture(T);
    captures.set(scene, capture);
  }
  capture.users++;
  mesh.onBeforeRender = renderer => {
    const {uniforms} = mesh.material;
    const depth = capture.resolve(renderer);
    uniforms.solidDepth.value = depth;
    uniforms.clipToSolid.value = !!depth;
    mesh.material.uniformsNeedUpdate = true;
  };
  return () => {
    if (--capture.users === 0) {
      captures.delete(scene);
      capture.dispose();
    }
  };
}
