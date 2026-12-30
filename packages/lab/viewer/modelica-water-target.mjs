export function modelicaWaterTarget(device, format, label) {
  let texture, depth, width, height, views;
  return {
    resize(nextWidth, nextHeight) {
      if (nextWidth === width && nextHeight === height) return views;
      texture?.destroy();
      depth?.destroy();
      width = nextWidth;
      height = nextHeight;
      const size = [width, height];
      const usage = GPUTextureUsage.RENDER_ATTACHMENT | GPUTextureUsage.TEXTURE_BINDING;
      texture = device.createTexture({label, size, format, usage});
      depth = device.createTexture({label: label + ' depth', size, format: 'depth32float', usage});
      views = {view: texture.createView(), depth: depth.createView()};
      return views;
    },
    begin(commands, preserveDepth = false) {
      return commands.beginRenderPass({label, colorAttachments: [
        {view: views.view, clearValue: {r: 0, g: 0, b: 0, a: 0}, loadOp: 'clear', storeOp: 'store'},
      ], depthStencilAttachment: {view: views.depth, depthClearValue: 0, depthLoadOp: 'clear',
        depthStoreOp: preserveDepth ? 'store' : 'discard'}});
    },
  };
}
