function version(attribute) {
  return attribute?.version ?? attribute?.data?.version;
}

function current(attribute, snapshot) {
  return attribute === snapshot?.attribute && version(attribute) === snapshot?.version;
}

function snapshot(attribute) {
  return attribute && {attribute, version: version(attribute)};
}

function writeBuffer(device, buffer, data, usage) {
  if (buffer?.size !== data.byteLength) {
    buffer?.destroy();
    buffer = device.createBuffer({size: data.byteLength, usage: usage | GPUBufferUsage.COPY_DST});
  }
  device.queue.writeBuffer(buffer, 0, data);
  return buffer;
}

function packVertices(position, normal, uv, color) {
  const vertices = new Float32Array(position.count * 11);
  for (let index = 0; index < position.count; index++) {
    const at = 11 * index;
    vertices[at] = position.getX(index);
    vertices[at + 1] = position.getY(index);
    vertices[at + 2] = position.getZ(index);
    vertices[at + 3] = normal.getX(index);
    vertices[at + 4] = normal.getY(index);
    vertices[at + 5] = normal.getZ(index);
    if (uv) {
      vertices[at + 6] = uv.getX(index);
      vertices[at + 7] = uv.getY(index);
    }
    vertices[at + 8] = color?.getX(index) ?? 1;
    vertices[at + 9] = color?.getY(index) ?? 1;
    vertices[at + 10] = color?.getZ(index) ?? 1;
  }
  return vertices;
}

// Model poses update object matrices. Mesh deformation updates the geometry's
// attributes in place and advances their versions independently.
export function modelicaMeshBuffers(device) {
  const cache = new WeakMap();

  function get(geometry) {
    let buffers = cache.get(geometry);
    if (buffers) return buffers;
    buffers = {index: null};
    cache.set(geometry, buffers);
    function dispose() {
      buffers.vertex?.destroy();
      buffers.index?.destroy();
      cache.delete(geometry);
      geometry.removeEventListener('dispose', dispose);
    }
    geometry.addEventListener('dispose', dispose);
    return buffers;
  }

  return geometry => {
    const buffers = get(geometry);
    const position = geometry.getAttribute('position');
    if (!geometry.getAttribute('normal')) geometry.computeVertexNormals();
    const normal = geometry.getAttribute('normal'), uv = geometry.getAttribute('uv');
    const color = geometry.getAttribute('color');
    if (!current(position, buffers.position) || !current(normal, buffers.normal) ||
        !current(uv, buffers.uv) || !current(color, buffers.color)) {
      const vertices = packVertices(position, normal, uv, color);
      buffers.vertex = writeBuffer(device, buffers.vertex, vertices, GPUBufferUsage.VERTEX);
      buffers.position = snapshot(position);
      buffers.normal = snapshot(normal);
      buffers.uv = snapshot(uv);
      buffers.color = snapshot(color);
    }

    const source = geometry.getIndex();
    if (!current(source ?? undefined, buffers.source)) {
      if (source) buffers.index = writeBuffer(device, buffers.index, Uint32Array.from(source.array), GPUBufferUsage.INDEX);
      else {
        buffers.index?.destroy();
        buffers.index = null;
      }
      buffers.source = snapshot(source ?? undefined);
    }
    buffers.count = source?.count ?? position.count;
    return buffers;
  };
}
