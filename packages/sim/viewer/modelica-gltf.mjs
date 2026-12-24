// The browser transport for embedded, static glTF meshes. Return typed views
// into the downloaded asset so the renderer can upload them without an engine.
export function readModelicaGlb(buffer) {
  const view = new DataView(buffer);
  const word = offset => view.getUint32(offset, true);
  const invalid = message => { throw new Error('Invalid model GLB: ' + message); };
  if (view.byteLength < 28 || word(0) !== 0x46546c67 || word(4) !== 2 || word(8) !== view.byteLength)
    invalid('expected a GLB 2 header');
  const jsonBytes = word(12), binary = 28 + jsonBytes;
  if (jsonBytes % 4 || binary > view.byteLength || word(16) !== 0x4e4f534a ||
      word(binary - 4) !== 0x004e4942 || word(binary - 8) !== view.byteLength - binary)
    invalid('expected JSON followed by an embedded binary buffer');
  const asset = JSON.parse(new TextDecoder().decode(new Uint8Array(buffer, 20, jsonBytes)));
  if (asset.extensionsRequired?.length || asset.buffers?.length !== 1 || asset.buffers[0].uri)
    invalid('unsupported required extension or external buffer');

  function accessor(index, kind, arrays) {
    const entry = asset.accessors[index];
    const range = asset.bufferViews[entry?.bufferView];
    const ArrayType = arrays[entry?.componentType];
    if (!entry || !range || range.buffer !== 0 || range.byteStride || entry.type !== kind ||
        !ArrayType || entry.sparse || entry.normalized) invalid('unsupported accessor ' + index);
    const start = entry.byteOffset ?? 0, base = range.byteOffset ?? 0;
    const width = ArrayType.BYTES_PER_ELEMENT, count = entry.count * (kind === 'VEC3' ? 3 : 1);
    if (![start, base, count, range.byteLength].every(n => Number.isSafeInteger(n) && n >= 0) ||
        count === 0 || (base + start) % width || start + width * count > range.byteLength ||
        binary + base + range.byteLength > view.byteLength)
      invalid('accessor outside embedded buffer ' + index);
    return new ArrayType(buffer, binary + base + start, count);
  }

  const vectors = {5126: Float32Array}, indices = {5123: Uint16Array, 5125: Uint32Array};
  const primitive = ({mode = 4, attributes, indices: index, material}) => {
    if (mode !== 4) invalid('expected triangles');
    const position = accessor(attributes.POSITION, 'VEC3', vectors);
    const normal = accessor(attributes.NORMAL, 'VEC3', vectors);
    const triangle = accessor(index, 'SCALAR', indices);
    if (normal.length !== position.length || triangle.length % 3) invalid('invalid triangle mesh dimensions');
    const definition = asset.materials?.[material];
    const color = definition?.pbrMetallicRoughness?.baseColorFactor ?? [1, 1, 1, 1];
    return {position, normal, triangle, color: definition?.alphaMode === 'BLEND' ? color : [...color.slice(0, 3), 1]};
  };
  return {asset, primitive};
}

export function meshParts({asset, primitive}, {body, links}) {
  const roots = asset.scenes[asset.scene ?? 0].nodes;
  const identity = [0, 0, 0, 1, 0, 0, 0];
  const pose = (node, center) => {
    if (node.matrix || node.scale || node.skin !== undefined) throw new Error('The viewport requires rigid glTF nodes.');
    const [x, y, z, w] = node.rotation ?? [0, 0, 0, 1];
    return [...(center ? identity.slice(0, 3) : node.translation ?? identity.slice(0, 3)), w, x, y, z];
  };
  function append(index, slot, stack, parts) {
    const node = asset.nodes[index];
    if (!node || stack.length > 2) throw new Error('Unsupported rigid glTF node hierarchy.');
    const local = pose(node, !stack.length && slot > 0);
    const parent = stack.at(-1) ?? identity;
    // A third node level is expressible when the root is an identity transform.
    if (stack.length === 2 && !stack[0].every((component, i) => component === identity[i]))
      throw new Error('The viewport requires at most two composed node transforms.');
    if (node.mesh !== undefined)
      for (const mesh of asset.meshes[node.mesh].primitives) parts.push({...primitive(mesh), slot, local, parent});
    for (const child of node.children ?? []) append(child, slot, [...stack, local], parts);
  }
  const parts = [];
  for (const [slot, name] of [body, ...links].entries()) {
    const root = roots.find(index => asset.nodes[index].name === name);
    if (root === undefined) throw new Error('The GLB has no root named ' + name + '.');
    append(root, slot, [], parts);
  }
  return parts;
}
