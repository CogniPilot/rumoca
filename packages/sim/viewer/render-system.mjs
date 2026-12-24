// The contract, in a world's runtime index (all under one prefix, `render` by
// default; n entities, m link rows each):
//   render.pose[n,7]         {e, n, u, qw, qx, qy, qz}: ENU metres, then a
//                            scalar-first quaternion rotating the body frame
//                            (forward, left, up) into ENU
//   render.id[n]             the entity id (required: it is how the Render
//                            System is found, and how an entity is named)
//   render.nLinks[n]         active link rows; rows past it are not drawn
//   render.linkPose[n,m,7]   link rows, the same layout as pose (optional)
//   render.meshId[n]         the entity's mesh, an index into the world's
//                            Visualization manifest `meshes` (optional; 0 draws
//                            a placeholder). A number, rounded, since a world may
//                            compute it as a Real; not a String: FMI deployment
//                            has no String access today.
//   render.scale[n]          a parameter: the mesh's scale (optional; 1)

const ROW = 7;

function cells(name, dimensions) {
  const count = dimensions.reduce((product, extent) => product * extent, 1);
  return Array.from({length: count}, (_, offset) => {
    const index = [];
    for (let d = dimensions.length - 1, rest = offset; d >= 0; d--) {
      index.unshift(rest % dimensions[d] + 1);
      rest = Math.floor(rest / dimensions[d]);
    }
    return name + '[' + index.join(',') + ']';
  });
}

/**
 * The Render System's variables in a runtime index's variable list: how many
 * entities, the scalar names to read each step (in one fixed order), and each
 * entity's id, mesh and scale. Refuses, by name, a world whose render
 * variables don't have the contract's shape.
 */
export function renderedLayout(variables, prefix = 'render') {
  const byName = new Map(variables.map(variable => [variable.name, variable]));
  const find = suffix => byName.get(prefix + '.' + suffix);
  const pose = find('pose');
  if (!pose) throw new Error('This world has no ' + prefix + '.pose, so it renders nothing.');
  const [count, width, extra] = pose.dimensions ?? [];
  if (!(count >= 1) || width !== ROW || extra !== undefined) {
    throw new Error(prefix + '.pose must be [n,7]; it is [' + (pose.dimensions ?? []).join(',') + '].');
  }
  const shaped = (suffix, expected) => {
    const variable = find(suffix);
    if (variable && JSON.stringify(variable.dimensions ?? []) !== JSON.stringify(expected)) {
      throw new Error(prefix + '.' + suffix + ' must be [' + expected.join(',') + ']; it is [' + (variable.dimensions ?? []).join(',') + '].');
    }
    return variable;
  };
  const id = shaped('id', [count]);
  if (!id) throw new Error('This world has no ' + prefix + '.id, so its entities have no names.');
  const links = find('linkPose');
  const maxLinks = links?.dimensions?.[1] ?? 0;
  if (links) shaped('linkPose', [count, maxLinks, ROW]);
  const nLinks = shaped('nLinks', [count]);
  if (links && !nLinks) throw new Error(prefix + '.linkPose needs ' + prefix + '.nLinks to say which rows are active.');
  const meshId = shaped('meshId', [count]), scale = shaped('scale', [count]);

  const names = [
    ...cells(id.name, [count]),
    ...cells(pose.name, [count, ROW]),
    ...(links ? [...cells(nLinks.name, [count]), ...cells(links.name, [count, maxLinks, ROW])] : []),
  ];
  // A meshId that is a parameter is known from the index; one the world
  // computes (an output, as Core's Render System has it) is read with the rest.
  const meshIdRead = meshId && !/parameter/i.test(meshId.causality ?? '');
  const meshIdOffset = meshIdRead ? names.length : -1;
  if (meshIdRead) names.push(...cells(meshId.name, [count]));
  const start = (variable, index, fallback) => variable?.start?.[variable.start.length === 1 ? 0 : index] ?? fallback;
  const entities = Array.from({length: count}, (_, index) => ({
    meshId: meshIdRead ? undefined : Math.round(Number(start(meshId, index, 0))),
    scale: Number(start(scale, index, 1)),
  }));
  return {prefix, count, maxLinks, names, entities,
    offsets: {id: 0, pose: count, nLinks: links ? count + count * ROW : -1,
      links: links ? count + count * ROW + count : -1, meshId: meshIdOffset}};
}

/**
 * The prefix of the one Render System in a runtime index: the path P with a
 * `P.pose` of [n,7] and a `P.id`. Refuses a world with none, or with more
 * than one, by name.
 */
export function renderPrefix(variables) {
  const names = new Set(variables.map(variable => variable.name));
  const found = variables.filter(variable => variable.name.endsWith('.pose') && variable.dimensions?.length === 2
    && variable.dimensions[1] === ROW && names.has(variable.name.slice(0, -'.pose'.length) + '.id'))
    .map(variable => variable.name.slice(0, -'.pose'.length));
  if (found.length !== 1) {
    throw new Error(found.length ? 'This world has more than one Render System: ' + found.join(', ') + '.' : 'This world has no Render System.');
  }
  return found[0];
}

/** Entity `index`'s pose {id, r, q} from one read of the layout's names. */
export function entityPose(layout, values, index) {
  const {offsets} = layout;
  return {id: values[offsets.id + index], ...poseAt(values, index, offsets.pose)};
}

export function entityMeshId(layout, values, index) {
  const {meshId} = layout.offsets;
  return Math.round(meshId < 0 ? layout.entities[index].meshId : values[meshId + index]);
}

/** A row of root or link poses, stored separately or within a larger read. */
export function poseAt(values, index, offset = 0) {
  const row = offset + index * ROW;
  return {r: [values[row], values[row + 1], values[row + 2]],
    q: [values[row + 3], values[row + 4], values[row + 5], values[row + 6]]};
}

/** The root pose published by the world's primary Render System. */
export function worldRenderPose(world) {
  return world.has('render.pose') ? poseAt(world.get('render.pose'), 0) : undefined;
}

/** Entity `index`'s active link rows, each {r, q}. */
export function entityLinks(layout, values, index) {
  const {offsets, maxLinks} = layout;
  if (offsets.links < 0) return [];
  const active = Math.max(0, Math.min(maxLinks, Math.round(values[offsets.nLinks + index])));
  return Array.from({length: active}, (_, k) => poseAt(values, index * maxLinks + k, offsets.links));
}

/** One engine-neutral entity, including its active ECS links, from a committed read. */
export function renderedEntity(layout, values, index) {
  return {...entityPose(layout, values, index), meshId: entityMeshId(layout, values, index),
    scale: layout.entities[index].scale, links: entityLinks(layout, values, index)};
}

/** Yaw, counterclockwise from east, of a scalar-first ENU quaternion. */
export function yawOf([w, x, y, z]) {
  return Math.atan2(2 * (w * z + x * y), 1 - 2 * (y * y + z * z));
}

/** Scalar-first quaternion for Rz(yaw) Ry(pitch) Rx(roll) in ENU. */
export function enuEulerQuaternion(roll,pitch,yaw) {
  const [cr,cp,cy]=[roll,pitch,yaw].map(angle=>Math.cos(angle*.5));
  const [sr,sp,sy]=[roll,pitch,yaw].map(angle=>Math.sin(angle*.5));
  return [cr*cp*cy+sr*sp*sy,sr*cp*cy-cr*sp*sy,cr*sp*cy+sr*cp*sy,cr*cp*sy-sr*sp*cy];
}

/** The top-level scalar outputs of a runtime index (no dotted path), for a generic readout. */
export function scalarOutputs(variables) {
  return variables.filter(variable => variable.causality === 'output' && !variable.name.includes('.')
    && !(variable.dimensions ?? []).length).map(variable => variable.name);
}
