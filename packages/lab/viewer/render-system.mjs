import {sceneAttitude, sceneHeading, scenePacketRows, scenePoseRange, sceneReadLayout, sceneRenderSlot} from './generated/scene-projections.mjs';

const {poseSize: ROW} = scenePacketRows(0);
const primary = 'render';

// Flatten a declared FMI array in row-major order only when binding the port.
export function scalarBindings({name, dimensions}) {
  const names = [];
  function visit(axis, prefix) {
    if (axis === dimensions.length) return names.push(prefix + ']');
    const next = prefix + (axis ? ',' : '[');
    for (let i = 1; i <= dimensions[axis]; ++i) visit(axis + 1, next + i);
  }
  visit(0, name);
  return names;
}

/**
 * The Render System's variables in a runtime index's variable list: how many
 * entities, the scalar names to read each step (in one fixed order), and each
 * entity's id, mesh and scale. Refuses, by name, a world whose render
 * variables don't have the contract's shape.
 */
export function renderedLayout(variables, prefix = primary) {
  const byName = new Map(variables.map(variable => [variable.name, variable]));
  const find = suffix => byName.get(prefix + '.' + suffix);
  const pose = find('pose');
  if (!pose) throw new Error('This world has no ' + prefix + '.pose, so it renders nothing.');
  const [count, width] = pose.dimensions ?? [];
  if (!Number.isSafeInteger(count) || count < 1 || width !== ROW || pose.dimensions.length !== 2) {
    throw new Error(prefix + '.pose must be [n,' + ROW + ']; it is [' + (pose.dimensions ?? []).join(',') + '].');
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
  if (links) {
    shaped('linkPose', [count, maxLinks, ROW]);
    if (!Number.isSafeInteger(maxLinks) || maxLinks < 0) throw Error(prefix + '.linkPose has invalid capacity.');
  }
  const nLinks = shaped('nLinks', [count]);
  if (links && !nLinks) throw new Error(prefix + '.linkPose needs ' + prefix + '.nLinks to say which rows are active.');
  const meshId = shaped('meshId', [count]), scale = shaped('scale', [count]);

  const meshIdRead = meshId && !/parameter/i.test(meshId.causality ?? '');
  const {scalars, ...offsets} = sceneReadLayout(count, maxLinks, +!!links, +!!meshIdRead);
  const names = new Array(scalars);
  function bind(variable, start) {
    if (start < 0) return;
    for (const name of scalarBindings(variable)) names[start++] = name;
  }
  bind(id, offsets.id);
  bind(pose, offsets.pose);
  bind(nLinks, offsets.nLinks);
  bind(links, offsets.links);
  bind(meshId, offsets.meshId);
  const start = (variable, index, fallback) => variable?.start?.[variable.start.length === 1 ? 0 : index] ?? fallback;
  const entities = Array.from({length: count}, (_, index) => ({
    meshId: meshIdRead ? undefined : sceneRenderSlot(Number(start(meshId, index, 0)),0,0).mesh,
    scale: Number(start(scale, index, 1)),
  }));
  return {prefix, count, maxLinks, names, entities, offsets};
}

/**
 * The world's root render stream can coexist with secondary streams such as
 * carried equipment. Without that role, accept a single unambiguous stream.
 */
export function renderPrefix(variables) {
  const names = new Set(variables.map(variable => variable.name));
  const found = variables.filter(variable => variable.name.endsWith('.pose') && variable.dimensions?.length === 2
    && variable.dimensions[1] === ROW && names.has(variable.name.slice(0, -'.pose'.length) + '.id'))
    .map(variable => variable.name.slice(0, -'.pose'.length));
  if (found.includes(primary)) return primary;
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
  return meshId < 0 ? layout.entities[index].meshId : sceneRenderSlot(values[meshId + index],0,0).mesh;
}

/** A row of root or link poses, stored separately or within a larger read. */
export function poseAt(values, index, offset = 0) {
  const {position, rotation, limit} = scenePoseRange(offset, index);
  return {r: Array.prototype.slice.call(values, position, rotation),
    q: Array.prototype.slice.call(values, rotation, limit)};
}

/** The root pose published by the world's primary Render System. */
export function worldRenderPose(world) {
  return world.has('render.pose') ? poseAt(world.get('render.pose'), 0) : undefined;
}

/** Entity `index`'s active link rows, each {r, q}. */
export function entityLinks(layout, values, index) {
  const {offsets, maxLinks} = layout;
  if (offsets.links < 0) return [];
  const {active} = sceneRenderSlot(0, values[offsets.nLinks + index], maxLinks);
  return Array.from({length: active}, (_, k) => poseAt(values, index * maxLinks + k, offsets.links));
}

/** One engine-neutral entity, including its active ECS links, from a committed read. */
export function renderedEntity(layout, values, index) {
  return {...entityPose(layout, values, index), meshId: entityMeshId(layout, values, index),
    scale: layout.entities[index].scale, links: entityLinks(layout, values, index)};
}

/** Yaw, counterclockwise from east, of a scalar-first ENU quaternion. */
export function yawOf([w, x, y, z]) {
  return sceneHeading(w, x, y, z).yaw;
}

/** Scalar-first quaternion for Rz(yaw) Ry(pitch) Rx(roll) in ENU. */
export function enuEulerQuaternion(roll,pitch,yaw) {
  const {w,x,y,z} = sceneAttitude(roll,pitch,yaw);
  return [w,x,y,z];
}

/** The top-level scalar outputs of a runtime index (no dotted path), for a generic readout. */
export function scalarOutputs(variables) {
  return variables.filter(variable => variable.causality === 'output' && !variable.name.includes('.')
    && !(variable.dimensions ?? []).length).map(variable => variable.name);
}
