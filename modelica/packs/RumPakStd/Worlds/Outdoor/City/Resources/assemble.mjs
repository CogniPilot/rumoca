// Build the self-contained City scene from the kit exports and original street fixtures.
import { readFile } from 'node:fs/promises';
import { createRequire } from 'node:module';
import { join } from 'node:path';
import { addStreetFixtures } from './street-fixtures.mjs';
import { addFireEscape } from './fire-escape.mjs';

const require = createRequire(import.meta.url);
const { Document, NodeIO, getBounds } = require('@gltf-transform/core');
const { EXTTextureWebP, KHRLightsPunctual } = require('@gltf-transform/extensions');
const { dedup, mergeDocuments, prune, textureCompress, unpartition } = require('@gltf-transform/functions');
const sharp = require('sharp');

const usage = 'Usage: node assemble.mjs <Standard Godot glTF> <City.glb> [--source <Source Godot glTF>] [--nature <Nature glTF>]';
const [directory, output, ...options] = process.argv.slice(2);
if (!directory || !output || options.length % 2 !== 0) throw new Error(usage);
const optional = new Map();
for (let index = 0; index < options.length; index += 2) {
  const [flag, value] = [options[index], options[index + 1]];
  if (!['--source', '--nature'].includes(flag) || optional.has(flag)) throw new Error(usage);
  optional.set(flag, value);
}
// The Source edition adds façades, storefront signs and a fire escape; the
// nature kit adds street trees and hedges.
const storefronts = optional.get('--source');
const nature = optional.get('--nature');

const layout = await readFile(new URL('../Layout.mo', import.meta.url), 'utf8');
function dimension(name) {
  const match = layout.match(new RegExp(`constant Real ${name}\\(unit="m"\\)=(-?[\\d.]+)\\s`));
  if (!match || !Number.isFinite(Number(match[1]))) {
    throw new Error(`Invalid City layout dimension ${name}`);
  }
  return Number(match[1]);
}

const laneWidth = dimension('laneWidth');
const junctionHalfSpan = dimension('junctionHalfSpan');
const avenueHalfSpan = dimension('avenueHalfSpan');
const sideStreetHalfSpan = dimension('sideStreetHalfSpan');
const roadElevation = dimension('roadElevation');
const sidewalkRise = dimension('sidewalkRise');
const curbOffset = dimension('curbOffset');
const frontage = dimension('frontageOffset');
const tileLength = 2 * laneWidth;
const authoredScale = laneWidth / 3;
if ([avenueHalfSpan, sideStreetHalfSpan].some(span => (span - junctionHalfSpan) % tileLength !== 0) ||
    junctionHalfSpan !== 9 * authoredScale || curbOffset !== 6 * authoredScale || frontage !== 9 * authoredScale) {
  throw new Error('City layout must align with the authored four-lane junction and approach tiles');
}

const io = new NodeIO().registerExtensions([EXTTextureWebP, KHRLightsPunctual]);
const city = new Document();
const scene = city.createScene('City');
city.getRoot().setDefaultScene(scene);
const buffer = city.createBuffer();
const glass = city.createMaterial('City window glass')
  .setBaseColorFactor([0.19, 0.24, 0.29, 1])
  .setMetallicFactor(0.78)
  .setRoughnessFactor(0.22)
  .setDoubleSided(true);

async function importMesh(name, assets = directory) {
  const source = await io.read(join(assets, name + '.gltf'));
  const root = source.getRoot().getDefaultScene();
  for (const candidate of source.getRoot().listNodes()) {
    const primitives = candidate.getMesh()?.listPrimitives();
    if (primitives?.every(primitive => primitive.getMaterial()?.getName() === 'Collision')) candidate.dispose();
  }
  const [node] = root.listChildren();
  if (root.listChildren().length !== 1 || !node.getMesh() || node.listChildren().length !== 0 ||
      String(node.getMatrix()) !== '1,0,0,0,0,1,0,0,0,0,1,0,0,0,0,1') {
    throw new Error(`Unexpected root transform in ${name}`);
  }
  const copy = mergeDocuments(city, source).get(node);
  const mesh = copy.getMesh();
  // The source shader uses vertex colors as wear masks. A stock glTF player
  // would multiply them into the base color and tint roads and façades.
  for (const primitive of mesh.listPrimitives()) {
    const material = primitive.getMaterial();
    const name = material?.getName();
    if (assets !== nature) primitive.setAttribute('COLOR_0', null);
    if (name === 'MI_Glass') primitive.setMaterial(glass);
    if (name === 'MI_Asphalt') material.setBaseColorFactor([0.48, 0.53, 0.65, 1]);
    if (name === 'Leaves_Birch') {
      const texture = material.getBaseColorTexture();
      const summer = await sharp(texture.getImage()).modulate({hue: 82, saturation: 0.82, brightness: 1.1})
        .png().toBuffer();
      material.setBaseColorTexture(texture.clone().setName('Summer birch leaves').setMimeType('image/png').setImage(summer));
    }
    if (name === 'MI_FakeInterior') material.setName('City room 1');
    else if (name?.startsWith('MI_FakeInterior_')) material.setName('City room ' + name.at(-1));
  }
  return { mesh, bounds: getBounds(root) };
}

function applySideWindowInterior(mesh) {
  const panes = mesh.listPrimitives();
  const interior = panes.find(pane => pane.getMaterial()?.getName() === 'City room 1');
  const mapped = city.getRoot().listMaterials()
    .find(material => material.getName() === 'City room 1' && material.getBaseColorTexture());
  if (!interior || !mapped) throw new Error('The side window needs a matching room material.');
  // The standalone kit module exports its room plane without window UVs.
  // Map that plane directly and drop the separate sheet 1.4 mm in front.
  const positions = interior.getAttribute('POSITION');
  const min = positions.getMin([0, 0, 0]), max = positions.getMax([0, 0, 0]);
  const points = positions.getArray();
  const uv = new Float32Array(positions.getCount() * 2);
  for (let i = 0; i < positions.getCount(); i++) {
    uv[i * 2] = (points[i * 3] - min[0]) / (max[0] - min[0]);
    uv[i * 2 + 1] = (max[1] - points[i * 3 + 1]) / (max[1] - min[1]);
  }
  interior.setAttribute('TEXCOORD_0', city.createAccessor('Side window room UV')
    .setType('VEC2').setBuffer(buffer).setArray(uv));
  interior.setMaterial(mapped);
  for (const pane of panes) if (pane.getMaterial() === glass) pane.dispose();
}

function place(mesh, name, x, y, z, heading = 0, scale = [1, 1, 1]) {
  scene.addChild(city.createNode(name).setMesh(mesh).setTranslation([x, y, z])
    .setRotation([0, Math.sin(heading / 2), 0, Math.cos(heading / 2)])
    .setScale(scale));
}

const junction = await importMesh('Street_4WayIntersection');
const street = await importMesh('Street_4Lane');
const laneDivider = await importMesh('Decal_BrokenLine_Straight');
const ground = roadElevation + sidewalkRise;
const roadScale = [authoredScale, sidewalkRise / 0.15, authoredScale];
place(junction.mesh, 'Central junction', 0, ground, 0, 0, roadScale);
function flatPatch(name, halfWidth, halfDepth, color) {
  const positions = city.createAccessor().setType('VEC3').setBuffer(buffer).setArray(new Float32Array([
    -halfWidth, 0, -halfDepth, -halfWidth, 0, halfDepth,
    halfWidth, 0, halfDepth, halfWidth, 0, -halfDepth,
  ]));
  const normals = city.createAccessor().setType('VEC3').setBuffer(buffer)
    .setArray(new Float32Array([0, 1, 0, 0, 1, 0, 0, 1, 0, 0, 1, 0]));
  const indices = city.createAccessor().setType('SCALAR').setBuffer(buffer)
    .setArray(new Uint16Array([0, 1, 2, 0, 2, 3]));
  const material = city.createMaterial(name).setBaseColorFactor(color).setMetallicFactor(0);
  const patch = city.createPrimitive().setAttribute('POSITION', positions).setAttribute('NORMAL', normals)
    .setIndices(indices).setMaterial(material);
  return city.createMesh(name).addPrimitive(patch);
}

// The four directions share the same inbound lane geometry, rotated about the junction.
const stopBar = flatPatch('Stop bar', 0.42 * laneWidth, 0.17, [0.78, 0.76, 0.69, 1]);
const stop = await importMesh('Decal_Stop');
const slow = await importMesh('Decal_Slow');
const only = await importMesh('Decal_Only');
const arrow = await importMesh('Decal_ArrowStraight');
const rightArrow = await importMesh('Decal_ArrowTurnRight');
const crossingEnd = junction.bounds.max[2] * authoredScale;
const markingScale = [0.87 * authoredScale, roadScale[1], authoredScale];
for (const direction of [0, 1, 2, 3]) {
  const yaw = direction * Math.PI / 2;
  const end = direction % 2 === 0 ? sideStreetHalfSpan : avenueHalfSpan;
  function marking(mesh, name, x, z, y, heading, scale) {
    place(mesh, name, x * Math.cos(yaw) + z * Math.sin(yaw), y,
      z * Math.cos(yaw) - x * Math.sin(yaw), yaw + heading, scale);
  }
  for (let offset = junctionHalfSpan + tileLength / 2; offset < end; offset += tileLength) {
    marking(street.mesh, 'Street approach', 0, offset, ground, Math.PI / 2, roadScale);
  }
  for (let start = crossingEnd + 0.2; start < end; start += tileLength) {
    const length = Math.min(tileLength, end - start);
    marking(laneDivider.mesh, 'Dashed lane divider', 0, start + length / 2,
      ground, Math.PI / 2, [length / 6, roadScale[1], authoredScale]);
  }
  const laneCenter = laneWidth / 2;
  marking(stopBar, 'Stop bar', laneCenter, crossingEnd + 0.55, roadElevation + 0.022, 0);
  for (const [mesh, name, afterCrossing] of [
    [[stop, 'STOP', 2.25]],
    [[only, 'ONLY', 5.85], [arrow, 'Straight arrow', 3.2]],
    [[only, 'ONLY', 5.85], [rightArrow, 'Right turn arrow', 3.2]],
    [[slow, 'SLOW', 6]],
  ][direction]) {
    marking(mesh.mesh, name, laneCenter, crossingEnd + afterCrossing, ground, 0, markingScale);
  }
}

const foundation = flatPatch('Slate foundation', avenueHalfSpan, sideStreetHalfSpan, [0.13, 0.15, 0.17, 1]);
place(foundation, 'Slate foundation', 0, roadElevation - 0.02, 0);
const smallBuilding = await importMesh('Building_Small_1');
const mediumBuilding = await importMesh('Building_Medium_2_001');
const sourceBuildings = storefronts && [
  await importMesh('Building_Large_3', storefronts),
  await importMesh('Building_Medium_1', storefronts),
  await importMesh('Building_Small_2', storefronts),
];
const largeBuilding = await importMesh('Building_Large_2');
const [stoneBuilding, bayWindowBuilding, brickBuilding] =
  sourceBuildings || [largeBuilding, mediumBuilding, smallBuilding];
const buildings = [
  largeBuilding,
  smallBuilding,
  mediumBuilding,
  smallBuilding,
];
const planter = await importMesh('Prop_Planter_Single');
const bollard = await importMesh('Prop_Bollard');
const treeGuard = await importMesh('Sidewalk_Planter');
const sideWindow = await importMesh('Metal_FullWindow');
applySideWindowInterior(sideWindow.mesh);
const manhole = await importMesh('Prop_ManholeCover');
const drain = await importMesh('Prop_Drain');
const storefront = storefronts && {
  jadeSign: await importMesh('Prop_Sign_JadeGarden', storefronts),
  jadeBlade: await importMesh('Prop_Sign_JadeGarden_Vertical', storefronts),
  bakerySign: await importMesh('Prop_Sign_Bakery', storefronts),
  bakeryAwning: await importMesh('Prop_Awning_Bakery', storefronts),
  escapeBottom: await importMesh('Prop_FireEscape_Bottom', storefronts),
  escapeCenter: await importMesh('Prop_FireEscape_Center', storefronts),
  escapeTop: await importMesh('Prop_FireEscape_Top', storefronts),
};
const trees = nature ? [await importMesh('CommonTree_1', nature), await importMesh('CommonTree_3', nature)] : [];
const bush = nature && await importMesh('Bush_Common', nature);
// Both street tiles and junctions include their sidewalks up to the frontage.
const lotHalfWidth = (avenueHalfSpan - frontage) / 2;
const lotHalfDepth = (sideStreetHalfSpan - frontage) / 2;
const blockPaving = flatPatch('Block paving', lotHalfWidth, lotHalfDepth, [0.4, 0.38, 0.34, 1]);

function facadeWidth({bounds: {min, max}}) {
  return max[0] - min[0];
}

function faceStreet({mesh, bounds: {min, max}}, name, centerX, centerZ, heading, widthScale = 1) {
  const localCenter = (min[0] + max[0]) * widthScale / 2;
  place(mesh, name, centerX - localCenter * Math.cos(heading) - max[2] * Math.sin(heading),
    ground - min[1], centerZ + localCenter * Math.sin(heading) - max[2] * Math.cos(heading),
    heading, [widthScale, 1, 1]);
}

function fillFrontage(items, start, end, coordinates, heading, label) {
  const joint = 0.06;
  const total = items.reduce((sum, asset) => sum + facadeWidth(asset), 0);
  const scale = (end - start - joint * items.length) / total;
  let edge = start;
  for (const [index, asset] of items.entries()) {
    const width = facadeWidth(asset) * scale;
    const [x, z] = coordinates(edge + joint + width / 2);
    faceStreet(asset, `${label} ${index + 1} building`, x, z, heading, scale);
    edge += width + joint;
  }
}

for (const [index, [east, south]] of [[-1, -1], [1, -1], [1, 1], [-1, 1]].entries()) {
  place(blockPaving, `Block ${index + 1} paving`, east * (avenueHalfSpan - lotHalfWidth),
    ground - 0.003, south * (sideStreetHalfSpan - lotHalfDepth));
  const corner = buildings[index];
  const {min, max} = corner.bounds;
  const buildingHalfWidth = facadeWidth(corner) / 2;
  const buildingCenter = east * (frontage + buildingHalfWidth);
  const heading = south < 0 ? 0 : Math.PI;
  faceStreet(corner, `Block ${index + 1} corner building`, buildingCenter, south * frontage, heading);
  const avenueBuildings = index === 0 ? [bayWindowBuilding, brickBuilding] : [brickBuilding, stoneBuilding];
  const sideBuilding = index === 0 ? brickBuilding : bayWindowBuilding;
  fillFrontage(avenueBuildings, frontage + facadeWidth(corner), avenueHalfSpan,
    offset => [east * offset, south * frontage], heading, `Block ${index + 1} avenue`);
  fillFrontage([sideBuilding], frontage + max[2] - min[2], sideStreetHalfSpan,
    offset => [east * frontage, south * offset], -east * Math.PI / 2, `Block ${index + 1} side street`);
  const wall = south * (frontage + max[2] - 0.045);
  if (storefront && index === 0) {
    const {jadeSign, jadeBlade, escapeBottom, escapeCenter, escapeTop} = storefront;
    const side = buildingCenter + buildingHalfWidth;
    place(jadeSign.mesh, 'Jade Garden storefront', buildingCenter + 1.7, ground + 3.67, wall);
    place(jadeBlade.mesh, 'Jade Garden projecting sign', side - 2.1, ground + 9.25, wall);
    const escapeX = side + 0.035;
    const escapeZ = wall - 4.35;
    place(escapeBottom.mesh, 'Fire escape lower flight', escapeX, ground + 4.5, escapeZ, Math.PI / 2);
    for (let level = 7.5; level <= 19.5; level += 3) {
      place(escapeCenter.mesh, 'Fire escape landing', escapeX, ground + level, escapeZ, Math.PI / 2);
    }
    place(escapeTop.mesh, 'Fire escape upper landing', escapeX, ground + 22.5, escapeZ, Math.PI / 2);
  } else if (storefront && index === 2) {
    const {bakerySign, bakeryAwning} = storefront;
    place(bakerySign.mesh, 'Bakery storefront', buildingCenter, ground + 3.6, wall, heading, [0.72, 0.72, 0.72]);
    place(bakeryAwning.mesh, 'Bakery awning', buildingCenter, ground - 0.65, wall, heading);
  }
  if (index === 0) {
    if(!storefront)addFireEscape(city,scene,buffer,[buildingCenter+buildingHalfWidth+.15,ground+4.3,wall-7.35],7);
    const floorRise = 2.94;
    const trimHeight = sideWindow.bounds.max[1] - sideWindow.bounds.min[1];
    const windowHeightScale = Math.min(1, (floorRise - 0.03) / trimHeight);
    for (let floor = 0; floor < 7; floor++) {
      for (const inset of [2.35, 4.55, 8.2, 10.4, 12.6]) {
        place(sideWindow.mesh, 'Corner building side window', buildingCenter + buildingHalfWidth + 0.255,
          ground + 4.18 + floorRise * floor, wall - inset, Math.PI / 2, [1, windowHeightScale, 1]);
      }
    }
  }
  place(planter.mesh, `Block ${index + 1} planter`, east * 11, ground, south * 6.8);
  const bollardOffset = (curbOffset + frontage) / 2;
  place(bollard.mesh, 'Corner bollard', east * bollardOffset, ground, south * bollardOffset);
  place(drain.mesh, 'Curb drain', east * (curbOffset - .3), roadElevation - .009, south * (junctionHalfSpan + 5.2));
  if (index % 2 === 0) place(manhole.mesh, 'Street manhole', east * 2.25, roadElevation - .014, south * 15);
  if (trees.length === 0) continue;
  const treeLocations = [];
  const curbTree = (curbOffset + frontage) / 2;
  for (let site = junctionHalfSpan + 4.2; site < avenueHalfSpan - 2; site += 9.6) {
    treeLocations.push([east * site, south * curbTree]);
  }
  for (let site = junctionHalfSpan + 4.2; site < sideStreetHalfSpan - 2; site += 9.6) {
    treeLocations.push([east * curbTree, south * site]);
  }
  for (const [i, [treeX, treeZ]] of treeLocations.entries()) {
    const tree = trees[(index + i) % trees.length];
    const heightScale = tree === trees[0] ? .88 : .72;
    const widthScale = .68;
    place(treeGuard.mesh, 'Sidewalk tree guard', treeX, ground, treeZ, 0, [.73, .70, .73]);
    place(tree.mesh, 'Sidewalk street tree', treeX, ground + .055 - tree.bounds.min[1] * heightScale,
      treeZ, (index + i) * 0.83, [widthScale, heightScale, widthScale]);
  }
  place(bush.mesh, 'Planter foliage', east * 11, ground + .25 - .42 * bush.bounds.min[1], south * 6.8,
    index * .8, [.52,.42,.52]);
}

const lights = city.createExtension(KHRLightsPunctual);
await addStreetFixtures(city, scene, buffer, {ground, curbOffset, junctionHalfSpan, avenueHalfSpan, sideStreetHalfSpan, lights});

for (const sourceScene of city.getRoot().listScenes()) {
  if (sourceScene !== scene) sourceScene.dispose();
}
await city.transform(dedup(), prune(), textureCompress({
  encoder: sharp, targetFormat: 'webp', resize: [1024, 1024], quality: 86,
}), unpartition());
await io.write(output, city);
