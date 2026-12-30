// Build the self-contained City scene from the kit exports and original street fixtures.
import { runCodegen } from '../../../build-weather-runtime.mjs';
import { createRequire } from 'node:module';
import { join } from 'node:path';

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

runCodegen(['--authoring-only']);
const { District, Hardware, Surfaces, Stair, Rotation, Junction, Approach, Divider, Block, Facade,
  Frontage, Storefront, SideWindow, Furniture, Tree, Planting } = await import('../../generated/city.mjs');
const { addStreetFixtures } = await import('./street-fixtures.mjs');
const { addFireEscape } = await import('./fire-escape.mjs');

const layout = District(Hardware);
const { junctionHalfSpan, avenueHalfSpan, sideStreetHalfSpan, curbOffset, frontage,
  tileLength, authoredScale, ground, quarterTurn } = layout;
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
  const rotation = Rotation({yaw:heading});
  scene.addChild(city.createNode(name).setMesh(mesh).setTranslation([x, y, z])
    .setRotation([0, rotation.y, 0, rotation.w])
    .setScale(scale));
}

const junction = await importMesh('Street_4WayIntersection');
const street = await importMesh('Street_4Lane');
const laneDivider = await importMesh('Decal_BrokenLine_Straight');
const roadScale = [authoredScale, layout.riseScale, authoredScale];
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
const stopBar = flatPatch('Stop bar', layout.stopHalfWidth, Hardware.stopHalfDepth, Surfaces.stopBar);
const stop = await importMesh('Decal_Stop');
const slow = await importMesh('Decal_Slow');
const only = await importMesh('Decal_Only');
const arrow = await importMesh('Decal_ArrowStraight');
const rightArrow = await importMesh('Decal_ArrowTurnRight');
const markingScale = [layout.markingScale, layout.riseScale, authoredScale];
for (let direction = 0; direction < Hardware.directions; direction++) {
  const road = Approach({...layout, direction, crossingDepth: junction.bounds.max[2]});
  function marking(mesh, name, x, z, y, heading, scale) {
    const {east, up, south, yaw} = Junction({direction, x, ground: y, z});
    place(mesh, name, east, up, south, yaw + heading, scale);
  }
  for (let offset = road.firstTile; offset < road.limit; offset += tileLength) {
    marking(street.mesh, 'Street approach', 0, offset, ground, quarterTurn, roadScale);
  }
  for (let start = road.firstStripe; start < road.limit; start += tileLength) {
    const stripe = Divider({start, limit: road.limit, tileLength});
    marking(laneDivider.mesh, 'Dashed lane divider', 0, stripe.center,
      ground, quarterTurn, [stripe.scale, layout.riseScale, authoredScale]);
  }
  marking(stopBar, 'Stop bar', road.laneCenter, road.stopOffset, road.stopY, 0);
  const paint = (asset, name, z) => marking(asset.mesh, name, road.laneCenter, z, ground, 0, markingScale);
  if (road.showStop) paint(stop, 'STOP', road.stopWord);
  if (road.showOnly) {
    paint(only, 'ONLY', road.onlyWord);
    paint(road.turn ? rightArrow : arrow, road.turn ? 'Right turn arrow' : 'Straight arrow', road.arrow);
  }
  if (road.showSlow) paint(slow, 'SLOW', road.slowWord);
}

const foundation = flatPatch('Slate foundation', avenueHalfSpan, sideStreetHalfSpan, Surfaces.foundation);
place(foundation, 'Slate foundation', 0, layout.foundationY, 0);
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
const blockPaving = flatPatch('Block paving', layout.lotHalfWidth, layout.lotHalfDepth, Surfaces.paving);

function facadeWidth({bounds: {min, max}}) {
  return max[0] - min[0];
}

function faceStreet({mesh, bounds: {min, max}}, name, centerX, centerZ, heading, widthScale = 1) {
  const position = Facade({minX:min[0], maxX:max[0], minY:min[1], maxZ:max[2],
    centerX, centerZ, heading, ground, widthScale});
  place(mesh, name, position.x, position.y, position.z, heading, [widthScale, 1, 1]);
}

function fillFrontage(block, items, start, limit, alongAvenue, heading, label) {
  const total = items.reduce((sum, asset) => sum + facadeWidth(asset), 0);
  let edge = start;
  for (const [index, asset] of items.entries()) {
    const span = Frontage({...block, start, limit, count:items.length, total, edge,
      width:facadeWidth(asset), alongAvenue});
    faceStreet(asset, `${label} ${index + 1} building`, span.x, span.z, heading, span.scale);
    edge = span.nextEdge;
  }
}

function decorate(block) {
  const [offsetX, offsetY, offsetZ] = Stair.mount;
  const trim = Storefront({...block, ground, offsetX, offsetY, offsetZ});
  if (storefront && block.garden) {
    const {jadeSign, jadeBlade, escapeBottom, escapeCenter, escapeTop} = storefront;
    place(jadeSign.mesh, 'Jade Garden storefront', trim.gardenX, trim.gardenY, block.wall);
    place(jadeBlade.mesh, 'Jade Garden projecting sign', trim.bladeX, trim.bladeY, block.wall);
    place(escapeBottom.mesh, 'Fire escape lower flight', trim.escapeX, trim.base, trim.escapeZ, quarterTurn);
    for (const level of Hardware.landings) {
      place(escapeCenter.mesh, 'Fire escape landing', trim.escapeX, ground + level, trim.escapeZ, quarterTurn);
    }
    place(escapeTop.mesh, 'Fire escape upper landing', trim.escapeX, trim.roof, trim.escapeZ, quarterTurn);
  }
  if (storefront && block.bakery) {
    place(storefront.bakerySign.mesh, 'Bakery storefront', block.center, trim.bakeryY, block.wall,
      block.heading, Hardware.bakeryScale);
    place(storefront.bakeryAwning.mesh, 'Bakery awning', block.center, trim.awningY, block.wall, block.heading);
  }
  if (!block.garden) return;
  if (!storefront) addFireEscape(city, scene, buffer, [trim.mountX, trim.mountY, trim.mountZ], Stair.storeys);
  const {min, max} = sideWindow.bounds;
  for (let level = 0; level < Stair.storeys; level++) {
    for (const inset of Hardware.windowInsets) {
      const frame = SideWindow({...block, level, rise:Stair.rise, ground, inset, minY:min[1], maxY:max[1]});
      place(sideWindow.mesh, 'Corner building side window', frame.x, frame.y, frame.z, quarterTurn, [1, frame.scale, 1]);
    }
  }
}

function streetscape(index, block) {
  const f = Furniture({...layout, ...block});
  place(planter.mesh, `Block ${index + 1} planter`, f.planterX, ground, f.planterZ);
  place(bollard.mesh, 'Corner bollard', f.bollardX, ground, f.bollardZ);
  place(drain.mesh, 'Curb drain', f.drainX, f.drainY, f.drainZ);
  if (f.hasCover) place(manhole.mesh, 'Street manhole', f.manholeX, f.manholeY, f.manholeZ);
  if (trees.length === 0) return;
  const row = Planting({...layout, index, scale:Hardware.bushScale[1], minY:bush.bounds.min[1]});
  let ordinal = 0;
  for (const [alongAvenue, limit] of [[1, row.avenueEnd], [0, row.streetEnd]]) {
    for (let site = row.first; site < limit; site += row.pitch) {
      const tree = Tree({...block, ...f, ground, site, alongAvenue, index, ordinal,
        firstMinY:trees[0].bounds.min[1], secondMinY:trees[1].bounds.min[1]});
      place(treeGuard.mesh, 'Sidewalk tree guard', tree.x, ground, tree.z, 0, Hardware.guardScale);
      place(trees[tree.species].mesh, 'Sidewalk street tree', tree.x, tree.y, tree.z, tree.heading,
        [tree.width, tree.height, tree.width]);
      ordinal++;
    }
  }
  place(bush.mesh, 'Planter foliage', f.planterX, row.bushY, f.planterZ, row.heading, Hardware.bushScale);
}

for (const [index, corner] of buildings.entries()) {
  const {min, max} = corner.bounds;
  const block = Block({...layout, index, width:facadeWidth(corner), nearZ:min[2], farZ:max[2]});
  const label = `Block ${index + 1}`;
  place(blockPaving, label + ' paving', block.pavingX, block.pavingY, block.pavingZ);
  faceStreet(corner, label + ' corner building', block.center, block.facadeZ, block.heading);
  const avenue = block.garden ? [bayWindowBuilding, brickBuilding] : [brickBuilding, stoneBuilding];
  const side = block.garden ? brickBuilding : bayWindowBuilding;
  fillFrontage(block, avenue, block.avenueStart, avenueHalfSpan, 1, block.heading, label + ' avenue');
  fillFrontage(block, [side], block.streetStart, sideStreetHalfSpan, 0, block.sideHeading, label + ' side street');
  decorate(block);
  streetscape(index, block);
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
