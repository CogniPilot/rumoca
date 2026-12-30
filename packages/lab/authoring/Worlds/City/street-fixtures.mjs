import { createRequire } from 'node:module';
import { Hardware as H, Surfaces as S, Rotation, Junction, Sign, Signal, Street, Beam } from '../../generated/city.mjs';

const require = createRequire(import.meta.url);
const { CubicBezierCurve3, CylinderGeometry, PlaneGeometry, SphereGeometry, TubeGeometry, Vector3 } = require('three');
const { RoundedBoxGeometry } = require('three/addons/geometries/RoundedBoxGeometry.js');
const sharp = require('sharp');

function orientation(yaw) {
  const {y, w} = Rotation({yaw});
  return [0, y, 0, w];
}

export async function addStreetFixtures(document, scene, buffer, {
  ground, curbOffset, junctionHalfSpan, avenueHalfSpan, sideStreetHalfSpan, lights,
}) {
  function material(name, [red, green, blue, metal, roughness]) {
    return document.createMaterial(name).setBaseColorFactor([red, green, blue, 1])
      .setMetallicFactor(metal).setRoughnessFactor(roughness);
  }

  const galvanized = material('Brushed galvanized steel', S.galvanized);
  const dark = material('Graphite painted steel', S.dark);
  const yellow = material('Signal yellow enamel', S.yellow);
  const bezel = material('Blackened signal louvers', S.bezel).setDoubleSided(true);
  const diffuser = material('Frosted streetlight diffuser', S.diffuser).setEmissiveFactor(S.emission);
  const lenses = S.names.map((name, row) => material('Signal lens ' + name, S.lenses[row]));
  const approaches = Array.from({length: H.directions}, (_, direction) => Street({
    direction, curbOffset, junctionHalfSpan, avenueHalfSpan, sideStreetHalfSpan,
    signHeight: H.signPost[2], lampHeight: H.lamp[2], foundation: H.anchor[1], boltHeight: H.bolt[2],
  }));

  function mesh(name, geometry, surface) {
    const primitive = document.createPrimitive().setMaterial(surface);
    for (const [semantic, attribute] of [['POSITION', 'position'], ['NORMAL', 'normal'], ['TEXCOORD_0', 'uv']]) {
      const data = geometry.getAttribute(attribute);
      if (!data) continue;
      primitive.setAttribute(semantic, document.createAccessor()
        .setType(data.itemSize === 2 ? 'VEC2' : 'VEC3').setBuffer(buffer).setArray(data.array));
    }
    if (geometry.index) primitive.setIndices(document.createAccessor()
      .setType('SCALAR').setBuffer(buffer).setArray(geometry.index.array));
    geometry.dispose();
    return document.createMesh(name).addPrimitive(primitive);
  }

  function insert(parent, name, shape, position, yaw = 0) {
    const node = document.createNode(name).setMesh(shape).setTranslation(position)
      .setRotation(orientation(yaw));
    parent.addChild(node);
    return node;
  }

  function assembly(name, direction, x, z) {
    const {east, up, south, yaw} = Junction({direction, x, ground, z});
    const group = document.createNode(name).setTranslation([east, up, south]).setRotation(orientation(yaw));
    scene.addChild(group);
    return group;
  }

  function roundBox(width, height, depth, bevel) {
    return new RoundedBoxGeometry(width, height, depth, H.bevelSegments, bevel);
  }

  async function signFace(name, width, height, color, label, text) {
    const svg = `<svg xmlns="http://www.w3.org/2000/svg" width="512" height="160" viewBox="0 0 512 160">
      <rect width="512" height="160" rx="15" fill="${color}"/>
      <rect x="13" y="13" width="486" height="134" rx="8" fill="none" stroke="${text}" stroke-width="5"/>
      <text x="256" y="107" text-anchor="middle" font-family="DejaVu Sans" font-size="65" font-weight="bold" fill="${text}">${label}</text>
    </svg>`;
    const texture = document.createTexture(name).setMimeType('image/png')
      .setImage(await sharp(Buffer.from(svg)).png().toBuffer());
    const painted = material(name, S.painted).setBaseColorTexture(texture);
    // glTF uses the top left of the sign texture as its UV origin.
    const plane = new PlaneGeometry(width, height);
    const uv = plane.getAttribute('uv');
    for (let i = 0; i < uv.count; i++) uv.setY(i, 1 - uv.getY(i));
    return mesh(name, plane, painted);
  }

  const streetName = [];
  for (const [index, street] of H.streets.entries()) {
    streetName.push(await signFace(street + ' sign', ...H.streetSign, S.street[0], H.labels[index], S.street[1]));
  }
  const signBack = mesh('Aluminum sign backing', roundBox(...H.signBack), galvanized);
  const noParking = await signFace('No Parking sign', ...H.parkingSign, S.parking[0], 'NO PARKING', S.parking[1]);
  const parkingBack = mesh('Parking sign backing', roundBox(...H.parkingBack), galvanized);
  const signPost = mesh('Round signpost', new CylinderGeometry(...H.signPost), galvanized);
  const anchor = mesh('Bolted foundation plate', roundBox(...H.anchor), galvanized);
  const anchorBolt = mesh('Foundation bolt', new CylinderGeometry(...H.bolt), dark);

  function legendPost(direction, road) {
    const group = assembly('Street sign assembly ' + direction, direction, road.signX, road.signZ);
    insert(group, 'Signpost', signPost, [0, road.signY, 0]);
    for (const arm of streetName.keys()) for (const side of [-1, 1]) {
      const s = Sign({direction, arm, side});
      insert(group, 'Street name backing', signBack, [s.backX, s.y, s.backZ], s.heading);
      insert(group, 'Street name', streetName[s.labelIndex], [s.faceX, s.y, s.faceZ], s.faceYaw);
    }
    for (const side of [-1, 1]) {
      const s = Sign({direction, arm: 0, side});
      insert(group, 'Parking sign backing', parkingBack, [0, s.parkingY, s.parkingBack]);
      insert(group, 'Parking regulation', noParking, [0, s.parkingY, s.parkingZ], s.reverseYaw);
    }
  }

  function signalAssembly() {
    const mount = (head, row) => Signal({poleHeight: H.pole[2], armLength: H.arm[2], heads: H.heads, head, row});
    const m = mount(0, 0);
    const pole = mesh('Tapered signal pole', new CylinderGeometry(...H.pole), galvanized);
    const arm = mesh('Raked mast arm', new CylinderGeometry(...H.arm).rotateZ(m.quarterTurn), galvanized);
    const collar = mesh('Mast collar', new CylinderGeometry(...H.collar), dark);
    const backplate = mesh('Rounded signal backplate', roundBox(...H.backplate), dark);
    const housing = mesh('Enamel signal housing', roundBox(...H.housing), yellow);
    const rim = mesh('Rubber lens rim', new CylinderGeometry(...H.rim).rotateX(m.quarterTurn), bezel);
    const hood = mesh('Curved glare hood', new CylinderGeometry(...H.hood, true, m.hoodStart, m.hoodSweep)
      .rotateX(m.quarterTurn), bezel);
    const lensShapes = lenses.map((surface, row) => mesh(S.names[row] + ' convex lens',
      new SphereGeometry(...H.lens).scale(1, 1, H.lensDepth), surface));
    for (const [direction, road] of approaches.entries()) {
      const placement = assembly('Signal assembly ' + direction, direction, road.signalX, road.signalZ);
      insert(placement, 'Foundation plate', anchor, [0, road.plateY, 0]);
      for (const x of H.offsets) for (const z of H.offsets) {
        insert(placement, 'Foundation bolt', anchorBolt, [x, road.boltY, z]);
      }
      insert(placement, 'Signal pole', pole, [0, m.poleY, 0]);
      insert(placement, 'Mast collar', collar, [0, m.collarY, 0]);
      insert(placement, 'Signal mast arm', arm, [m.armX, m.collarY, 0]);
      for (let head = 0; head < H.heads; head++) {
        const plate = mount(head, 0);
        insert(placement, 'Signal backplate', backplate, [plate.x, plate.center, plate.plateZ]);
        for (const [row, name] of S.names.entries()) {
          const s = mount(head, row);
          insert(placement, name + ' housing', housing, [s.x, s.y, s.housingZ]);
          insert(placement, name + ' gasket', rim, [s.x, s.y, s.gasketZ]);
          insert(placement, name + ' visor', hood, [s.x, s.y, s.visorZ]);
          insert(placement, 'CitySignal_' + H.axes[road.axis] + '_' + name + '_' + direction + '_' + head,
            lensShapes[row], [s.x, s.y, s.lensZ]);
        }
      }
      legendPost(direction, road);
    }
  }

  signalAssembly();
  const lampPost = mesh('Tapered streetlight pole', new CylinderGeometry(...H.lamp), dark);
  const armCurve = new CubicBezierCurve3(...H.curve.map(point => new Vector3(...point)));
  const lampArm = mesh('Rolled streetlight arm', new TubeGeometry(armCurve, ...H.pipe, false), dark);
  const lampHead = mesh('Cast streetlight head', roundBox(...H.lampHead), dark);
  const lampLens = mesh('Inset streetlight diffuser', roundBox(...H.diffuser), diffuser);
  const beam = lights.createLight('Warm LED streetlight').setType('spot').setColor(H.beamColor)
    .setIntensity(H.intensity).setRange(H.range).setInnerConeAngle(H.innerCone).setOuterConeAngle(H.outerCone);
  const aim = Beam({aim: H.beamAim});
  const beamRotation = [aim.x, aim.y, 0, aim.w];
  for (const [direction, road] of approaches.entries()) {
    for (let z = road.first; z < road.limit; z += road.pitch) {
      const lamp = assembly('Streetlight assembly ' + direction + ' at ' + z, direction, road.lampX, z);
      insert(lamp, 'Foundation plate', anchor, [0, road.plateY, 0]);
      insert(lamp, 'Streetlight pole', lampPost, [0, road.lampY, 0]);
      insert(lamp, 'Streetlight arm', lampArm, [0, 0, 0]);
      insert(lamp, 'Streetlight head', lampHead, H.headPoint);
      insert(lamp, 'Streetlight diffuser', lampLens, H.lensPoint);
      lamp.addChild(document.createNode('StreetlightBeam_' + direction + '_' + z)
        .setTranslation(H.beamPoint).setRotation(beamRotation)
        .setExtension('KHR_lights_punctual', beam));
    }
  }
}
