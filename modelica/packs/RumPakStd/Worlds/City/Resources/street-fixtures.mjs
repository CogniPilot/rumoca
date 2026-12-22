import { createRequire } from 'node:module';

const require = createRequire(import.meta.url);
const { BoxGeometry, CubicBezierCurve3, CylinderGeometry, PlaneGeometry, Quaternion, SphereGeometry, TubeGeometry, Vector3 } = require('three');
const { RoundedBoxGeometry } = require('three/addons/geometries/RoundedBoxGeometry.js');
const sharp = require('sharp');

const signals = [
  { name: 'Red', color: [0.24, 0.008, 0.006] },
  { name: 'Amber', color: [0.3, 0.095, 0.004] },
  { name: 'Green', color: [0.009, 0.21, 0.075] },
];

export async function addStreetFixtures(document, scene, buffer, {
  ground, curbOffset, junctionHalfSpan, avenueHalfSpan, sideStreetHalfSpan, lights,
}) {
  function material(name, color, metal, roughness) {
    return document.createMaterial(name).setBaseColorFactor([...color, 1])
      .setMetallicFactor(metal).setRoughnessFactor(roughness);
  }

  const galvanized = material('Brushed galvanized steel', [0.28, 0.31, 0.32], 0.58, 0.4);
  const dark = material('Graphite painted steel', [0.037, 0.043, 0.041], 0.24, 0.48);
  const yellow = material('Signal yellow enamel', [0.62, 0.26, 0.028], 0.13, 0.34);
  const bezel = material('Blackened signal louvers', [0.026, 0.029, 0.025], 0.1, 0.49)
    .setDoubleSided(true);
  const diffuser = material('Frosted streetlight diffuser', [0.67, 0.72, 0.75], 0, 0.28)
    .setEmissiveFactor([0.92, 0.73, 0.52]);
  const lenses = signals.map(({ name, color }) => material('Signal lens ' + name, color, 0.1, 0.2));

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
      .setRotation([0, Math.sin(yaw / 2), 0, Math.cos(yaw / 2)]);
    parent.addChild(node);
    return node;
  }

  function junctionPoint(x, y, z, yaw) {
    return [x * Math.cos(yaw) + z * Math.sin(yaw), ground + y, z * Math.cos(yaw) - x * Math.sin(yaw)];
  }

  function roundBox(width, height, depth, bevel) {
    return new RoundedBoxGeometry(width, height, depth, 2, bevel);
  }

  async function signFace(name, width, height, color, label, text) {
    const svg = `<svg xmlns="http://www.w3.org/2000/svg" width="512" height="160" viewBox="0 0 512 160">
      <rect width="512" height="160" rx="15" fill="${color}"/>
      <rect x="13" y="13" width="486" height="134" rx="8" fill="none" stroke="${text}" stroke-width="5"/>
      <text x="256" y="107" text-anchor="middle" font-family="DejaVu Sans" font-size="65" font-weight="bold" fill="${text}">${label}</text>
    </svg>`;
    const texture = document.createTexture(name).setMimeType('image/png')
      .setImage(await sharp(Buffer.from(svg)).png().toBuffer());
    const painted = material(name, [1, 1, 1], 0.05, 0.55).setBaseColorTexture(texture);
    // glTF uses the top left of the sign texture as its UV origin.
    const plane = new PlaneGeometry(width, height);
    const uv = plane.getAttribute('uv');
    for (let i = 0; i < uv.count; i++) uv.setY(i, 1 - uv.getY(i));
    return mesh(name, plane, painted);
  }

  const streetName = [
    await signFace('Market Street sign', 0.88, 0.275, '#165f49', 'MARKET ST', '#fffdf0'),
    await signFace('Union Avenue sign', 0.88, 0.275, '#165f49', 'UNION AVE', '#fffdf0'),
  ];
  const signBack = mesh('Aluminum sign backing', roundBox(0.91, 0.30, 0.035, 0.018), galvanized);
  const noParking = await signFace('No Parking sign', 0.66, 0.22, '#f3eee1', 'NO PARKING', '#a72228');
  const parkingBack = mesh('Parking sign backing', roundBox(0.69, 0.245, 0.028, 0.014), galvanized);
  const signPost = mesh('Round signpost', new CylinderGeometry(0.032, 0.038, 2.8, 20), galvanized);
  const anchor = mesh('Bolted foundation plate', roundBox(0.38, 0.06, 0.38, 0.012), galvanized);
  const anchorBolt = mesh('Foundation bolt', new CylinderGeometry(0.023, 0.023, 0.03, 6), dark);
  const legendPost = (x, z, yaw, index) => {
    const group = document.createNode('Street sign assembly ' + index).setTranslation(junctionPoint(x, 0, z, yaw))
      .setRotation([0, Math.sin(yaw / 2), 0, Math.cos(yaw / 2)]);
    scene.addChild(group);
    insert(group, 'Signpost', signPost, [0, 1.4, 0]);
    for (const [arm, heading] of [[0, 0], [1, Math.PI / 2]]) {
      const y = 2.64 - arm * 0.31;
      const face = streetName[(index + arm) % 2];
      for (const side of [-1, 1]) {
        insert(group, 'Street name backing', signBack,
          [0.026 * Math.sin(heading) * side, y, 0.026 * Math.cos(heading) * side], heading);
        insert(group, 'Street name', face, [0.046 * Math.sin(heading) * side, y, 0.046 * Math.cos(heading) * side],
          heading + (side < 0 ? Math.PI : 0));
      }
    }
    for (const side of [-1, 1]) {
      insert(group, 'Parking sign backing', parkingBack, [0, 1.93, 0.026 * side]);
      insert(group, 'Parking regulation', noParking, [0, 1.93, 0.041 * side], side < 0 ? Math.PI : 0);
    }
  };

  function signalAssembly({ poleHeight, armLength, headCount }) {
    const pole = mesh('Tapered signal pole', new CylinderGeometry(0.071, 0.112, poleHeight, 24), galvanized);
    const arm = mesh('Raked mast arm', new CylinderGeometry(0.047, 0.074, armLength, 20)
      .rotateZ(Math.PI / 2), galvanized);
    const collar = mesh('Mast collar', new CylinderGeometry(0.104, 0.104, 0.115, 24), dark);
    const backplate = mesh('Rounded signal backplate', roundBox(0.44, 1.12, 0.070, 0.035), dark);
    const housing = mesh('Enamel signal housing', roundBox(0.328, 0.298, 0.215, 0.035), yellow);
    const rim = mesh('Rubber lens rim', new CylinderGeometry(0.113, 0.113, 0.025, 32).rotateX(Math.PI / 2), bezel);
    const hood = mesh('Curved glare hood', new CylinderGeometry(
      0.124, 0.119, 0.15, 24, 1, true, Math.PI * 0.39, Math.PI * 1.22,
    ).rotateX(Math.PI / 2), bezel);
    const lensShapes = lenses.map((surface, index) => mesh(signals[index].name + ' convex lens',
      new SphereGeometry(0.105, 28, 16).scale(1, 1, 0.14), surface));
    for (let direction = 0; direction < 4; direction++) {
      const yaw = direction * Math.PI / 2;
      const axis = direction % 2 === 0 ? 'NS' : 'EW';
      const placement = document.createNode('Signal assembly ' + direction)
        .setTranslation(junctionPoint(curbOffset + .9, 0, -junctionHalfSpan + 1.05, yaw))
        .setRotation([0, Math.sin(yaw / 2), 0, Math.cos(yaw / 2)]);
      scene.addChild(placement);
      insert(placement, 'Foundation plate', anchor, [0, 0.03, 0]);
      for (const x of [-0.127, 0.127]) for (const z of [-0.127, 0.127]) {
        insert(placement, 'Foundation bolt', anchorBolt, [x, 0.075, z]);
      }
      insert(placement, 'Signal pole', pole, [0, poleHeight / 2, 0]);
      insert(placement, 'Mast collar', collar, [0, poleHeight - 0.14, 0]);
      insert(placement, 'Signal mast arm', arm, [-armLength / 2, poleHeight - 0.14, 0]);
      for (let head = 0; head < headCount; head++) {
        const x = -armLength * (head + 1) / headCount;
        const center = poleHeight - 0.43;
        insert(placement, 'Signal backplate', backplate, [x, center, 0.065]);
        for (const [row, signal] of signals.entries()) {
          const y = center + (1 - row) * 0.325;
          insert(placement, signal.name + ' housing', housing, [x, y, 0.202]);
          insert(placement, signal.name + ' gasket', rim, [x, y, 0.315]);
          insert(placement, signal.name + ' visor', hood, [x, y, 0.389]);
          insert(placement, 'CitySignal_' + axis + '_' + signal.name + '_' + direction + '_' + head,
            lensShapes[row], [x, y, 0.329]);
        }
      }
      legendPost(curbOffset + .55, junctionHalfSpan + 1.4, yaw, direction);
    }
  }

  signalAssembly({poleHeight: 5.72, armLength: 3.58, headCount: 1});

  const lampHeight = 5.9;
  const lampPost = mesh('Tapered streetlight pole', new CylinderGeometry(0.054, 0.10, lampHeight, 24), dark);
  const armCurve = new CubicBezierCurve3(
    new Vector3(0, 5.58, 0), new Vector3(0, 6.46, 0),
    new Vector3(-0.78, 6.44, 0), new Vector3(-1.35, 6.44, 0),
  );
  const lampArm = mesh('Rolled streetlight arm', new TubeGeometry(armCurve, 24, 0.041, 10, false), dark);
  const lampHead = mesh('Cast streetlight head', roundBox(0.57, 0.139, 0.282, 0.058), dark);
  const lampLens = mesh('Inset streetlight diffuser', roundBox(0.42, 0.033, 0.208, 0.015), diffuser);
  const beam = lights.createLight('Warm LED streetlight').setType('spot').setColor([1, .78, .58])
    .setIntensity(650).setRange(22).setInnerConeAngle(.47).setOuterConeAngle(.88);
  const beamRotation = new Quaternion().setFromUnitVectors(new Vector3(0, 0, -1),
    new Vector3(-.38, -1, 0).normalize()).toArray();
  for (let direction = 0; direction < 4; direction++) {
    const yaw = direction * Math.PI / 2;
    const end = direction % 2 === 0 ? sideStreetHalfSpan : avenueHalfSpan;
    for (let z = junctionHalfSpan + 9.3; z < end - 3; z += 19.2) {
      const lamp = document.createNode('Streetlight assembly ' + direction + ' at ' + z)
        .setTranslation(junctionPoint(curbOffset + .63, 0, z, yaw))
        .setRotation([0, Math.sin(yaw / 2), 0, Math.cos(yaw / 2)]);
      scene.addChild(lamp);
      insert(lamp, 'Foundation plate', anchor, [0, 0.03, 0]);
      insert(lamp, 'Streetlight pole', lampPost, [0, lampHeight / 2, 0]);
      insert(lamp, 'Streetlight arm', lampArm, [0, 0, 0]);
      insert(lamp, 'Streetlight head', lampHead, [-1.45, 6.44, 0]);
      insert(lamp, 'Streetlight diffuser', lampLens, [-1.49, 6.35, 0]);
      lamp.addChild(document.createNode('StreetlightBeam_' + direction + '_' + z)
        .setTranslation([-1.49, 6.31, 0]).setRotation(beamRotation)
        .setExtension('KHR_lights_punctual', beam));
    }
  }
}
