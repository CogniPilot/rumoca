import assert from 'node:assert/strict';
import {readFile} from 'node:fs/promises';
import test from 'node:test';

const resources=new URL('../../../modelica/packs/RumPakStd/Worlds/City/',import.meta.url);
const sceneData=Promise.all([
  readFile(new URL('Resources/Visualization/City.glb',resources)),
  readFile(new URL('Layout.mo',resources),'utf8'),
]).then(([bytes,layout])=>{
  const end=20+bytes.readUInt32LE(12);
  const city=JSON.parse(bytes.toString('utf8',20,end));
  const dimension=name=>Number(layout.match(new RegExp(`${name}\\(unit="m"\\)=([\\d.]+)`))[1]);
  return {city,dimension,binary:bytes.subarray(end+8)};
});

test('block fill leaves all four rounded corners to the junction mesh',async()=>{
  const {city,dimension}=await sceneData;
  const frontage=dimension('frontageOffset');
  const lots=city.nodes.filter(node=>/^Block \d+ paving$/.test(node.name));
  assert.equal(lots.length,4);
  for(const {mesh,translation} of lots){
    const {POSITION}=city.meshes[mesh].primitives[0].attributes;
    const {min,max}=city.accessors[POSITION];
    for(const axis of [0,2]){
      const nearest=Math.sign(translation[axis])*(translation[axis]+(translation[axis]>0?min[axis]:max[axis]));
      assert.ok(nearest>=frontage-1e-5,'paving must start behind the street corner');
    }
  }
});

function worldCurbVertices(city,binary,node){
  const primitive=city.meshes[node.mesh].primitives.find(({material})=>
    city.materials[material].name==='MI_Trim_MetalConcrete');
  const accessor=city.accessors[primitive.attributes.POSITION];
  const view=city.bufferViews[accessor.bufferView],stride=view.byteStride??12;
  const start=(view.byteOffset??0)+(accessor.byteOffset??0);
  const [tx,ty,tz]=node.translation??[0,0,0],sy=node.rotation?.[1]??0,cy=node.rotation?.[3]??1;
  const [sx,sh,sz]=node.scale??[1,1,1],cos=1-2*sy*sy,sin=2*sy*cy;
  return Array.from({length:accessor.count},(_,i)=>{
    const offset=start+i*stride;
    const x=sx*binary.readFloatLE(offset),y=sh*binary.readFloatLE(offset+4),z=sz*binary.readFloatLE(offset+8);
    return [tx+cos*x+sin*z,ty+y,tz+cos*z-sin*x];
  });
}

test('straight curb and rounded junction share the same profile at every join',async()=>{
  const {city,dimension,binary}=await sceneData;
  const halfSpan=dimension('junctionHalfSpan'),laneWidth=dimension('laneWidth');
  const curb=dimension('curbOffset'),frontage=dimension('frontageOffset');
  const ends=city.nodes.filter(({name,translation})=>name==='Street approach' &&
    Math.abs(Math.hypot(translation[0],translation[2])-halfSpan-laneWidth)<1e-4);
  const junction=worldCurbVertices(city,binary,city.nodes.find(n=>n.name==='Central junction'));
  assert.equal(ends.length,4);
  for(const end of ends){
    const axis=Math.abs(end.translation[0])>Math.abs(end.translation[2])?0:2;
    const seam=Math.sign(end.translation[axis])*halfSpan;
    const section=vertices=>new Set(vertices.filter(p=>
      Math.abs(p[axis]-seam)<1e-4 && Math.abs(p[2-axis])>=curb-.05 && Math.abs(p[2-axis])<=frontage+.05)
      .map(p=>p.map(x=>Math.round(x*1000)).join(',')));
    const expected=section(junction);
    assert.ok(expected.size>12,'junction has the two curb and pavement profiles');
    assert.deepEqual(section(worldCurbVertices(city,binary,end)),expected,'curb seam at '+end.translation.join(','));
  }
});

test('the stacked side-window frames leave space at the floor joins',async()=>{
  const {city}=await sceneData;
  const windows=city.nodes.filter(node=>node.name==='Corner building side window');
  assert.equal(windows.length,35);
  const frameBounds=({mesh,translation,scale=[1,1,1]})=>{
    const frame=city.meshes[mesh].primitives.find(({material})=>city.materials[material].name==='MI_Trim_MetalConcrete');
    const {min,max}=city.accessors[frame.attributes.POSITION];
    return [translation[1]+scale[1]*min[1],translation[1]+scale[1]*max[1]];
  };
  const columns=Map.groupBy(windows,node=>node.translation[2]);
  for(const column of columns.values()){
    const bounds=column.map(frameBounds).sort((a,b)=>a[0]-b[0]);
    for(let i=1;i<bounds.length;i++)assert.ok(bounds[i][0]-bounds[i-1][1]>.02,'the adjacent trims are disjoint');
  }
});

test('the side window draws one mapped room surface',async()=>{
  const {city}=await sceneData;
  const {mesh}=city.nodes.find(node=>node.name==='Corner building side window');
  const panes=city.meshes[mesh].primitives;
  const material=pane=>city.materials[pane.material];
  const room=panes.find(pane=>material(pane).name==='City room 1');
  assert.ok(room && room.attributes.TEXCOORD_0 !== undefined);
  assert.ok(material(room).pbrMetallicRoughness.baseColorTexture);
  assert.ok(panes.every(pane=>material(pane).name!=='City window glass'));
});

test('the City GLB places a road-facing emitter under every streetlight diffuser', async () => {
  const {city} = await sceneData;
  const lamps = city.nodes.filter(node => node.name.startsWith('Streetlight assembly '));
  assert.ok(lamps.length > 0);
  for (const lamp of lamps) {
    const children = lamp.children.map(index => city.nodes[index]);
    const lens = children.find(node => node.name === 'Streetlight diffuser');
    const beam = children.find(node => node.name.startsWith('StreetlightBeam_'));
    const {light} = beam.extensions.KHR_lights_punctual;
    const fixture = city.extensions.KHR_lights_punctual.lights[light];
    assert.equal(fixture.type, 'spot');
    assert.ok(fixture.intensity > 0 && fixture.range > lens.translation[1]);
    assert.ok(beam.translation[1] < lens.translation[1]);
    const [x,y,z,w] = beam.rotation;
    const direction = [-2*(x*z+w*y), -2*(y*z-w*x), -1+2*(x*x+y*y)];
    assert.ok(direction[0] < 0 && direction[1] < -.8, 'the beam aims down and in toward the street');
  }
});

test('authored junction, sign and light placements agree with the packaged City scene', async () => {
  const {District, Hardware, Junction, Street, Beam} = await import('../authoring/generated/city.mjs');
  const {city} = await sceneData;
  const dimensions = District(Hardware);
  const ground = dimensions.roadElevation + dimensions.sidewalkRise;
  const close = (a, b) => assert.ok(Math.abs(a - b) < 1e-12, a + ' versus ' + b);
  const check = (name, direction, x, z) => {
    const node = city.nodes.find(n => n.name === name);
    assert.ok(node, name);
    const {east, up, south} = Junction({direction, x, ground, z});
    [east, up, south].forEach((v, i) => close(v, node.translation[i]));
  };
  const beam = Beam({aim: Hardware.beamAim});
  let count = 0;
  for (let direction = 0; direction < Hardware.directions; direction++) {
    const road = Street({...dimensions, direction, signHeight: Hardware.signPost[2],
      lampHeight: Hardware.lamp[2], foundation: Hardware.anchor[1], boltHeight: Hardware.bolt[2]});
    check('Signal assembly ' + direction, direction, road.signalX, road.signalZ);
    check('Street sign assembly ' + direction, direction, road.signX, road.signZ);
    assert.ok(road.pitch > 0);
    for (let z = road.first; z < road.limit; z += road.pitch) {
      check('Streetlight assembly ' + direction + ' at ' + z, direction, road.lampX, z);
      const light = city.nodes.find(n => n.name === 'StreetlightBeam_' + direction + '_' + z);
      [beam.x, beam.y, 0, beam.w].forEach((v, i) => close(v, light.rotation[i]));
      count++;
    }
  }
  assert.equal(count, city.nodes.filter(n => n.name.startsWith('Streetlight assembly ')).length);
});

test('each fire escape flight reverses at the landing and the side rails span a full rise', async () => {
  const {Stair, Flight, Rail} = await import('../authoring/generated/city.mjs');
  for (let level = 0; level < Stair.storeys; level++) {
    const flight = Flight({...Stair, level, baseY: 5, baseZ: -10});
    assert.equal(flight.y, 5 + level * Stair.rise);
    assert.equal(flight.scale, level % 2 ? -1 : 1);
    assert.equal(flight.z, level % 2 ? -10 + Stair.run : -10);
  }
  const rail = Rail({startY: Stair.top, endY: Stair.top - Stair.rise, startZ: 0, endZ: Stair.run});
  assert.ok(Math.abs(Math.cos(rail.tilt) * rail.length + Stair.rise) < 1e-12);
  assert.ok(Math.abs(Math.sin(rail.tilt) * rail.length - Stair.run) < 1e-12);
});

test('Modelica locates the corner façades, utility covers and four sets of lane markings', async () => {
  const {District, Hardware, Approach, Block, Facade, Furniture} = await import('../authoring/generated/city.mjs');
  const {city} = await sceneData;
  const layout = District(Hardware);
  function bounds(node) {
    const positions = city.meshes[node.mesh].primitives.map(p => city.accessors[p.attributes.POSITION]);
    return [0,1,2].map(i => [Math.min(...positions.map(p => p.min[i])), Math.max(...positions.map(p => p.max[i]))]);
  }
  const named = name => city.nodes.filter(n => n.name === name);
  const crossingDepth = bounds(named('Central junction')[0])[2][1];
  const covers = [];
  const signs = [];
  for (let index = 0; index < 4; index++) {
    const [corner] = named('Block ' + (index + 1) + ' corner building');
    const [[minX, maxX], [minY], [nearZ, farZ]] = bounds(corner);
    const block = Block({...layout, index, width:maxX-minX, nearZ, farZ});
    const origin = Facade({minX, maxX, minY, maxZ:farZ, widthScale:1, centerX:block.center,
      centerZ:block.facadeZ, heading:block.heading, ground:layout.ground});
    assert.deepEqual([origin.x, origin.y, origin.z], corner.translation);
    const f = Furniture({...layout, ...block});
    assert.deepEqual([f.drainX,f.drainY,f.drainZ], named('Curb drain')[index].translation);
    if (f.hasCover) covers.push([f.manholeX,f.manholeY,f.manholeZ]);
    const road = Approach({...layout, direction:index, crossingDepth});
    if (road.showStop) signs.push('STOP');
    if (road.showOnly) signs.push('ONLY',road.turn ? 'Right turn arrow' : 'Straight arrow');
    if (road.showSlow) signs.push('SLOW');
  }
  assert.deepEqual(covers, named('Street manhole').map(n => n.translation));
  assert.deepEqual(signs, city.nodes.filter(n => /^(?:STOP|SLOW|ONLY|Straight arrow|Right turn arrow)$/.test(n.name)).map(n => n.name));
});
