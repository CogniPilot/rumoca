import assert from 'node:assert/strict';
import test from 'node:test';
import {scalarTable} from '../viewer/fmu-session.mjs';
import {withWorldComponentObservations} from '../viewer/ocean-world-observations.mjs';
import {openWorld} from '../viewer/world-view.mjs';
import * as T from '../viewer/vendor/three.module.mjs';
import {sonarFaces,sonarView,sonarRanges,sonarMount,sonarHalfBearing} from '../viewer/cruiser-sonar-view.mjs';
import {nearestSonarContact,imagingBeepInterval} from '../viewer/cruiser-sonar.mjs';
import {SonarChart,SonarFix,SonarReturn,SonarSelect,SonarRing} from '../viewer/gui-charts.mjs';
import {sonarMap} from '../viewer/sonar-map.mjs';
import {underwaterLamp} from '../viewer/sub-lamp.mjs';
import {trainingWaveView} from '../viewer/training-wave-view.mjs';
import {mastCalibration, SonarVertexStage, SonarFragmentStage, submergedLampFragment, lampLayout,
  bindDiverUpdate, decisionReturn}
  from '../viewer/generated/earth-materials.mjs';

test('Ocean workers resolve nested Modelica observations to their FMI references', () => {
  const index = {variables: [
    {name: 'waves.dt', vr: 1},
    {name: 'world.waves.dt', vr: 2},
    {name: 'world.wind.field', vr: 3, dimensions: [2, 3]},
  ]};
  const observations = withWorldComponentObservations(index);
  const fields = scalarTable(observations.variables);
  assert.equal(fields.get('waves.dt').variable.vr, 1);
  assert.equal(fields.get('world.waves.dt').variable.vr, 2);
  const gust = fields.get('wind.field[2,3]');
  assert.equal(gust.variable.vr, fields.get('world.wind.field[2,3]').variable.vr);
  assert.equal(gust.offset, 5);
  assert.equal(index.variables.length, 3);
  assert.equal(withWorldComponentObservations(observations), observations);
});

test('the water sampler follows the rendered hull between wake and incident-grid samples', async t => {
  const scope = new AbortController();
  globalThis.document = {hidden:false};
  t.after(() => {
    scope.abort();
    delete globalThis.Worker;
    delete globalThis.document;
  });
  const field = (name,offset,count) => ({name,offset,count,shape:count===1 ? [] : [count]});
  const grid = [field('boatWater.tile',0,1024)];
  const wake = [field('waves.height',0,2),field('bowFrame',2,4),field('bowSpeed',6,2),field('bowSources',8,84)];
  const sampler = {observe:(time,east,north,fields,tile,single) => ({time,east,north,fields,tile,single})};
  for (const ecs of [false,true]) {
    const outputs = [field('boatPose',0,6),field('swell',6,4),field('boatWater.tide',10,1)];
    if (ecs) outputs.push(field('render.pose',11,7),field('boatWater.gridStamp',18,1));
    globalThis.Worker = class {
      terminate(){}
      postMessage({id,type,inputs},[profile]=[]) {
        if (profile) return profile.close();
        const first = type==='open';
        const layout = {outputs,sampled:[grid,wake],inputs:inputs?.map((name,i)=>field(name,i,1))};
        const values = new Float64Array([4,3,0,0,0,-.45, .5,-1.5,.12,.04,.25, 8,9,0,.5,.5,.5,.5, .4]);
        const sampled = first ? [new Float64Array(1024).fill(.15),new Float64Array(92)] : [];
        if (first) {
          values.set([2,3,0,0,0,0]);
          values.set([2,3,0,1,0,0,0],11);
          sampled[1].set([2,3,1,0,6,.1,4,.65,.12],2);
        }
        this.onmessage({data:{id,time:first ? .42 : .47,layout,values,sampled}});
      }
    };
    const world = await openWorld('whaler',.45,0,1,{signal:scope.signal});
    const initial = world.vesselFrame();
    const next = Promise.withResolvers();
    world.setAfterAdvance(next.resolve);
    world.advance(5);
    await next.promise;
    assert.equal(initial.surface.observe(sampler).east,2);
    const sample = world.vesselFrame().surface.observe(sampler);
    assert.deepEqual([sample.time,sample.east,sample.north],[.47,...(ecs ? [8,9] : [4,3])]);
    assert.ok(Math.abs(sample.fields[6]-(ecs ? Math.PI/2 : -.45))<1e-12);
    assert.deepEqual(sample.fields.slice(0,6),[ecs ? .4 : .42,.25,.5,-1.5,.12,.04]);
    assert.deepEqual(sample.fields.slice(7,12),[6,.1,4,.65,.12]);
    assert.equal(sample.tile[0],.15);
    assert.equal(sample.single,true);
    world.setWakeEnabled(false);
    world.setWakeEnabled(true);
    assert.equal(world.vesselFrame().surface.observe(sampler).fields.length,6);
  }
});

test('survey captures publish the four calibrated axes and bind their local light field', () => {
  for (let i = 0; i < 4; i++) {
    assert.deepEqual(mastCalibration(i), {azimuthRad:i*Math.PI/2, fovDegrees:200});
  }
  const lamp = submergedLampFragment('local wave field');
  assert.equal(lamp.split('local wave field').length, 2);
  assert(!lamp.includes('ocean_light_field'));
});

test('submerged lights and hulls use the same current camera pose and fit their atlas', t => {
  const scene=new T.Scene(), occluders=new T.Scene(), camera=new T.PerspectiveCamera(60,2,.045,20);
  const mount=new T.Group(), hull=new T.Group(), sunStrength={value:.8};
  mount.add(camera);
  mount.position.set(9,1,2);
  camera.position.set(3,0,3);
  hull.position.set(2,0,0);
  const light=new T.SpotLight(0xffcc66,40,20,Math.PI/6,.35);
  light.position.set(2,2,5);
  light.target.position.set(1,3,0);
  const shadows=[];
  let uniforms,destination=null;
  const renderer={
    capabilities:{isWebGL2:false},getContext(){return {};},
    getRenderTarget(){return destination;},setRenderTarget(target){destination=target;},
    getDrawingBufferSize(size){size.set(960,480);},
    render(pass,eye){
      if(pass===occluders)shadows.push(eye.projectionMatrix.clone());
      else if(pass!==scene)uniforms=pass.children[0].material.uniforms;
    }
  };
  const draw=underwaterLamp(T,renderer,{occluders,uniforms:{sunStrength}},
    {lightField:{glsl:'',uniforms:{}},U:{tide:{value:0}}});
  t.after(draw.dispose);
  const fleet=Array(lampLayout.slots+1).fill(hull), lights=Array(fleet.length).fill(light);
  const capture=()=>draw(scene,camera,{shafts:40,detail:3},lights,-1,false,fleet);
  capture();
  assert.equal(uniforms.glowCount.value,lampLayout.slots);
  assert.equal(uniforms.lampCount.value,lampLayout.slots);
  assert.equal(uniforms.shaftSteps.value,lampLayout.maxShafts);
  assert.equal(uniforms.steps.value,lampLayout.maxSteps);
  assert.equal(shadows.length,lampLayout.slots);
  assert.deepEqual(uniforms.eyeToWorld.value.elements.slice(12,15),[12,1,5]);
  assert.deepEqual(uniforms.eyeToHull.value.at(-1).elements.slice(12,15),[10,1,5]);
  assert.deepEqual(uniforms.lampProjection.value[0].toArray(),[0,5,10,14].map(i=>shadows[0].elements[i]));
  assert.ok(Math.abs(uniforms.beam.value[0].x-Math.tan(light.angle))<1e-12);
  mount.position.set(-4,3,1);
  hull.position.set(1,3,2);
  capture();
  assert.deepEqual(uniforms.eyeToHull.value[0].elements.slice(12,15),[-2,0,2]);
  assert.equal(shadows.length,lampLayout.slots,'a moving camera reuses unchanged shadow poses');
  light.angle*=.75;
  draw(scene,camera,{shafts:12,detail:1},[light],0,true,[]);
  assert.equal(shadows.length,lampLayout.slots+1,'changing the lens invalidates the projection');
  assert.equal(uniforms.glowCount.value,0);
  assert.equal(uniforms.shaftSteps.value,0);
  assert.equal(uniforms.steps.value,6);
  assert.equal(destination,null);
});

test('sonar uploads each valid return in body axes exactly once, retaining each ping pose', () => {
  const view = sonarMap(T, new T.Scene());
  const rows = new Float64Array(360);
  rows.set([12, 8, -4, Math.PI/2]);
  rows.set([2, 0, -.5, 0, 0, 0, 1, NaN, 1], 8);
  rows.set([13, 7, -3, -.5], 180);
  rows.set([0, 0, .5], 188);
  view.update(rows);
  const [echoes, path] = view.group.children;
  const {attributes, instanceCount} = echoes.geometry;
  assert.equal(echoes.material.vertexShader, SonarVertexStage);
  assert.equal(echoes.material.fragmentShader, SonarFragmentStage);
  assert.equal(instanceCount, 2);
  assert.deepEqual([...attributes.beam.array.slice(0, 6)], [2, 0, -.5, 0, 0, .5]);
  assert.deepEqual([...attributes.center.array.slice(0, 6)], [12, 8, -4, 13, 7, -3]);
  assert.deepEqual([...attributes.heading.array.slice(0, 2)], [Math.fround(Math.PI/2), -.5]);
  assert.equal(path.geometry.drawRange.count, 2);
  view.update([]);
  assert.equal(echoes.geometry.instanceCount, 0);
  assert.equal(path.geometry.drawRange.count, 0);
});

test('training water and its grid share each lane’s directed wave and focus radius', () => {
  const scene = new T.Scene(), waves = trainingWaveView(T, scene, 2, 7);
  waves.set(0, 2, 1, .5, 3, 0, -.25);
  waves.set(1, -4, 8, .25, 2, Math.PI/2, .5);
  waves.flush(2, false);
  const [surface, grid] = scene.children;
  const swell = surface.geometry.attributes.waveSwell;
  assert.equal(swell, grid.geometry.attributes.waveSwell);
  assert.deepEqual([...swell.array.slice(0, 4)], [.5, 3, 0, -.25]);
  assert(Math.abs(swell.getY(1)) < 1e-6);
  assert.equal(swell.getZ(1), 2);
  assert.equal(surface.material.uniforms.patchRadius.value, 7);
  waves.flush(1, true);
  assert.equal(grid.material.uniforms.patchRadius.value, 12);
  assert.equal(surface.geometry.instanceCount, 1);
  waves.dispose();
  assert.equal(scene.children.length, 0);
});

test('diver training carries a future reward across the six-decision boundary', () => {
  let value = 1;
  for (let i = 0; i < 6; i++) value = decisionReturn(0, value);
  assert(Math.abs(value - .94**6) < 1e-12);
  assert.throws(() => bindDiverUpdate('', {p:80,inputs:{previousGradient:80},out:16}),
    /Invalid DiverLiveUpdate layout/);
});

test('cruiser imaging preserves the forward fan, tilted transducer and north-up chart',()=>{
  assert.deepEqual(sonarRanges,[100,200,350]);
  assert.deepEqual(sonarMount,[1,0,-.81]);
  assert.equal(sonarHalfBearing,Math.PI/4);
  const ray=SonarReturn({rangeM:20,bearing:Math.PI/6,elevation:0});
  assert.ok(Math.abs(ray.degrees-30)<1e-10);
  assert.equal(ray.side,1);
  assert.ok(Math.abs(ray.port-10)<1e-10);
  const fix=SonarFix({east:30,north:80,roll:Math.PI/2,pitch:0,yaw:Math.PI/2,ahead:5,port:0,up:-1});
  assert.ok(Math.abs(fix.fixEast-28.19)<1e-10);
  assert.equal(fix.fixNorth,86);
  const frame=SonarChart({east:30,north:80,yaw:0,rangeM:200,width:640,height:350,fit:1});
  assert.deepEqual([frame.centerEast,frame.centerNorth,frame.grid,frame.scale],[106,80,100,470/640]);
  assert.equal(frame.startAngle,-Math.PI/4);
  assert.equal(frame.endAngle,Math.PI/4);
  const guides=rangeM=>[1,2,3,4].map(ring=>SonarRing({rangeM,ring,index:12,below:0}).metres);
  assert.deepEqual(guides(350),[100,200,300,350]);
  assert.deepEqual(guides(100),[25,50,75,100]);
});

test('cruiser sonar separates structure rows, isolated echoes and dispersed schools',()=>{
  const echo=(beam,kind=2,x=beam*.5)=>({r:9+beam*.01,beam,kind,xyz:[x,0,-1]});
  assert.equal(nearestSonarContact([echo(19),echo(20),echo(21)]),null);
  assert.equal(nearestSonarContact([echo(0),echo(1),echo(2)]),9);
  assert.equal(nearestSonarContact([echo(0,3),echo(1,3),echo(2,3,3)]),null);
  assert.equal(nearestSonarContact([echo(0,3),echo(1,3),echo(2,3)]),9);
  assert.equal(nearestSonarContact([echo(0,4)]),9);
  assert.equal(imagingBeepInterval(9),1665);
  assert.equal(SonarSelect({kind:4,rangeM:30,hasAnimal:0,nearest:2}).take,1);
  assert.equal(SonarSelect({kind:1,rangeM:2,hasAnimal:1,nearest:30}).take,0);
});

test('cruiser sonar leaves gaps at depth discontinuities and picks in CSS pixels',()=>{
  const p=(beam,x,y,z)=>({beam,kind:1,r:10,xyz:[x,y,z]});
  const points=[p(0,7,0,-1),p(1,7,5,-1),p(21,20,0,-2),p(22,20,5,-13)];
  assert.deepEqual(sonarFaces(points),[points.slice(0,3)]);
  const canvas={width:640,height:350,getContext:()=>({}),
    getBoundingClientRect:()=>({width:320,height:175,left:12,top:20})};
  const view=sonarView(canvas);
  view.update(points);
  const [x,y]=points[1].screen;
  assert.equal(view.pick({clientX:12+x/2,clientY:20+y/2}),points[1]);
  assert.equal(view.pick({clientX:-1,clientY:-1}),undefined);
  assert.ok(points[1].screen[0]<points[0].screen[0]);
});

test('YRU pressure station indices, tube counts and fixture dimensions agree with the tunnel survey', async () => {
  const {yruFacilityParts, testSection, tapCounts, finishes} = await import('../viewer/yru-tunnel-geometry.mjs');
  const parts = yruFacilityParts(), byName = name => parts.filter(p => p.name === name);
  assert.equal(parts.length, 259);
  assert.equal(byName('Test plate').length, 4);
  assert.equal(byName('Flexible turning vane').length, 32);
  assert.equal(byName('Fan rotor hub').length, 2);
  assert.equal(byName('Pitched yellow fan blade').length, 8);
  assert.equal(byName('Honeycomb straightener')[0].triangles.length, 12240);
  for (const part of parts) {
    assert.ok(Object.hasOwn(finishes, part.finish), part.name);
    if (!part.positions) continue;
    assert.ok(part.positions.every(p => p.length === 3 && p.every(Number.isFinite)), part.name);
    assert.ok(part.triangles.every(face => face.every(i => Number.isInteger(i) && i >= 0 && i < part.positions.length)), part.name);
  }
  for (const [name, taps] of Object.entries(tapCounts)) {
    const [sail] = byName(name);
    const pipes = parts.filter(p => p.name.startsWith(name + ' PVC pressure line '));
    assert.equal(pipes.length, taps.reduce((n, count) => n + count, 0));
    assert.ok(pipes.every(pipe => pipe.path.length === 8 && pipe.path.every(p => p.every(Number.isFinite))));
    assert.equal(sail.positions.length, 78);
    assert.equal(sail.triangles.length, 120);
  }
  const genoa = byName('Genoa')[0].positions;
  assert.equal(genoa[13][2], .93);
  assert.equal(genoa[25][2], .93);
  assert.equal(genoa.at(-1)[2], testSection.genoaTop);
  const [first, second] = byName('Column foot plate');
  assert.notEqual(first.size, second.size);
  assert.deepEqual(first.size, second.size);
});

test('the YRU lattice keeps millimetre conversion, plate elevation and panel winding', async () => {
  const {tunnelPoint, paperPanels} = await import('../viewer/yru-paper-geometry.mjs');
  const point = tunnelPoint([1000, 500, 0], 90);
  assert.ok(Math.abs(point[0]) < 1e-12);
  assert.deepEqual(point.slice(1), [1, 1.1]);
  const sections = [[[0, 0, 0], [1000, 0, 0]], [[0, 1000, 1000], [1000, 1000, 1000]]];
  const panels = paperPanels({G3: {sections}, M2: {sections}}, 'G3M2', 0);
  assert.equal(panels.length, 2);
  assert.deepEqual(panels[0], [[0, 0, .6], [1, 0, .6], [1, 1, 1.6], [0, 1, 1.6]]);
});
