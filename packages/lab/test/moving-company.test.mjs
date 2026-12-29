// SPDX-License-Identifier: Apache-2.0
import test from 'node:test';
import assert from 'node:assert/strict';
import {readFile} from 'node:fs/promises';
import {liftSamples} from '../viewer/worlds/moving-company/lift-replay.mjs';
import {movingCompany} from '../moving-company.mjs';
import {creaseNormals} from '../crease-normals.mjs';
import {nearWeight} from '../viewer/level-of-detail.mjs';
import {board} from '../viewer/worlds/moving-company/carton.mjs';
import {coat,tread,robotFinish} from '../viewer/worlds/moving-company/finishes.mjs';
import {bindMovingStep,bindMovingFloor,bindCarryGrid,CartonPosition,Cell,Grid,Pick,
  Handle,Lens,Orbit,Overview,RobotPart,Viewport} from '../viewer/generated/moving-materials.mjs';
import {count,grid,variation,title} from '../viewer/worlds/moving-company/variations.mjs';
import {shell} from '../viewer/worlds/moving-company/shell.mjs';
import * as T from '../viewer/vendor/three.module.mjs';

const course=await movingCompany();

test('saved lane ids keep the flight, handedness, finish and payload used in training',()=>{
  const summary=id=>{
    const lane=variation(course,id);
    return [title(lane),lane.mass,lane.width,lane.run,lane.n,lane.rise,lane.finish,lane.yaw];
  };
  assert.deepEqual(summary(2),['Three turns left',2,1.3,.31,12,.14,3,Math.PI/2]);
  assert.deepEqual(summary(6),['Switchback right',2,1.8,.31,10,.17,1,-Math.PI]);
  assert.deepEqual(summary(26),['Three turns right',1.5,1.6,.31,11,.16,7,-Math.PI/2]);
  assert.deepEqual(summary(4095),['Quarter turn right',5.5,1.6,.36,6,.16,2,-Math.PI/2]);
});

test('4096 variations fit their cells with a continuous rise and the carton inside the landing',()=>{
  const variants=new Set(), finishes=new Set(), routes=new Set();
  for(let id=0;id<4096;id++) {
    const lane=variation(course,id);
    const {path,solids,bounds,landing,cartonSize,pickup}=lane;
    assert.ok(bounds[2]-bounds[0]<11 && bounds[3]-bounds[1]<10);
    assert.equal(solids.length,lane.n+lane.turns+1);
    for(const [i,[x,y,h,a,b,c]] of solids.entries()) {
      assert.equal(h,c);
      assert.ok(Math.abs(path[i].top-2*h)<1e-8);
      assert.ok(Math.abs(path[i].top-(path[i-1]?.top??0)-(path[i].isPad?0:lane.rise))<1e-8);
      for(const [u,v,,p,q] of solids.slice(0,i))
        assert.ok(Math.abs(x-u)>=a+p-1e-8 || Math.abs(y-v)>=b+q-1e-8);
      const t=tread({blue:true},lane,i);
      const {dx,dy}=path[i];
      assert.deepEqual([t.width,t.height,t.depth,t.top],[2*a,2*c,2*b,path[i].top]);
      assert.equal(t.halfAcross,dx?b:a);
      assert.ok(Math.abs((t.startAt+t.endAt)/2-(x*dx+y*dy))<1e-8);
      assert.ok(Math.abs(t.endAt-t.startAt-2*(dx?a:b))<1e-8);
      assert.deepEqual(t.finishRow,[t.finish,dx,dy,c]);
      finishes.add(t.finish);
      assert.equal(tread({blue:false},lane,i).finish,0);
    }
    const [width,depth,height]=cartonSize;
    const parcel=CartonPosition({width,depth,height,heading:lane.yaw,handhold:lane.handhold[2],
      landingHalfHeight:landing[2]});
    const handle=Handle({pickupE:pickup[0],pickupN:pickup[1],heading:lane.yaw,slot:parcel.slot});
    assert.equal(handle.y,2*landing[2]+height-lane.handhold[2]);
    assert.deepEqual([handle.x,handle.z,handle.yaw],[pickup[0],-pickup[1],lane.yaw]);
    const [west,south,east,north]=bounds;
    const cell=Cell({...grid,id,west,south,east,north,approachE:lane.approach[0]});
    for(const [x,z] of [[cell.cx,cell.cz],[cell.robotX,cell.z],[cell.x+pickup[0],cell.z-pickup[1]]])
      assert.equal(Pick({...grid,count,x,z}).id,id);
    for(let j=0;j<2;j++) {
      const span=cartonSize[path.at(-1).dx?j:1-j];
      assert.equal(j?parcel.halfNorth:parcel.halfEast,span/2);
      assert.ok(Math.abs(landing[j]-pickup[j])+span/2<landing[j+3]);
    }
    variants.add(lane.kind);
    routes.add(Math.abs(lane.route));
  }
  assert.deepEqual([variants.size,finishes.size,routes.size],[6,4,5]);
});

test('training cell picking excludes margins and incomplete rows',()=>{
  const partial=Grid({count:65});
  const pick=(x,z)=>Pick({...partial,x,z,count:65}).id;
  assert.equal(pick(-partial.width/2,-partial.depth/2),0);
  assert.equal(pick(-partial.width/2,0),64);
  assert.equal(pick(-partial.width/2-.001,0),-1);
  assert.equal(pick(partial.width/2,-1),-1);
  assert.equal(pick(0,0),-1);
});

test('studio camera presets, replay framing and fleet gestures respect their own limits',()=>{
  const input={west:-2,south:-1,east:2,north:2};
  assert.equal(Overview({...input,turns:0}).distance,9.3);
  assert.equal(Overview({...input,turns:1}).distance,7.6);
  assert.equal(Lens({aspect:.825,pitch:0,distance:4,batch:0}).radius,8);
  const area={width:1200,height:800,pixelRatio:3,batch:0,inset:1,header:50,footer:720};
  assert.deepEqual(Viewport(area),{ratio:2,aspect:1.5,offset:15});
  assert.equal(Viewport({...area,inset:0}).offset,0);
  const drag={distance:20,yaw:0,pitch:.7,dx:20,dy:2000,pan:0,batch:0,wheel:10000,viewportHeight:800,hitRange:2};
  assert.deepEqual([Orbit(drag).nextPitch,Orbit(drag).nextDistance],[1.54,22]);
  const pan=Orbit({...drag,batch:1,pan:1,dy:-40,wheel:-10000});
  assert.deepEqual([pan.shiftX,pan.shiftZ,pan.nextYaw,pan.nextPitch,pan.nextDistance],[-.5,1,0,.7,1.25]);
  assert.equal(pan.focus,1-1.25/20);
  assert.equal(Orbit({...drag,batch:1,hitRange:50}).focus,0);
});

test('robot inspection keeps optional accessories and the shadow layer independent',()=>{
  const part=(level,accessories=0)=>RobotPart({level,optional:1,accessories});
  assert.equal(part(0).visible,0);
  assert.equal(part(0,1).visible,1);
  assert.equal(part(1,1).layer,1);
  assert.equal(part(1,1).shadow,1);
  assert.equal(part(2,1).visible,0);
});

test('both wall layers are cut through around every handhold, including batch meshes',()=>{
  const material=new T.MeshBasicMaterial({side:T.DoubleSide});
  for(const size of course.cartonSizes)for(const detail of [true,false]) {
    const [x,y,z]=size;
    const geom=shell(size,course.handhold,detail);
    const model=new T.Mesh(geom,material);
    model.scale.set(x,z,y);
    model.updateMatrixWorld();
    for(const side of [-1,1]) {
      const [width,height,below,t]=course.handhold;
      const hits=(dx,dy)=>new T.Raycaster(new T.Vector3(dx,z/2-below+dy,side*y),
        new T.Vector3(0,0,-side)).intersectObject(model);
      assert.equal(hits(0,0).length,0);
      assert.equal(hits(width/2-.004,0).length,0);
      for(const [dx,dy] of [[width/2+.003,0],[0,height/2+.002],[0,-height/2-.002]]) {
        const walls=hits(dx,dy).map(hit=>hit.distance);
        assert.ok(walls.some(d=>Math.abs(d-y/2)<1e-5));
        assert.ok(walls.some(d=>Math.abs(d-y/2-t)<1e-5));
      }
    }
    geom.dispose();
  }
  material.dispose();
});

test('smooth normals stay connected across a triangulation and split across a right angle',()=>{
  const src=[0,0,0,1,0,0,0,1,0,1,1,0,0,0,1];
  const {vertices,normals,indices}=creaseNormals(src,[0,1,2,1,3,2,1,0,4],Math.PI/4);
  assert.equal(vertices.length,7);
  assert.equal(indices[1],indices[3]);
  assert.notEqual(indices[1],indices[6]);
  assert.deepEqual(normals.slice(0,3),[0,0,1]);
});

test('a detail crossover gives complementary coverage',()=>{
  const weights=[130,150,200,250,270].map(px=>nearWeight(px,200,100));
  assert.deepEqual(weights,[0,0,.5,1,1]);
});

test('lift replay uses the measured contact frames and rejects incomplete recordings',async()=>{
  const trace=await readFile(new URL('../viewer/worlds/moving-company/lift.csv',import.meta.url),'utf8');
  const rows=liftSamples(trace);
  assert.equal(rows.length,201);
  assert.equal(rows[0][1],0);
  assert.equal(Math.abs(rows[0][2]),0);
  const last=rows.at(-1);
  assert.ok(Math.abs(last[1]-.105912)<1e-5);
  assert.ok(Math.abs(last[2]-course.cartonMass*9.80665)<.001);
  for(let j=3;j<27;j+=3){
    assert.ok(Math.abs(last[j+2]-rows[0][j+2]-.12)<1e-6);
    assert.equal(Math.sign(last[j+1]),j<15?-1:1);
  }
  assert.throws(()=>liftSamples(trace.slice(0,trace.indexOf('\n0.1,'))),/Incomplete/);
  assert.throws(()=>liftSamples(trace.replace('"height"','"bad"')),/Missing/);
  assert.throws(()=>liftSamples(trace.replace('\n0,','\nNaN,')),/Invalid/);
});

test('studio finishes compose with stock headers and preserve the selected texture bindings',()=>{
  const stock={enamel:new T.Texture(),kraft:new T.Texture(),print:new T.Texture()};
  const compile=(material,model='standard')=>{
    const {vertexShader,fragmentShader}=T.ShaderLib[model];
    const shader={uniforms:{},vertexShader,fragmentShader};
    material.onBeforeCompile(shader);
    for(const stage of [shader.vertexShader,shader.fragmentShader]){
      assert.match(stage,/^\s*#define STANDARD/m);
    }
    return shader;
  };
  const carton=compile(board(stock),'physical');
  assert.equal(carton.uniforms.printMap.value,stock.print);
  assert.match(carton.fragmentShader,/studioInk\(/);
  const robot=new T.MeshStandardMaterial();
  robotFinish(robot,stock.enamel);
  assert.equal(compile(robot).uniforms.enamel.value,stock.enamel);
  const stairs=new T.MeshStandardMaterial();
  stairs.onBeforeCompile=shader=>bindMovingStep(shader,{});
  const painted=compile(coat(stairs,stock,[1,1,0,.2]));
  assert.deepEqual(painted.uniforms.finishRow.value.toArray(),[1,1,0,.2]);
  assert.match(painted.fragmentShader,/studioStepShade\(/);
  assert.match(painted.fragmentShader,/studioPaint\(/);
  const batch=compile(coat(new T.MeshStandardMaterial(),stock));
  assert.match(batch.vertexShader,/attribute vec4 finishRow/);
  for(const bind of [bindCarryGrid,bindMovingFloor]){
    const floor=new T.MeshStandardMaterial();
    floor.onBeforeCompile=shader=>bind(shader,{reflection:{value:stock.enamel}});
    assert.equal(compile(floor).uniforms.reflection.value,stock.enamel);
  }
});
