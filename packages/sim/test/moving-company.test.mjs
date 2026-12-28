// SPDX-License-Identifier: Apache-2.0
import test from 'node:test';
import assert from 'node:assert/strict';
import {readFile} from 'node:fs/promises';
import {liftSamples} from '../viewer/worlds/moving-company/lift-replay.mjs';
import {movingCompany} from '../moving-company.mjs';
import {creaseNormals} from '../crease-normals.mjs';
import {nearWeight} from '../viewer/level-of-detail.mjs';
import {finishSpec} from '../viewer/worlds/moving-company/finishes.mjs';
import {variation} from '../viewer/worlds/moving-company/variations.mjs';
import {shell} from '../viewer/worlds/moving-company/shell.mjs';
import * as T from '../viewer/vendor/three.module.mjs';

const course=await movingCompany();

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
      finishes.add(finishSpec({blue:true},lane,i)[0]);
      assert.equal(finishSpec({blue:false},lane,i)[0],0);
    }
    for(let j=0;j<2;j++) {
      const span=cartonSize[path.at(-1).dx?j:1-j];
      assert.ok(Math.abs(landing[j]-pickup[j])+span/2<landing[j+3]);
    }
    variants.add(lane.kind);
    routes.add(Math.abs(lane.route));
  }
  assert.deepEqual([variants.size,finishes.size,routes.size],[6,4,5]);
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
