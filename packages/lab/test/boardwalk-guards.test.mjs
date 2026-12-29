import assert from 'node:assert/strict';
import test from 'node:test';
import {harborBed as bed} from '../viewer/harbor-sites.mjs';
import * as T from '../viewer/vendor/three.module.mjs';
import {guardMeshes} from '../viewer/boardwalk-guards.mjs';
import {surveyBoardwalk} from '../viewer/island-boardwalk.mjs';
import {attic,atticStairs,upstairs} from '../viewer/station-layout.mjs';
import {
  boardwalkSurfaceFromLayout,microduckEquipmentFrame,microduckHasFallSupport,
  microduckSurface,microduckTipped,taxiDeckHeight,
} from '../viewer/microduck-ground.mjs';
import {towelColumns,towelOrigin,towelPositions,towelRise,towelYaw} from '../viewer/boardwalk-towel.mjs';
import {pierSolids} from '../viewer/ocean-pier.mjs';
import {supportPlanes, walkingWind} from '../viewer/agibot-preview.mjs';
import {boardwalkGuards, boardwalkSolids, curbHeight, guardSampler, islandObstacleInput, islandObstacleSlots} from '../viewer/island-obstacles.mjs';
import {cocktailScale} from '../viewer/microduck-cocktail.mjs';

test('towel contacts use the visible triangle vertices and retain the deck slope', () => {
  const origin=towelOrigin({x:5,y:8});
  const i=3*(16*(towelColumns+1)+31);
  const [x,y,z]=towelPositions.slice(i,i+3),c=Math.cos(towelYaw),s=Math.sin(towelYaw);
  const east=origin.x+c*x-s*y,north=origin.y+s*x+c*y;
  const flat=[0,0],inclined=[.1,-.2];
  assert(Math.abs(towelRise(origin,east,north,flat)-z)<1e-10);
  assert(Math.abs(towelRise(origin,east,north,inclined)-z)<1e-10);
  assert(Math.abs(inclined[0]-flat[0]-.1)<1e-10);
  assert(Math.abs(inclined[1]-flat[1]+.2)<1e-10);
  assert.equal(towelRise(origin,east+1,north),0);
});

test('walk and roller handoff preserves heading, slope, yawed boxes and both capsule endpoints', () => {
  const previous={rig:[5,4,1,0,0,0,1],time:12};
  const rig=new Float64Array([2,1,.2,1,0,0,0,1,0,0,0,1]);
  const frame={rig,time:2};
  const registration=microduckEquipmentFrame(previous,frame,1);
  registration.place(frame);
  assert.deepEqual([...rig.slice(0,3)],[5,4,1.2]);
  assert.equal(frame.time,12);
  assert(Math.abs(rig[3])<1e-12&&Math.abs(rig[6]-1)<1e-12);
  const local=registration.obstacles([5,4,1,1,2,3,Math.PI/2, 5,4,1,4,5,2,.03]);
  [2,1,0,1,2,3,0, 2,1,0,3,2,1,.03].forEach((expected,i)=>assert(Math.abs(local[i]-expected)<1e-12));
  const slope=[.3,.2];
  const intercept=registration.localPlane(1,slope);
  assert(Math.abs(intercept+2*slope[0]+slope[1]-(5*.3+4*.2))<1e-12);
});

test('walk probes select timber, terrain under the deck and a finite turning taxi platform', () => {
  const sample=z=>microduckSurface({heightAt:()=>4},()=>2,{x:12,y:3},[1,2],4,1,2,z,[0,0]);
  assert.deepEqual(sample(-.02),{x:12,y:3,height:0,worldHeight:4,wood:true});
  assert.deepEqual(sample(-.1),{x:12,y:3,height:-2,worldHeight:2,wood:false});
  assert.equal(microduckTipped(.51,.02,true),true);
  assert.equal(microduckTipped(.51,.02,false),false);
  assert.equal(microduckHasFallSupport(.2,[0,.5]),false);
  assert.equal(microduckHasFallSupport(.2,[0,.51]),true);
  const deck=[2,3,1,Math.PI/2,.1,.2];
  assert.equal(taxiDeckHeight(deck,2.7,3),undefined);
  assert(Math.abs(taxiDeckHeight(deck,2,3.7)-1.14)<1e-12);
});

test('walking surfaces include shared edges and choose the last equidistant plank', () => {
  const layout={halfWidth:.5,deckHeight:1,
    centerline:JSON.stringify([[0,0,1],[2,0,1],[2,1,3],[0,1,3]])};
  const roof={x:5,y:5,width:2,length:4,height:6};
  const walk=boardwalkSurfaceFromLayout(layout,roof);
  assert.equal(walk.heightAt(1,.49),1);
  assert.equal(walk.heightAt(1,.5),3);
  assert.equal(walk.heightAt(1,-.5),1);
  assert.equal(walk.heightAt(1,-.5001),null);
  assert.equal(walk.heightAt(6,3),6);
  assert.equal(walk.heightAt(6.001,3),null);
});

test('the rendered loop and ramp planks meet at shared edges', () => {
  const shell = new T.Group();
  for (const name of ['Salt-weathered wood', 'Braided hemp']) {
    shell.add(new T.Mesh(new T.BoxGeometry(), new T.MeshStandardMaterial({name})));
  }
  const sections = [0, .15, .3].map(x => [[x, 0, 1], [x, 2, 1]]);
  const ramp = {patches: [{x0: 0, x1: .3, y0: 2, y1: 4,
    sw: 1, se: .9, nw: 1, ne: .9, alongX: true}]};
  const group = guardMeshes(T, shell, {boards: [], posts: [], ropes: [], ramp, sections});
  const planks = group.getObjectByName('Boardwalk and beach access');
  const bounds = new T.Box3().setFromBufferAttribute(planks.geometry.attributes.position);
  const points = Array.from({length: planks.count}, (_, index) => {
    const transform = new T.Matrix4();
    planks.getMatrixAt(index, transform);
    return bounds.clone().applyMatrix4(transform);
  });

  assert.ok(Math.abs(points[0].max.x - points[1].min.x) < 1e-7);
  assert.ok(Math.abs(points[3].max.x - points[4].min.x) < 1e-7);
  assert.ok(Math.abs(points[0].max.y - points[3].min.y) < 1e-7);
});

test('the bridge joins both toe boards with a clear opening between the posts', () => {
  const sections = Array.from({length: 32}, (_, i) => {
    const angle = Math.PI * i / 16;
    return [2, 3].map(r => [r * Math.sin(angle), -r * Math.cos(angle), 1]);
  });
  const spur = [-.425, .425, -4.5, -2.97];
  const roof = {x: 0, y: -5.25, width: 2, length: 1.5, height: 1};
  const {boards, posts, ropes} = boardwalkGuards({sections, deckHeight: 1}, spur, roof, () => 0);
  assert.ok(curbHeight < .1);
  for (const x of [-.425, .425]) {
    for (const y of [-4.5, -2.97]) {
      const joining = boards.filter(([u, v, , half]) => Math.abs(Math.hypot(x - u, y - v) - half) < .005);
      assert.equal(joining.length, 2);
      assert.equal(posts.filter(([u, v]) => Math.hypot(x - u, y - v) < .001).length, 1);
    }
  }
  assert.ok(ropes.some(([,,z]) => z >= 2));
  assert.ok(!ropes.some(([x, y, , u, v]) => Math.abs(x + u) < .8 && (y + v) / 2 < -2.5));
});

test('guard contacts rotate into the walking frame without changing measured pelvis height', () => {
  const guards = {boards: [], posts: [], ropes: [[1, 3, 5, 3, 3, 5, .018]]};
  const sample = supportPlanes([2, 2, 4], Math.PI / 2, () => 4, guards);
  const planes = JSON.parse(sample(new Float64Array(78), [.95, 0, 1], [.95, 0, 1]));
  assert.deepEqual(planes.slice(104, 108), [0, 0, 1, 0]);
  const [nx, ny, nz, d] = planes.slice(108);
  assert.ok(Math.abs(nx + 1) < 1e-8 && Math.hypot(ny, nz) < 1e-8);
  assert.ok(Math.abs(.95 * nx + d - .032) < 1e-8);
  const nearby = guardSampler(guards);
  assert.equal(nearby(2, 3, 4.01, .01, []), undefined);
});

test('the reference cocktail scales to one foot at the rim', () => {
  assert.equal(.164 * cocktailScale, .3048);
});

test('nearby guard contacts survive moving objects entering and leaving a cell', () => {
  const rope = [1, 2, .2, 1, 2.4, .2, .018];
  const sample = islandObstacleInput({caps: [rope]}, {x: 1, y: 2, z: 0});
  const point = {x: 1.1, y: 2.2, z: .2};
  const offset = 7 * islandObstacleSlots;
  const first = sample(point).slice(offset);
  assert.equal(first[6], .018);
  const mixed = sample(point, [1.1, 2.2, .2, 1.1, 2.2, .3, .05]);
  assert.ok(mixed.slice(offset).includes(.05));
  assert.deepEqual(sample(point).slice(offset), first);
  assert.equal(sample(point), undefined);
  assert.ok(sample({...point, x: 5}).every(value => value === 0));
});

test('the widened loop has open exits, level handrails and fits the flight contact inventory', () => {
  const ground = (x, y) => bed.surfaceHeight(x, y);
  const spur = [35.575, 36.425, 34.725, 36.2463];
  const layout = surveyBoardwalk({halfWidth: .66, deckHeight: 3.869, helipadSpurBounds: spur}, ground);
  const walk = boardwalkSurfaceFromLayout(layout);
  const guards = boardwalkGuards(walk, spur, null, ground);
  const {posts, boards} = guards;
  assert.equal(layout.halfWidth * 2, 2.64);
  const length = walk.centerline.reduce((sum, [x,y], i, path) => {
    const [a,b] = path.at(i-1);
    return sum + Math.hypot(a-x,b-y);
  }, 0);
  assert.ok(length > 64 && length < 68);
  assert.ok(walk.sections.flat().every(([x,y,z]) => z > ground(x,y)));
  assert.ok(Math.abs(posts[0][2] + posts[0][5] - layout.deckHeight - 1.11) < 1e-8);
  assert.ok(boardwalkSolids(layout, walk.sections, posts).length + pierSolids(ground).length <= 320);
  assert.equal(walk.ramp.exits.length, 4);
  for (const [left,right] of walk.ramp.exits) {
    const x = (left[0][0]+right[0][0])/2, y = (left[0][1]+right[0][1])/2;
    assert.ok(!boards.some(([u,v,,half]) => Math.hypot(u-x,v-y) < half+.35));
  }
  for (const [left,right] of walk.ramp.exits.slice(1)) {
    let prev = walk.deckHeight;
    for (let i = 1; i <= 100; i++) {
      const [x,y] = [0,1].map(k => (left[0][k]+right[0][k])/2 + (left[1][k]-left[0][k])*i/100);
      const z = walk.heightAt(x,y) ?? ground(x,y);
      assert.ok(prev-z >= -1e-8 && prev-z <= .16);
      prev = z;
      if (i === 100) assert.ok(Math.abs(z-ground(x,y)) < .16);
    }
  }
  const path = [[38.75,36.5], [38.75,35.5], [48.85,35.5], [48.85,31.15], [40.6,31.15]];
  let last = layout.deckHeight;
  for (let i = 1; i < path.length; i++) {
    for (let j = 0; j <= 240; j++) {
      const [x,y] = path[i].map((v,k) => path[i-1][k]+(v-path[i-1][k])*j/240);
      const z = walk.heightAt(x,y);
      assert.ok(z !== null && Math.abs(z-last) < .01);
      last = z;
    }
  }
  assert.ok(Math.abs(last-ground(...path.at(-1))) < .02);
  const {porch} = layout.station;
  const sample = guardSampler(guards);
  const normal = [0,0,0];
  for (let y = 37; y < porch.back-.35; y += .05) {
    assert.ok(Math.abs(walk.heightAt(39,y)-layout.deckHeight) < 1e-8);
    assert.equal(sample(39,y,layout.deckHeight+1,1,normal), undefined);
  }
  assert.equal(sample(39,porch.back,layout.deckHeight+1,1,normal),undefined);
  assert.equal(sample(34,42.75,layout.deckHeight+1,1,normal),undefined);
  assert.equal(guards.curbs.length,guards.timbers.length);
  for(const [i,[a,b]] of guards.timbers.entries()){
    const [x,y,z,u,v,w,radius]=guards.curbs[i];
    assert.deepEqual([x,y,u,v],[a[0],a[1],b[0],b[1]]);
    assert.equal(radius,curbHeight/2);
    assert.equal(z,a[2]+radius);
    assert.equal(w,b[2]+radius);
    assert.ok(Math.hypot(b[0]-a[0],b[1]-a[1])>.2);
    for(const [x,y] of [a,b])assert.ok(posts.some(([u,v])=>Math.abs(Math.max(Math.abs(x-u),Math.abs(y-v))-.05)<1e-6));
  }
  for(let x=27.7;x<44.4;x+=.31)for(let y=38.5;y<46.4;y+=.31)
    assert.ok(layout.station.footing<ground(x,y)-.45);
  for(let i=0;i<=16;i++){
    const h=i*2.74/16;
    assert.ok(Math.abs(walk.heightAt(41.5,porch.back+1+3.52*i/16,null,layout.deckHeight+h)-layout.deckHeight-h)<1e-6);
  }
  for(const [x,y] of [[37.5,39.75],[37.8,40.15],[38,40.55],[38,41]])
    assert.ok(ground(x,y)<layout.deckHeight-.06,'sand clears the house floor and entrance planks');
  const stairY=(porch.back+layout.station.north)/2;
  for(let i=0;i<=atticStairs.count;i++){
    const f=i/atticStairs.count,x=39+atticStairs.start+f*(atticStairs.end-atticStairs.start);
    const z=layout.deckHeight+upstairs+f*(attic-upstairs);
    assert.ok(Math.abs(walk.heightAt(x,stairY,null,z)-z)<1e-6);
    assert.equal(walk.heightAt(x,stairY,null,layout.deckHeight),layout.deckHeight);
  }
  assert.equal(walk.heightAt(39,stairY,null,layout.deckHeight+attic),layout.deckHeight+attic);
  for(let i=0;i<=60;i++){
    const a=.43+Math.PI*i/10,h=10.41*i/60;
    const z=walk.heightAt(30.8+Math.cos(a),42.75+Math.sin(a),null,layout.deckHeight+h);
    assert.ok(Math.abs(z-layout.deckHeight-h)<1e-6);
  }
  const gap = sample(40,porch.back-.1,layout.deckHeight+1,1,normal);
  assert.ok(Math.abs(gap-.1) < 1e-8);
  assert.ok(Math.hypot(normal[0],normal[1]+1,normal[2])<1e-8);
  let h = walk.heightAt(40,31.15);
  for (let y = 31.15; y > 19; y -= .05) {
    const z = walk.heightAt(40,y);
    assert.ok(z !== null && Math.abs(z-h) < .02);
    h = z;
  }
  assert.equal(h,.84);
});

test('the walking frame samples wind at the moving robot and rotates it into plant axes', () => {
  const wind = walkingWind([40,30,0], Math.PI/2, (x,y) => [x,y,0]);
  const [forward,left] = wind(1,2);
  assert.ok(Math.abs(forward-31) < 1e-8 && Math.abs(left+38) < 1e-8);
});
