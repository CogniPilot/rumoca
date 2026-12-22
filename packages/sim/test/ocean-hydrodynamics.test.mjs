import assert from 'node:assert/strict';
import test from 'node:test';
import * as T from '../viewer/vendor/three.module.mjs';
import {keepFallsAboveTrampoline, settleMainFalls} from '../viewer/board/trampoline.mjs';
import {forEachSection} from '../viewer/hull-sections.mjs';
import {pierSolids, pierPosts, pierHeight, landingMotion} from '../viewer/ocean-pier.mjs';
import {bowSheet} from '../viewer/bow-sheet.mjs';
import {compartmentWater} from '../viewer/compartment-water.mjs';
import {displacementFlow, planingSpray, pontoonSpray} from '../viewer/planing-spray.mjs';
import {seaCode, significantHeight} from '../viewer/sea-state.mjs';

test('slack falls clear the deck and rails with continuous curvature and pinned ends', () => {
  const points=new Float64Array(75);
  for(let i=0;i<25;i++){
    const u=i/24;
    points.set([-1.4+u,1.3*u,.55+.38*u-1.68*u*(1-u)],3*i);
  }
  const original=points.slice();
  keepFallsAboveTrampoline(points,25,.005,true);
  assert.deepEqual(points.slice(0,3),original.slice(0,3));
  assert.deepEqual(points.slice(-3),original.slice(-3));
  assert.ok(points[38]>original[38]);
  const curvature=points[2]-2*points[5]+points[8];
  for(let i=5;i<74;i+=3){
    assert.ok(Math.abs(points[i-3]-2*points[i]+points[i+3]-curvature)<1e-12);
    if(points[i-1]<.99)assert.ok(points[i]>=.43-1e-12);
    if(points[i-1]>=.977&&points[i-1]<=1.075)assert.ok(points[i]>=.451-1e-12);
  }
});

test('a fully eased fall can bend over the side rail without a suspended hump', () => {
  const points=new Float64Array(75);
  for(let i=0;i<25;i++){
    const u=i/24;
    points.set([-.8,1.5*u,.55-.6*u+u*u],3*i);
  }
  points[38]=.62;
  const original=points.slice();
  settleMainFalls(points,25,.005);
  assert.deepEqual(points.slice(0,3),original.slice(0,3));
  assert.deepEqual(points.slice(-3),original.slice(-3));
  assert.ok(points[38]<.51);
  for(let i=0;i<=16;i++)assert.ok(points[i*3+2]>=.43-1e-9);
  for(const y of [.977,1.075]){
    const i=Math.floor(y*16),f=y*16-i;
    assert.ok(points[3*i+2]*(1-f)+points[3*i+5]*f>=.451-1e-9);
  }
  assert.deepEqual(points.slice(-12),original.slice(-12));
});

test('sea state excludes mean water level and adds independent swell variance', () => {
  assert.equal(significantHeight([3,3],0),0);
  assert.equal(significantHeight([2,4],2),4*Math.sqrt(3));
  assert.equal(seaCode(significantHeight([0,0],1.7)),6);
  [0,.1,.5,1.25,2.5,4,6,9,14].forEach((limit,i)=>{
    assert.equal(seaCode(limit),i);
    assert.equal(seaCode(limit+.0001),i+1);
  });
  assert.equal(seaCode(NaN),undefined);
});

test('the fixed landing and eight piles agree with the sampled seabed', () => {
  const ground=(x,y)=>-x/y,posts=pierPosts(ground),solids=pierSolids(ground);
  assert.equal(posts.length,8);
  assert.equal(solids.length,9);
  posts.forEach(([x,y,z,,,h],i)=>{
    assert.ok(Math.abs(z-h-ground(x,y)+.35)<1e-10);
    assert.equal(solids[i+1][2],z+h);
  });
});

test('the hinged gangway follows the heave output and slides on the pontoon', () => {
  const update=landingMotion();
  for(const deck of [-1.35,.54,1.6,3.32]){
    const level=update(1,[deck,0]);
    const toe=25.46-Math.sqrt(6.45**2-(level-.84)**2);
    assert.ok(toe>17.6&&toe<19.7);
    const slope=[0,0];
    assert.ok(Math.abs(pierHeight(toe,level)-deck)<1e-9);
    assert.equal(pierHeight(25.46,level),.84);
    assert.ok(Math.abs(pierHeight((25.46+toe)/2,level,slope)-(deck+.84)/2)<1e-9);
    assert.ok(Math.abs(slope[1]-(.84-deck)/(25.46-toe))<1e-9);
  }
  const preview=landingMotion();
  assert.equal(preview(0,null,()=>0),.54);
  let z;
  for(let i=1;i<=120;i++)z=preview(i/60,null,()=>1);
  assert.ok(Math.abs(z-1.54)<.01);
});

test('hull diagnostics close each section and keep the pontoons separate', () => {
  for(const [count,ring] of [[12,8],[6,7]]){
    const vertices=Float32Array.from({length:count*ring*3},(_,i)=>i);
    let sections=0,edges=0;
    forEachSection({vertices,ring},()=>{},(x,y,z,next)=>{
      assert.equal(next,3*(sections*ring+(edges+1)%ring));
      edges++;
    },()=>sections++);
    assert.equal(sections,count);
    assert.equal(edges,count*ring);
  }
  const wet=[];
  forEachSection({stations:[0,1,0,.1,.2,.3],fractions:[0,.5,.9,1],separation:1,volume:[.02,.05]},
    v=>wet.push(v),()=>{},()=>{});
  assert.deepEqual(wet,[.02,.05]);
});

test('steady flux and the entry rate use separate samples on each hull', () => {
  const strips=new Float64Array(36),sources=new Float64Array(84),read=displacementFlow();
  strips[11]=.03;sources[26]=.18;
  assert.deepEqual(read(0,strips,sources)[0],{volume:.03,rate:0,advected:.18});
  strips[29]=.02;
  assert.equal(read(0,strips,sources)[1].volume,0);
  assert.ok(Math.abs(read(.1,strips,sources)[1].rate-.2)<1e-10);
  strips[29]=0;
  assert.equal(read(2,strips,sources)[1].rate,0);
});

// A sampled asymmetric profile. The renderer only interpolates the
// distances, widths, heights and lip deflections supplied by the FMU.
const sheets=new Float64Array(4*25*4);
for(let j=0;j<4;j++)for(let i=0;i<25;i++){
  sheets.set([i/6,.45+i/20,.16+.055*j,1],100*j+4*i);
}

test('only the immersed pontoon throws spray and stopping clears it', () => {
  const strips=new Float64Array(36),sources=new Float64Array(84),drops=[];
  const spray=pontoonSpray(T,new T.Scene(),()=>0,()=>({
    emit(...args){drops.push(args);},clear(){drops.length=0;},dispose(){},draw(){}
  }));
  const jets=[1,-1].flatMap(y=>[1,-1].flatMap(s=>[2,y+s*.15,2,s*2,2,.05]));
  const sample=(t,u)=>spray.sample(t,new T.Vector4(0,0,0,u),[u,0],jets,t,strips,sources,sheets,3);
  const [port,starboard]=spray.points.children;
  sample(0,8);
  assert.ok(!port.visible&&!starboard.visible);
  strips[11]=.05;sources[26]=.2;
  sample(.05,8);
  assert.ok(port.visible&&!starboard.visible);
  assert.ok(drops.length>0&&drops.every(row=>row.every(Number.isFinite)&&row[1]>0));
  sample(.1,0);
  assert.ok(!port.visible&&!starboard.visible);
  assert.equal(drops.length,0);
  spray.dispose();
});

test('pontoon shoulders damp jet steps in hull axes and reset when lifted', t => {
  const spray=pontoonSpray(T,new T.Scene(),()=>0,()=>({emit(){},clear(){},dispose(){},draw(){}}));
  t.after(()=>spray.dispose());
  const strips=new Float64Array(36),sources=new Float64Array(84),jets=new Float64Array(24);
  strips[11]=.05;sources[26]=.2;
  jets.set([2,1.15,2,2,2,.05]);
  const sheet=spray.points.children[0],xyz=sheet.geometry.attributes.position;
  const sample=(time,boatX)=>{
    spray.sample(time,new T.Vector4(boatX,0,0,6),[6,0],jets,time,strips,sources,sheets,3);
    return xyz.getX(0)-boatX;
  };
  const start=sample(0,0);
  jets[0]-=.4;
  const after=sample(.04,.24);
  assert.ok(after<start&&after>start-.12);
  const later=sample(.08,.48);
  assert.ok(later<after&&later>start-.22);
  jets[4]=0;
  sample(.12,.72);
  assert.ok(sheet.visible);
  strips[11]=0;
  sample(.16,.96);
  assert.ok(!sheet.visible);
  strips[11]=.05;jets[4]=2;
  assert.ok(Math.abs(sample(.2,1.2)-(start-.4))<1e-5);
});

test('a lifted bow releases spray from the wet aft V and stops when clear of the water', () => {
  const drops=[],hull=new Float64Array(12*24),strips=new Float64Array(36);
  const spray=planingSpray(T,new T.Scene(),()=>0,()=>({
    emit(...args){drops.push(args);},clear(){drops.length=0;},dispose(){},draw(){}
  }));
  for(let i=0;i<12;i++){
    const x=i-4,k=24*i;
    hull[k+4]=1.5;
    hull.set([x,1.25,.14,x,0,i<4?-.25:.1,x,-1.25,.14],k+9);
  }
  const sample=(t,z)=>spray.sample(t,[0,0,z,0,0,0],hull,16,null,t,strips,null,.8,sheets,3);
  sample(0,0);sample(.05,0);
  const sheet=spray.points.children[0];
  assert.ok(sheet.visible&&drops.length>0);
  assert.ok(drops.every(row=>row[0]<0&&row.every(Number.isFinite)));
  const inboard=drops.filter(row=>Math.abs(row[1])<.35);
  const chine=drops.filter(row=>Math.abs(row[1])>1.2);
  assert.ok(inboard.length&&chine.length);
  assert.ok(Math.max(...inboard.map(row=>row[6]))<Math.max(...chine.map(row=>row[6])));
  sample(.1,1);
  assert.equal(sheet.visible,false);
  spray.dispose();
});

test('a narrow bow sheet samples the water by width while keeping both feet on the slope', t => {
  const group = new T.Group();
  let calls = 0;
  const level = (x, y) => .1*x - .03*y;
  const sheet = bowSheet(T, group, (x, y) => { calls++; return level(x, y); });
  t.after(sheet.dispose);
  sheet.update(0, 3, 1, .6, .8, .2, sheets, .01, .05);
  const {position, uv} = group.children[0].geometry.attributes;
  assert.ok(calls > 0 && calls < position.count / 8);
  for (let i = 0; i < position.count / 2; i++) {
    if (uv.getY(i) !== 0 && uv.getY(i) !== 1) continue;
    assert.ok(Math.abs(position.getZ(i) - level(position.getX(i), position.getY(i)) + .008) < .00001);
  }
});

test('breaking sheets curl independently and meet the water on both edges', t => {
  const group = new T.Group();
  const sheet = bowSheet(T, group, () => .25);
  t.after(sheet.dispose);
  for (let side = 0; side < 2; side++) sheet.update(side, 0, 0, 1, 0, 17, sheets, 1, .05);
  const {position, uv} = group.children[0].geometry.attributes;
  let overhang = false, different = false;
  for (let i = 0; i < position.count / 2; i++) {
    const z = position.getZ(i);
    assert.ok(Number.isFinite(z));
    if (uv.getY(i) === 0 || uv.getY(i) === 1) {
      assert.ok(Math.abs(z - .25) < .01);
    } else {
      if (position.getY(i) < position.getY(i - 1)) overhang = true;
      if (Math.abs(z - position.getZ(i + position.count / 2)) > .02) different = true;
    }
  }
  assert.ok(overhang && different);
  // Only foam texture coordinates may drift while the model is steady.
  const first=position.array.slice();
  for(let side=0;side<2;side++)sheet.update(side,0,0,1,0,17,sheets,1,.10);
  assert.deepEqual(position.array,first);
});

test('planing contact starts on the wet V and aeration decays across quiet packets', t => {
  const hull=new Float64Array(12*24),strips=new Float64Array(36);
  const spray=planingSpray(T,new T.Scene(),()=>0,()=>({emit(){},clear(){},dispose(){},draw(){}}));
  t.after(()=>spray.dispose());
  hull[4]=1.5;
  hull.set([0,1.25,.30,0,0,-.10,0,-1.25,.30],9);
  const sample=(time,support,z=0)=>spray.sample(time,[0,0,z,0,0,0],hull,14,null,time,strips,null,support,sheets,3);
  sample(0,.85);
  const [port,starboard]=spray.contacts;
  assert.ok(port.y>.3&&port.y<.4&&starboard.y===-port.y);
  assert.ok(port.y+port.z>1.2);
  const power=port.w;
  sample(.1,0);
  assert.ok(port.w<power&&port.w>power*.7);
  for(let i=2;i<=20;i++)sample(i/10,0);
  assert.ok(port.w<power*.02);
  sample(2.1,1,1);
  assert.equal(port.w,0);
  assert.equal(starboard.w,0);
});

test('sloshing reflects from the walls, conserves water and recedes from the high side', () => {
  const water = compartmentWater(33,33,1.61,2.5);
  function sample(time,mean,force) {
    const d = water.update(time,mean,0,force);
    assert.ok(d.every(h => h >= 0));
    assert.ok(Math.abs(d.reduce((a,b) => a+b,0)/d.length - mean) < 1e-10);
    return d;
  }
  for(let i=0;i<=90;i++) {
    const d = sample(i/30,.18,i<30 ? 1.35 : 0);
    if(i===30)assert.ok(d.at(-17)-d[16] > .2);
    if(i===90)assert.ok(d[16]-d.at(-17) > .04);
  }
  for(let i=0;i<water.level.length;i++)water.level[i]=.01*(i%33-16);
  const shallow = sample(3.04,.01,0);
  assert.ok(shallow.some(h => h === 0));
  assert.ok(sample(3.08,0,0).every(h => h === 0));
});
