// SPDX-License-Identifier: Apache-2.0
import assert from 'node:assert/strict';
import test from 'node:test';
import {departureFrame,cell,windowFor,districtFocus} from '../viewer/earth-grid.mjs';
import {groundTrack,streamTiles} from '../viewer/world-tile-streaming.mjs';
import {tileFlightDetail,tileFlightTravel} from '../viewer/generated/scene-projections.mjs';

const flush=()=>new Promise(resolve=>setImmediate(resolve));
const close=(a,b)=>assert.ok(Math.abs(a-b)<1e-8,a+' vs '+b);

test('each runway, grid triangle and collision box use the same launch frame',()=>{
  for(const heading of [0,45,92,198,298]){
    const origin={elevation:11,departures:[{runway:'09',east:-650,north:400,length:3000,heading}]};
    const f=departureFrame(origin,'09');
    const {x,z}=f.scene(0,-100);
    const angle=heading*Math.PI/180;
    close(x,-650+155*Math.sin(angle));
    close(z,-400-155*Math.cos(angle));
    const [east,north,up]=f.box([x,-z,24,5,3,5,0]);
    close(east,0);close(north,100);close(up,13);
    assert.deepEqual(f.point([x,-z,24,4,17,1,0.9,0.7]),[east,north,up,4,17,1,0.9,0.7]);
    const grid={west:-1000,south:-1000,side:2,step:1000,heights:[11,21,31,71]};
    for(const [a,b,h] of [[-800,-600,16],[-600,-800,14]]){
      const [x,y]=f.local(a,b);
      const [x0,y0,h0,dx,dy]=f.plane(grid,a,b).patch;
      close(h0+dx*(x-x0)+dy*(y-y0),h);
    }
  }
  assert.equal(cell(-1,0,4096).id,'-1,0');
  assert.throws(()=>departureFrame({elevation:0},'bad'));
});

test('jet prefetch extends beyond a district and stops expensive detail at low altitude',()=>{
  const track=groundTrack(tileFlightTravel);
  track(0,0,0);
  const ahead=track(125,0,.5);
  assert.ok(ahead.x-125>2048);
  assert.equal(tileFlightDetail(100,ahead.x-125).coarseOnly,1);
  assert.equal(tileFlightDetail(100,0).coarseOnly,0);
  assert.deepEqual(track(0,0,0),{x:0,z:0});
});

test('overlapping LODs have complementary coverage, release once and retire on window changes',async()=>{
  let now=0;
  const held=new Map(),released=[];
  const tiles=[cell(0,0,1000)];
  const layer=streamTiles(tiles,{load:async(_,level)=>level,mount:()=>{},now:()=>now,
    blend:(name,a,b)=>held.set(name,[a,b]),release:name=>released.push(name),
    near:150,far:1600,maxBytes:20,bytes:()=>10});
  layer.update(1500,0);await flush();
  now=1.3;layer.update(1500,0);
  layer.update(10,0);await flush();
  assert.equal(layer.residentBytes,20);
  now=1.9;layer.update(10,0);
  close(held.get('far')[0],.5);
  close(held.get('near')[1],.5);
  now=2.6;layer.update(10,0);
  assert.deepEqual(released,['far']);
  tiles.length=0;layer.update(10,0);
  layer.close();
  assert.deepEqual(released,['far','near']);
  assert.equal(layer.residentBytes,0);
});

test('bounded resident meshes across a long low-level route, then slow to a stop',async()=>{
  const span=1024, window=windowFor(span,6), track=groundTrack(tileFlightTravel);
  const length=Number(process.env.EARTH_ROUTE_KM??80)*1000;
  let seconds=0,peak=0,generated=0;
  const held=new Set();
  // Synthetic payloads with variable weight stress disposal independently
  // of the remote source and rendering hardware.
  const layer=streamTiles(window.tiles,{near:190,far:1880,concurrency:4,now:()=>seconds,
    load:async(tile,level)=>({id:++generated,size:level==='near'?12:1+Math.abs(tile.x%4)}),
    bytes:p=>p.size,maxBytes:72,blend:()=>{},
    mount:p=>held.add(p),release:p=>assert.ok(held.delete(p))});
  const steps=Math.ceil(length/125);
  for(let i=0;i<steps+15;i++){
    seconds=i*.5;
    const x=Math.min(i,steps)*125,z=-.15*x;
    window.move(x,z);
    const ahead=track(x,z,seconds);
    ahead.corridor=true;
    const {coarseOnly}=tileFlightDetail(100,Math.hypot(ahead.x-x,ahead.z-z));
    layer.update(x,z,x,z,ahead,{high:!!coarseOnly,visible:()=>true});
    await flush();
    if(i>6 && i<steps)assert.equal(layer.stats().near,0);
    peak=Math.max(held.size,peak);
    assert.ok(layer.residentBytes<=72);
    assert.ok(held.size<=72);
  }
  assert.ok(layer.stats().near>0);
  layer.close();
  assert.equal(held.size,0);
  assert.equal(layer.residentBytes,0);
  console.log({km:length/1000,generated,peak,remaining:held.size});
});

test('four adjacent bridge and rail pages fit while hovering at a grid corner',async()=>{
  const costs=[16,11,5,4].map(mib=>mib*1024*1024);
  const tiles=[cell(0,0,1024),cell(0,-1,1024),cell(-1,0,1024),cell(-1,-1,1024)];
  const {structureBytes,roadDetail}=tileFlightDetail(80,0);
  const held=new Set();
  const layer=streamTiles(tiles,{near:roadDetail,far:roadDetail*2,concurrency:2,
    maxBytes:structureBytes,bytes:tile=>costs[tiles.indexOf(tile)],load:async tile=>tile,
    mount:tile=>held.add(tile),release:tile=>held.delete(tile)});
  for(let i=0;i<8;i++){
    layer.update(0,0,0,0,undefined,{high:true,visible:()=>true});
    await flush();
  }
  assert.equal(held.size,4);
  assert.equal(layer.residentBytes,costs.reduce((sum,n)=>sum+n));
  assert.ok(layer.residentBytes<=structureBytes && Number.isFinite(structureBytes));
  layer.close();
  assert.equal(held.size,0);
});

test('hovering across a grid seam preserves building detail and independent layers',async()=>{
  const focus=districtFocus(128),tile=cell(0,0,1024);
  let detail, loads=0, streets=0;
  const city=streamTiles([tile],{near:190,far:2000,revision:()=>detail.id,
    load:async()=>++loads,mount(){},release(){}});
  const roads=streamTiles([tile],{near:460,far:2500,load:async()=>++streets,mount(){},release(){}});
  for(const x of [0,-.01,.2,-.1,63,65,63,74,81,63,60,68]){
    detail=focus(x,0);
    city.update(x,0);
    roads.update(x,0);
    await flush();
  }
  assert.equal(loads,2);
  assert.equal(streets,1);
  city.close();
  roads.close();
});
