import assert from 'node:assert/strict';
import {test} from 'node:test';
import {
  InspectionArrow, InspectionMarker, InspectionHit, InspectionPoint, InspectionStrip, InspectionTip,
  InspectionWake, OverlayDensity,
} from '../viewer/gui-charts.mjs';
import {inspectionLayer, inspectionSets,inspectionCaption, inspectionOptions, pickPart, waterLayers} from '../viewer/scene-inspection.mjs';
import {Group,PerspectiveCamera} from '../viewer/frames.mjs';
import {inspectionMode} from '../viewer/session-controls.mjs';
import widgets, {inspectionLayers} from '../viewer/gui-actions.mjs';

const base={knots:2, strips:2, layout:'vectors', color:0xff0000, alternate:0x00ff00};
const set={...base, names:'Port,Starboard', caption:'Load', readings:'system.strength', displayUnit:'N', layer:'showLoads'};
const hulls={...base, layer:'pontoons', caption:'Hull', names:'Port water,Starboard water', layout:'strips', knots:12};

test('body probes and world collision shapes can be inspected independently', t=>{
  const strokes=[];
  const ink={setTransform(){},clearRect(){},beginPath(){},moveTo(){},lineTo(){},arc(){},fill(){},
    stroke(){strokes.push(this.strokeStyle);}};
  const overlay={dataset:{},setAttribute(){},getContext:()=>ink,remove(){}};
  const canvas={clientWidth:600,clientHeight:600,after(){},addEventListener(){}};
  const life=new AbortController();
  globalThis.document={createElement:()=>overlay};
  globalThis.devicePixelRatio=1;
  t.after(()=>{life.abort();delete globalThis.document;delete globalThis.devicePixelRatio;});
  const view=inspectionLayer(canvas,new Group(),()=>{},life.signal,1);
  const camera=new PerspectiveCamera(55,1,.05,100);
  camera.position.z=4;
  const route={...set,layer:'collisionShapes',knots:3,strips:1,names:'Skid',displayUnit:'mm'};
  const sample=view.bind([route],life.signal);
  const points=new Float32Array([0,0,0, 0,0,-.01, 0,0,-.01, 0]);
  sample(points,new Float64Array([0,0,0,.8,.5,.5,1.3]));
  view.configure(new Set(['collisionShapes']),'auto');
  view.draw(camera,{}, {});
  assert.equal(strokes.length,0);
  view.configure(new Set(['physics','collisionShapes']),'auto');
  view.draw(camera,{}, {});
  assert.equal(overlay.dataset.probes,'1');
  assert.equal(overlay.dataset.collisionBoxes,undefined);
  assert.equal(strokes.filter(color=>color==='#ff8f32').length,3);
  const rows=new Float64Array([0,0,0,.8,.5,.5,1.3,1,0,0,.5,.5,.5,0,1000,0,0,1,1,1,0]);
  view.configure(new Set(['physics','worldCollisionShapes']),'auto');
  view.draw(camera,{}, {},rows);
  assert.equal(overlay.dataset.probes,undefined);
  assert.equal(overlay.dataset.collisionBoxes,'1');
  assert.equal(overlay.dataset.nearbyBoxes,'1');
  assert.equal(strokes.filter(color=>color==='#ffdc69').length,12);
  assert.equal(strokes.filter(color=>color==='#64dcef99').length,12);
  view.configure(new Set(['physics','worldCollisionShapes','collisionShapes']),'auto');
  view.draw(camera,{}, {},new Float64Array());
  assert.equal(overlay.dataset.nearbyBoxes,'0');
  assert.equal(overlay.dataset.probes,'1');
  sample(points);
  view.draw(camera,{}, {});
  assert.equal(overlay.dataset.collisionBoxes,'0');
  view.configure(new Set(['physics']),'auto');
  view.draw(camera,{}, {});
  assert.equal(overlay.dataset.probes,undefined);
  assert.equal(overlay.dataset.collisionBoxes,undefined);
});

test('the Modelica path controls reveal measured layers and preserve hidden offsets',()=>{
  assert.deepEqual(inspectionLayers.get('pontoons'),{toggle:'waterGrid',sampleMode:'pontoons'});
  assert.throws(()=>inspectionSets([{...base,layer:'unavailable'}]),/Unknown inspection layer unavailable/);
  const [s]=inspectionSets([base,set]);
  assert.equal(s.route.toggle,'showLoads');
  assert.equal(s.offset,12);
  for(const [layer,{toggle,sampleMode}] of inspectionLayers) {
    assert.equal(widgets[toggle].role,'toggle');
    assert.equal(widgets[toggle].section,'diagnostics');
    if(sampleMode) assert.ok(widgets.waveLayer.choices.some(c=>
      c.value===sampleMode && c.samples && c.requiresLayer===layer));
  }
});

test('selecting a hull station opens both overlays without replacing a view that includes samples',()=>{
  const hull = inspectionLayers.get('pontoons');
  const active = new Set();
  const read = (mode,selecting=false) => inspectionMode(hull,active,waterLayers(mode,[hulls]).pontoons,selecting);
  assert.deepEqual(read('surface',true),{physicsOn:1,layerOn:1,requestSamples:1,visible:1});
  for (const mode of ['auto','pontoons','all']) {
    assert.equal(read(mode,true).requestSamples,0);
    assert.equal(read(mode).visible,0);
  }
  active.add('waterGrid');
  assert.equal(read('auto').visible,0);
  active.add('physics');
  assert.equal(read('auto').visible,1);
  assert.equal(read('surface').visible,0);
  active.delete('waterGrid');
  assert.equal(read('all').visible,0);
  active.add('showLoads');
  assert.equal(inspectionMode(inspectionLayers.get('showLoads'),active,false).visible,1);
});

test('sampled inspection fields stay aligned past hidden lines and measurements',()=>{
  const points=new Float32Array(3*2*2+3*2*2+2+2*12*3);
  const sets=inspectionSets([base,set,hulls]);
  assert.equal(sets.length,2);
  assert.deepEqual(sets.map(s=>s.offset),[12,26]);
  points.set([2.75,-4.5],24);
  assert.equal(inspectionCaption(sets[0],points,0,0),'Port  2.8 N');
  assert.equal(inspectionCaption(sets[0],points,1,0),'Starboard  -4.5 N');
  assert.equal(inspectionCaption(sets[1],points,1,11),'Starboard water · 12');
});

test('automatic water inspection uses the available station data and keeps wind and swell independent',()=>{
  assert.equal(widgets.waveLayer.choices.find(c=>c.value==='pontoons').requiresLayer,'pontoons');
  assert.equal(widgets.waveLayer.choices.find(c=>c.value==='near').requiresLayer,'near');
  assert.equal(widgets.waveLayer.choices.find(c=>c.value==='contours').requiresLayer,'near');
  assert.deepEqual(waterLayers('contours',[]), {grid:['surface'],pontoons:false});
  assert.deepEqual(waterLayers('contours',[hulls],true), {grid:['contours'],pontoons:false});
  assert.deepEqual(waterLayers('near',[]), {grid:['surface'],pontoons:false});
  assert.deepEqual(waterLayers('near',[hulls],true), {grid:['near'],pontoons:false});
  assert.deepEqual(waterLayers('all',[hulls],true), {grid:['wind','swell','near'],pontoons:true});
  assert.deepEqual(waterLayers('auto',[hulls]),{grid:[],pontoons:true});
  assert.deepEqual(waterLayers('all',[hulls]),{grid:['wind','swell'],pontoons:true});
  for(const mode of ['auto','pontoons']) assert.deepEqual(waterLayers(mode,[]),{grid:['surface'],pontoons:false});
  for(const mode of ['surface','wind','swell']) assert.deepEqual(waterLayers(mode,[hulls]),{grid:[mode],pontoons:false});
});

test('inspection choices identify measured arrows and individual stations without live values',()=>{
  const groups=inspectionOptions(inspectionSets([base,set,hulls]));
  assert.equal(widgets.inspectPart.choiceSource,'inspection');
  assert.equal(widgets.inspectPart.initialValue,widgets.inspectPart.choices[0].value);
  assert.equal(groups.length,2);
  assert.deepEqual(groups[0].entries,[{id:'Load/0',name:'Port'},{id:'Load/2',name:'Starboard'}]);
  assert.equal(groups[1].layer,'pontoons');
  assert.equal(groups[1].entries.length,24);
  assert.deepEqual(groups[1].entries.at(-1),{id:'Hull/23',name:'Starboard water · 12'});
});

test('selecting a shared joint cycles the coincident parts and clears on the next tap',()=>{
  const markers=[{id:'bolt',x:12,y:19},{id:'ring',x:13,y:20},{id:'boom',x:23,y:19}];
  assert.equal(pickPart(markers,12,19),'bolt');
  assert.equal(pickPart(markers,12,19,'bolt'),'ring');
  assert.equal(pickPart(markers,12,19,'ring'),undefined);
  assert.equal(pickPart(markers,25,19,'ring'),'boom');
  assert.equal(pickPart(markers,44,19,'boom'),undefined);
});

test('shared inspection projections size arrows, markers and clicks in screen pixels',()=>{
  assert.equal(InspectionArrow({dx:0,dy:0}).visible,0);
  assert.equal(InspectionArrow({dx:2,dy:0}).visible,0);
  const head=InspectionArrow({dx:100,dy:0});
  assert.equal(head.visible,1);
  assert.equal(head.leftX,-11);
  assert.ok(Math.abs(head.leftY+5.28)<1e-9 && Math.abs(head.rightY-5.28)<1e-9);
  assert.equal(InspectionHit({dx:3,dy:4,best:-1}).tap,1);
  assert.equal(InspectionHit({dx:0,dy:6,best:-1}).tap,0);
  const style=InspectionMarker({row:1,grid:0,selected:0,hovered:0});
  assert.equal(style.radius,2.35);
  assert.equal(style.stripe,1);
  assert.equal(InspectionMarker({row:1,grid:1,selected:0,hovered:1}).radius,5);
});

test('the nearest inspection point need not be the first in the overlap',()=>{
  const marks=[3,0,0,4,14].map((x,id)=>({id,x,y:0}));
  assert.equal(pickPart(marks,0,0),1);
  assert.equal(pickPart(marks,0,0,1),0);
  assert.equal(pickPart(marks,0,0,0),2);
  assert.equal(pickPart(marks,0,0,2),undefined);
  assert.equal(pickPart(marks,0,0,3),1);
  assert.equal(pickPart(marks.slice(-1),0,0),undefined);
});

test('offscreen endpoints still draw crossing lines but only onscreen points are selectable',()=>{
  const point=(u,v,depth)=>InspectionPoint({u,v,depth,width:800,height:300});
  assert.deepEqual(point(-1,1,-1),{x:0,y:0,visible:1,pickable:1});
  assert.deepEqual(point(1,-1,1),{x:800,y:300,visible:1,pickable:1});
  assert.deepEqual(point(1.5,0,0),{x:1000,y:150,visible:1,pickable:0});
  assert.deepEqual(point(0,0,-1.1),{x:400,y:150,visible:0,pickable:0});
  assert.equal(point(0,0,1.1).visible,0);
  assert.deepEqual(OverlayDensity({inspection:1,width:301,height:201,density:4}),
    {ratio:2,columns:602,rows:402});
});

test('the marker sequence and menu agree past gated paths, measured vectors and sail grids',()=>{
  const hidden={...base,readings:'load',anchorGate:'anchored'};
  const grid={...base,strips:3,knots:4,caption:'Main',layout:'grid',layer:'sailPanels'};
  const paths=inspectionSets([hidden,{...set,knots:3},grid]);
  assert.deepEqual(paths.map(s=>s.offset),[15,35]);
  const [vectors,sail]=paths;
  assert.deepEqual(vectors.entries.map(p=>p.index),[0,3]);
  assert.deepEqual(vectors.lines.map(l=>[l.last,l.arrow,l.stripe]),[[2,1,0],[5,1,1]]);
  assert.equal(sail.cells,6);
  assert.deepEqual(sail.lines.map(l=>[l.stroke,l.stripe]),[[1.65,0],[2.1,1],[1.65,0]]);
  const menu=inspectionOptions(paths);
  assert.deepEqual(menu[1].entries.at(-1),{id:'Main/11',name:'Main 3 · 4'});
  assert.deepEqual(menu.map(g=>g.entries.map(e=>e.id)),paths.map(s=>s.entries.map(e=>e.id)));
  const water=InspectionStrip({row:1,rows:3,knots:4,grid:1,vectors:0,water:1});
  assert.deepEqual([water.edge,water.stroke,water.stripe],[1,1,0]);
  assert.equal(InspectionStrip({row:0,rows:1,knots:1,grid:0,vectors:1,water:0}).arrow,0);
});

test('vector tips use native offsets and signed wake midpoints appear only on source lines',()=>{
  const segment={ax:25,ay:12,bx:125,by:12};
  const head=InspectionTip(segment);
  const delta=InspectionArrow({dx:100,dy:0});
  assert.deepEqual([head.leftX,head.leftY,head.rightX,head.rightY],
    [125+delta.leftX,12+delta.leftY,125+delta.rightX,12+delta.rightY]);
  assert.deepEqual(InspectionWake({...segment,value:1,contours:0}),
    {x:75,y:12,radius:2.3,stroke:2,positive:1});
  assert.deepEqual(InspectionWake({...segment,value:-1,contours:1}),
    {x:75,y:12,radius:0,stroke:1.6,positive:0});
  assert.equal(InspectionWake({...segment,value:0,contours:0}).positive,0);
});
