import {sceneKit as T} from './frames.mjs';
import {sharedTileLoader,release} from './worlds/city/districts.mjs';
import {mountGreenery} from './earth-greenery.mjs';
import {flightMap} from './flight-map.mjs';
import {roadActivity} from './road-activity.mjs';
import {districtRuntime} from './district-runtime.mjs';
import {tileBlend} from './surface-appearance.mjs';
import {tileFlightTravel,tileFlightDetail} from './generated/scene-projections.mjs';
import {groundTrack,streamTiles} from './world-tile-streaming.mjs';
import {cell,departureFrame,windowFor,districtFocus} from './earth-grid.mjs';

function address(kind,query){
  const url=new URL('./earth/'+kind,import.meta.url);
  url.search=new URLSearchParams(query);
  return url;
}
async function read(url,signal,format='json'){
  const response=await fetch(url,{signal});
  if(!response.ok)throw Error('Unable to load '+url.pathname+' ('+response.status+')');
  return response[format]();
}

export async function earthStream(params,signal){
  const airport=params.get('airport');
  const query=airport?{airport}:{lat:params.get('lat'),lon:params.get('lon')};
  const origin=await read(address('origin',query),signal);
  const frame=departureFrame(origin,params.get('runway'));
  const site={name:airport??'NeuralEarth',latitude:origin.latitude,longitude:origin.longitude,
    altitudeDatum:frame.base,timeZone:'UTC',cloudBase:1050,cloudTop:2300,cover:0.35,east:2,north:1,gustiness:1,visibility:24000,orbitalZoom:false};
  return {site,prepare:async(root,scenery,signal)=>{
    const chart=new T.Group();
    chart.rotation.y=frame.angle;
    chart.position.set(...frame.offset);
    const loader=sharedTileLoader(signal);
    const url=(layer,tile)=>address(layer,{key:origin.key,...(tile?{x:tile.x,z:tile.z,...(tile.code?{code:tile.code}:{})}:{})});
    const decode=async bytes=>(await loader.parseAsync(bytes,root.href)).scene;
    const mesh=async(kind,tile,signal)=>decode(await read(url(kind,tile),signal,'arrayBuffer'));
    const ground=async(tile,_,signal)=>{
      const [scene,grid]=await Promise.all([mesh('ground',tile,signal),read(url('grid',tile),signal)]);
      return {tile,scene,grid};
    };
    const first=cell(frame.east,-frame.north,origin.groundSpan);
    const [payload,pavement]=await Promise.all([ground(first,'near',signal),airport&&mesh('airport',null,signal)]);
    signal.throwIfAborted();
    chart.add(payload.scene);
    if(pavement)chart.add(pavement);
    const water=new T.Mesh(new T.PlaneGeometry(50000,50000,128,128),new T.MeshBasicMaterial({name:'Water',side:T.DoubleSide}));
    water.rotation.x=-Math.PI/2;
    water.position.y=-frame.base;
    scenery.add(chart,water);
    const map={model:'district-model.json',shelters:[]};
    const build=districtRuntime(file=>new URL(file,root),map.model,signal,map);
    const state={map,root,chart,frame,origin,water,waterLevel:-frame.base,ground,build,decode,url,
      pavement,airfield:(tile,signal)=>mesh('airport',tile.code?tile:null,signal),
      ambience:(tile,signal)=>read(url('ambience',tile),signal),
      solids:new Float64Array(0),initial:[{tile:first,level:'near',payload}],mount};
    return state;
  }};
}

function contacts(state,grids,obstacles){
  let last,revision=0,sent=-1,owner;
  const {frame,origin}=state;
  state.contact=([east,north],worker)=>{
    const {x,z}=frame.scene(east,-north);
    const key=cell(x,z,origin.groundSpan).id;
    const grid=grids.get(key);
    const terrain=grid&&frame.plane(grid,x,z);
    if(!terrain)return;
    const id=key+'/'+terrain.id;
    if(last===id && sent===revision && owner===worker)return;
    const boxes=sent===revision&&owner===worker?undefined:new Float64Array([...obstacles.values()].flat());
    if(boxes)state.collisionRows=boxes;
    worker.postMessage({terrain:terrain.patch,boxes});
    last=id;
    owner=worker;
    sent=revision;
  };
  return ()=>revision++;
}

function mount(placement,surface,signal,redraw,canvas,sky){
  const state=placement.district;
  const {frame,chart,origin,ground,initial,water}=state;
  const map=state.flightMap=flightMap({origin,frame,signal,redraw,canvas});
  const {groundSpan,blockSpan}=origin;
  const policy=tileFlightDetail(0,0);
  const actors=roadActivity(state,surface,signal,redraw);
  const groundWindow=windowFor(groundSpan,3),blocks=windowFor(blockSpan,7);
  const grids=new Map(initial.map(({tile,payload})=>[tile.id,payload.grid]));
  const obstacles=new Map();
  const departure=initial[0].tile;
  const fields=[],shelters=new Map();
  function updateVolumes(scene,add){
    const volumes=scene.userData.shelters;
    if(!volumes?.length)return;
    if(add)shelters.set(scene,volumes);
    else shelters.delete(scene);
    state.map.shelters.length=0;
    for(const rows of shelters.values())state.map.shelters.push(...rows);
  }
  function updateFields(){
    fields.length=0;
    if(origin.departures)fields.push(departure);
    for(const tile of groundWindow.tiles){
      for(const code of grids.get(tile.id)?.airfields??[])fields.push({...tile,code,id:'airport/'+code});
    }
  }
  const invalidate=contacts(state,grids,obstacles);
  const greenery=mountGreenery({state,signal,surface,redraw,grids,tiles:blocks.tiles,policy,obstacles,invalidate});
  const focus=districtFocus(128);
  const predict=groundTrack(tileFlightTravel);
  const onError=(error,tile)=>{
    canvas.dataset.tileError=tile.id+' '+String(error);
    console.warn('Retrying scenery cell',tile.id,error);
  };
  sky.sceneryRevision=0;
  function attach({scene,grid,tile,boxes}){
    surface.apply(scene,true);
    chart.add(scene);
    if(grid){grids.set(tile.id,grid);updateFields();}
    updateVolumes(scene,true);
    if(boxes){obstacles.set(tile.id,boxes);invalidate();}
    sky.sceneryRevision++;
    redraw();
  }
  function dispose({scene,grid,tile,boxes}){
    if(grid && grids.get(tile.id)===grid){grids.delete(tile.id);updateFields();}
    updateVolumes(scene,false);
    if(boxes && obstacles.get(tile.id)===boxes){obstacles.delete(tile.id);invalidate();}
    release(scene);
    sky.sceneryRevision++;
  }
  const terrain=streamTiles(groundWindow.tiles,{load:ground,initial,mount:attach,release:dispose,
    near:groundSpan*1.8,far:groundSpan*1.8,concurrency:2,onError});
  // Keep the launch runway under the aircraft from the first frame. Other
  // aerodromes stream independently so decoding pavement never stalls terrain.
  groundWindow.move(frame.east,-frame.north);
  updateFields();
  const airports=streamTiles(fields,{
    initial:state.pavement?[{tile:departure,level:'far',payload:{tile:departure,scene:state.pavement}}]:[],
    far:groundSpan*1.8,near:groundSpan*1.8,concurrency:2,bytes:sceneBytes,onError,
    blend:({scene},a,b)=>tileBlend(scene,a,b),mount:attach,release:dispose,
    load:async(tile,_,signal)=>({tile,scene:await state.airfield(tile,signal)})
  });
  state.pavement=null;
  const roads=streamTiles(blocks.tiles,{maxBytes:policy.roadBytes,bytes:sceneBytes,near:policy.roadDetail,far:policy.roadRange,concurrency:policy.roadJobs,onError,
    blend:({scene},a,b)=>tileBlend(scene,a,b),
    async load(tile,level,signal) {
      const bytes=await state.build(state.url('roads',tile).href,level==='near'?'roads':'overview',signal);
      const scene=bytes.byteLength?await state.decode(bytes):new T.Group();
      const boxes=scene.userData.stairBoxes?.flatMap(row=>frame.box(row));
      return {tile:{...tile,id:'road/'+tile.id},scene,boxes,street:level};
    },
    mount(payload){
      attach(payload);
      if(payload.street==='near')actors.add(payload);
    },
    release(payload){
      actors.remove(payload);
      dispose(payload);
    }
  });
  const structures=streamTiles(blocks.tiles,{maxBytes:policy.structureBytes,bytes:sceneBytes,
    near:policy.roadDetail,far:policy.roadDetail*2,concurrency:2,onError,mount:attach,release:dispose,
    blend:({scene},a,b)=>tileBlend(scene,a,b),
    async load(tile,_,signal){
      const data=await Promise.all(['crossings','rails'].map(name=>read(state.url(name,tile),signal,'arrayBuffer')));
      const scene=new T.Group();
      for(const bytes of data)if(bytes.byteLength)scene.add(await state.decode(bytes));
      const boxes=[];
      scene.traverse(node=>{
        for(const row of node.userData?.crossingBoxes??[])boxes.push(...frame.box(row));
        if(node.isMesh)node.castShadow=node.receiveShadow=true;
      });
      return {tile:{id:'structures/'+tile.id},scene,boxes};
    }
  });
  const city=streamTiles(blocks.tiles,{maxBytes:policy.districtBytes,bytes:sceneBytes,revision:()=>state.focusKey,mount:attach,release:dispose,near:190,far:policy.districtRange,concurrency:policy.districtJobs,onError,
    blend:({scene},a,b)=>tileBlend(scene,a,b),
    load:(tile,level,signal)=>cityBlock(state,tile,level,signal)});
  signal.addEventListener('abort',()=>{terrain.close();airports.close();city.close();roads.close();structures.close();},{once:true});
  return (camera,time,sunUp)=>{
    const body=placement.body.position;
    const {x,z}=frame.scene(body.x,body.z);
    map.update(x,z,placement.body.quaternion);
    const eye=frame.scene(camera.position.x,camera.position.z);
    const ahead=predict(x,z,placement.poseTime??0);
    water.position.x=body.x;
    water.position.z=body.z;
    groundWindow.move(x,z);
    blocks.move(x,z);
    ahead.corridor=true;
    const grid=grids.get(cell(x,z,groundSpan).id);
    const plane=grid&&frame.plane(grid,x,z)?.patch;
    const altitude=body.y-(plane?.[2]??0);
    const {coarseOnly,detailRadius}=tileFlightDetail(altitude,Math.hypot(ahead.x-x,ahead.z-z));
    const detail=focus(x,z);
    state.focus=[detail.x,detail.z,detailRadius];
    state.focusKey=detail.id;
    terrain.update(x,z,eye.x,eye.z,ahead);
    airports.update(x,z,eye.x,eye.z,ahead,{high:true,visible:()=>true});
    canvas.dataset.earthAirports=String(airports.stats().far);
    city.update(x,z,eye.x,eye.z,ahead,{high:!!coarseOnly,visible:()=>true});
    roads.update(x,z,eye.x,eye.z,ahead,{high:!!coarseOnly,visible:()=>true});
    structures.update(x,z,eye.x,eye.z,ahead,{high:true,visible:()=>true});
    greenery.update(x,z,eye,camera.position,ahead);
    canvas.dataset.earthActors=String(actors.update(eye,camera.position.y+frame.base,time,sunUp));
    canvas.dataset.earthStructures=String(structures.stats().near+structures.stats().far);
    canvas.dataset.earthRoads=String(roads.stats().near+roads.stats().far);
    canvas.dataset.earthCell=cell(x,z,groundSpan).id;
    canvas.dataset.earthTiles=grids.size+','+obstacles.size;
    canvas.dataset.earthBytes=String(airports.residentBytes+city.residentBytes+roads.residentBytes+structures.residentBytes);
    canvas.dataset.earthNear=String(city.stats().near);
  };
}

// Bound retained vertex/index storage and decoded texture cost. Cloned
// textures and interleaved attributes can share the same source buffer.
function sceneBytes({scene,boxes}) {
  const buffers=new Set(), images=new Set();
  let total=(boxes?.length??0)*8;
  scene.traverse(mesh=>{
    if(!mesh.isMesh)return;
    const {attributes,index}=mesh.geometry;
    for(const a of [...Object.values(attributes),index])if(a)buffers.add(a.array.buffer);
    for(const material of [mesh.material].flat()){
      for(const texture of Object.values(material))if(texture?.isTexture && texture.image)images.add(texture.image);
    }
  });
  for(const buffer of buffers)total+=buffer.byteLength;
  for(const image of images)total+=Math.ceil(image.width*image.height*16/3);
  return total;
}

async function cityBlock({build,decode,url,frame,focus},tile,level,signal){
  const near=level==='near';
  const [bytes,rows,signs]=await Promise.all([
    build(url('buildings',tile).href,level,signal,near?focus:undefined),
    near?read(url('boxes',tile),signal):[],
    near?read(url('signs',tile),signal,'arrayBuffer'):null
  ]);
  const scene=bytes.byteLength?await decode(bytes):new T.Group();
  if(signs?.byteLength)scene.add(await decode(signs));
  const {roomLights:lights,shelters,replacedProxies,interiorBoxes}=scene.userData;
  if(shelters)scene.userData.shelters=shelters.map(row=>frame.shelter(row));
  if(lights)scene.userData.roomLights=lights.map(row=>frame.point(row));
  scene.traverse(mesh=>{
    if(!mesh.isMesh)return;
    mesh.userData.sceneryDetail=true;
    mesh.castShadow=mesh.receiveShadow=near;
  });
  const replaced=new Set(replacedProxies);
  const boxes=rows.filter((_,i)=>!replaced.has(i)).concat(interiorBoxes??[]);
  return {tile,scene,boxes:boxes.flatMap(row=>frame.box(row))};
}
