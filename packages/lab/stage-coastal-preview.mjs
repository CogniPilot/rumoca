import {cp,mkdir,readFile,writeFile} from 'node:fs/promises';
import {join,resolve} from 'node:path';
import {fileURLToPath} from 'node:url';
import {Asset} from './authoring/Entities/Actor/gltf-source.mjs';
import {BoxGeometry,BufferAttribute,BufferGeometry,Color,ConeGeometry} from './viewer/vendor/three.module.mjs';
import {stageCityViewer} from './stage-actor-preview.mjs';
import {generateViews} from './build-weather-runtime.mjs';
import {drivingMetadata, modelMetadata} from '../../infra/modelica_models/model-metadata.mjs';
import {openCoastalSurface} from './sample-coastal-surface.mjs';

const [runtime,output,surfaceRuntime]=process.argv.slice(2);
if (!surfaceRuntime) throw Error('Usage: node stage-coastal-preview.mjs RUNTIME OUTPUT SURFACE_RUNTIME');
const here=fileURLToPath(new URL('.',import.meta.url)),out=resolve(output);
const generated=join(here,'viewer/generated');
generateViews();
// Staging also works on a clean checkout. Both imports use the module just emitted.
const scenery=await import('./authoring/generated/coastal.mjs');
const {palmGeometry}=await import('./authoring/Worlds/CoastalDrive/palms.mjs');
const content=resolve(here,'../../modelica/packs/RumPakStd');
const city=join(content,'Worlds/City');
const pack=resolve(here,'../../modelica/packs/RumPakStd/Worlds/CoastalDrive');
const {tileSize,tileBounds,routes,signs}=JSON.parse(await readFile(join(pack,'routes.json'),'utf8'));
await mkdir(join(out,'tiles'),{recursive:true});

const catalog=JSON.parse(await readFile(join(pack,'pack.json'),'utf8'));
async function stageDisplay() {
  const display=JSON.parse(await readFile(join(generated,'coastal.json'),'utf8'));
  display.surf={...scenery.SurfMesh,...scenery.SurfExtent({
    firstRow:tileBounds[2],lastRow:tileBounds[3],size:tileSize,
    length_m:display.sectionLength,dropsPerMetre:scenery.SurfMesh.dropsPerMetre,
  })};
  const [{id:entity,metadata}]=catalog.entities;
  display.defaults={world:catalog.worlds[0].id,entity,metadata};
  await writeFile(join(out,'coastal.json'),JSON.stringify(display));
}
await stageDisplay();

const {builtFrom}=JSON.parse(await readFile(join(runtime,'manifest.json'),'utf8'));
const surface=await openCoastalSurface(surfaceRuntime,builtFrom);
const [,,seaLevel,beachSlope]=surface.sample(0,0);
const district=scenery.District({});
const {avenueHalfSpan,sideStreetHalfSpan}=district;
const layout={seaLevel,beachSlope,avenueHalfSpan,sideStreetHalfSpan};
const {start,step,count}=scenery.Shoreline({firstRow:tileBounds[2],lastRow:tileBounds[3],size:tileSize});
const shore={start,step,samples:Array.from({length:count},
  (_,i)=>surface.sample(0,start+i*step)[1])};
const samples=new Map();
function roadbed(x,z) {
  const key=x+'/'+z;
  if(!samples.has(key))samples.set(key,surface.sample(x,-z)[0]);
  return samples.get(key);
}
const color=value=>new Color(value).toArray();
function writeScene(name,file,batches) {
  const asset=Asset.empty();
  for (const batch of batches) {
    if (!batch.positions.length) continue;
    const {positions,normals,colors,indices}=batch;
    const material=asset.doc.materials.push({name:batch.name??name,doubleSided:batch.doubleSided,
      pbrMetallicRoughness:{metallicFactor:0,roughnessFactor:.94}})-1;
    const geometry={attributes:{POSITION:asset.add(positions,'VEC3',5126,true),
      NORMAL:asset.add(normals,'VEC3'),COLOR_0:asset.add(colors,'VEC3')},
    indices:asset.add(indices,'SCALAR',positions.length>65535?5125:5123),material};
    const mesh=asset.doc.meshes.push({name,primitives:[geometry]})-1;
    asset.doc.scenes[0].nodes.push(asset.nodes.push({name,mesh})-1);
  }
  asset.save(file);
}

class Batch {
  positions=[];
  normals=[];
  colors=[];
  indices=[];

  constructor(name, doubleSided=false) {
    this.name=name;
    this.doubleSided=doubleSided;
  }

  append(geometry,rgb) {
    const {position,normal}=geometry.attributes,first=this.positions.length;
    for (let i=0;i<position.count;i++) {
      this.positions.push([position.getX(i),position.getY(i),position.getZ(i)]);
      this.normals.push([normal.getX(i),normal.getY(i),normal.getZ(i)]);
      this.colors.push(rgb);
    }
    const index=geometry.index?.array??Uint32Array.from({length:position.count},(_,i)=>i);
    for (const i of index) this.indices.push(first+i);
    geometry.dispose();
  }

  surface(positions,colors,indices) {
    const geometry=new BufferGeometry();
    geometry.setAttribute('position',new BufferAttribute(new Float32Array(positions.flat()),3));
    geometry.setIndex(indices);
    geometry.computeVertexNormals();
    const normal=geometry.attributes.normal,first=this.positions.length;
    for (let i=0;i<positions.length;i++) {
      this.positions.push(positions[i]);
      this.colors.push(colors[i]);
      this.normals.push([normal.getX(i),normal.getY(i),normal.getZ(i)]);
    }
    for (const i of indices)this.indices.push(first+i);
    geometry.dispose();
  }
}

const asphalt=color(0x343c47), shoulder=color(0x717377), stripe=color(0xdad8c3), yellow=color(0xeac46f);
function routePoint(points,t) {
  const knot=scenery.RoadKnot({t,count:points.length});
  const [ax,az]=points[knot.first],[bx,bz,leftWidth]=points[knot.left];
  const [cx,cz,rightWidth]=points[knot.right],[dx,dz]=points[knot.last];
  return scenery.RoadPoint({ax,az,bx,bz,cx,cz,dx,dz,leftWidth,rightWidth,
    firstLeg:knot.firstLeg,terminalLeg:knot.terminalLeg,u:knot.u});
}

function roadSamples(points) {
  const point=t=>routePoint(points,t);
  const chord=(a,b)=>scenery.RoadChord({x:a.x,z:a.z,ex:b.x,ez:b.z});
  const {probes}=scenery.RoadPlan({length:0});
  let length=0,previous=point(0);
  for(let index=1;index<=probes;index++) {
    const next=point(scenery.RoadFrame({index,count:probes}).t);
    length+=chord(previous,next).length;
    previous=next;
  }
  const {count,dashStride}=scenery.RoadPlan({length});
  const samples=Array.from({length:count+1},(_,index)=>{
    const {t,beforeT,afterT}=scenery.RoadFrame({index,count});
    const {dx,dz}=chord(point(beforeT),point(afterT));
    return {...point(t),dx,dz};
  });
  return {samples,dashStride};
}

function roadStrip(batch,samples,band,rgb,side=0) {
  const points=[],indices=[];
  for(const sample of samples) {
    const strip=scenery.RoadStrip({...sample,band,side});
    for(const [x,z] of [[strip.ax,strip.az],[strip.bx,strip.bz]])points.push([x,roadbed(x,z)+strip.raise,z]);
    const i=points.length-4;
    if(i>=0)indices.push(i,i+1,i+2,i+1,i+3,i+2);
  }
  batch.surface(points,points.map(()=>rgb),indices);
}

const roads=new Batch();
const paths=routes.map(({name,points})=>{
  const {samples,dashStride}=roadSamples(points);
  roadStrip(roads,samples,0,shoulder);
  roadStrip(roads,samples,1,asphalt);
  for(const side of [-1,1])roadStrip(roads,samples,2,stripe,side);
  const map=[];
  for(let i=0;i<samples.length;i+=dashStride) {
    map.push([samples[i].x,samples[i].z]);
    if(i+1===samples.length)break;
    const dash=samples.slice(i,i+2);
    roadStrip(roads,dash,3,yellow);
    if(dash[0].divided)for(const side of [-1,1])roadStrip(roads,dash,4,stripe,side);
  }
  return {name,points:map};
});
writeScene('Coastal roads',join(out,'roads.glb'),[roads]);

const grass=new Color(0x526348),sand=new Color(0xe4ce9e),seaFloor=new Color(0x507d77);
function landSample(x,z) {
  const {y,beach,submerged,shade}=scenery.Soil({x,z,shore:surface.sample(0,-z)[1],elevation:roadbed(x,z)});
  const tint=grass.clone().lerp(sand,beach).lerp(seaFloor,submerged).multiplyScalar(shade).toArray();
  return [y,...tint];
}

function terrainTile(tile,near) {
  const positions=[],colors=[],indices=[];
  const {minX,minZ}=tile;
  const cell=(row,column)=>scenery.SurfaceTile({minX,minZ,size:tileSize,near:Number(near),row,column});
  const {pieces}=cell(0,0);
  for(let row=0;row<=pieces;row++) for(let col=0;col<=pieces;col++) {
    const {x,z,edge,side,run,fixed,first,last}=cell(row,col);
    let sample;
    if(edge) {
      const lo=side?landSample(fixed,first):landSample(first,fixed);
      const hi=side?landSample(fixed,last):landSample(last,fixed);
      sample=lo.map((a,i)=>scenery.Boundary({a,b:hi[i],run,first,last}).value);
    } else sample=landSample(x,z);
    positions.push([x,sample[0],z]);
    colors.push(sample.slice(1));
    const i=row*(pieces+1)+col;
    if(row && col) indices.push(i,i-pieces-1,i-1,i-1,i-pieces-1,i-pieces-2);
  }
  const land=new Batch('Coastal ground');
  land.surface(positions,colors,indices);
  return land;
}

const wallColors=[0xc9b798,0xa6a29b,0xd2bdae,0x959ba4].map(color);
const roof=color(0x614c50), glass=color(0x535767), litGlass=color(0xf0b875);
function box(batch,x,y,z,w,h,d,rgb) {
  batch.append(new BoxGeometry(w,h,d).translate(x,y,z),rgb);
}
function skyline(tile,near) {
  const batch=new Batch();
  const {west,east,north,south,spacingX,spacingZ}=district;
  for(let x=west;x<=east;x+=spacingX) for(let z=north;z<=south;z+=spacingZ) {
    if(x<tile.minX||x>=tile.maxX||z<tile.minZ||z>=tile.maxZ)continue;
    const y=roadbed(x,z),b=scenery.Buildings({x,y,z});
    const {w,h,d,firstFloor,limitFloor,pitchFloor,firstBay,limitBay,pitchBay}=b;
    box(batch,x,b.center,z,w,h,d,wallColors[b.finish]);
    box(batch,x,b.top,z,b.capWidth,b.capHeight,b.capDepth,roof);
    if(!near)continue;
    for(let storey=firstFloor;storey<limitFloor;storey+=pitchFloor) for(let bay=firstBay;bay<limitBay;bay+=pitchBay) {
      const pane=scenery.Window({x,y,z,w,d,storey,bay});
      const {width,height,thickness}=pane,finish=pane.lit?litGlass:glass;
      box(batch,pane.frontX,pane.center,pane.frontZ,width,height,thickness,finish);
      box(batch,pane.sideX,pane.center,pane.sideZ,thickness,height,width,finish);
    }
  }
  return batch;
}

function homesAndPalms(tile,near) {
  const batch=new Batch(),foliage=new Batch('Palm fronds',true);
  const {x0,z0,dx,dz}=scenery.Plots(tile);
  for(let x=x0;x<tile.maxX;x+=dx) for(let z=z0;z<tile.maxZ;z+=dz) {
    const {variant,house,palm,height}=scenery.Parcel({x,z,shore:surface.sample(0,-z)[1]});
    if(house&&paths[1].points.every(([px,pz])=>scenery.Clearance({x,z,px,pz}).clear)) {
      const home=scenery.Cottage({x,y:roadbed(x,z),z,variant});
      box(batch,x,home.center,z,home.w,home.h,home.d,wallColors[home.finish]);
      batch.append(new ConeGeometry(home.roofRadius,home.roofHeight,4)
        .rotateY(home.roofTurn).scale(1,1,home.roofScale).translate(x,home.roofY,z),roof);
      if(near) for(const side of [-1,1]) {
        box(batch,x+side*home.windowX,home.windowY,home.windowZ,home.windowWidth,home.windowHeight,home.windowDepth,glass);
      }
    }
    if(palm)palmGeometry(batch,foliage,{x,y:roadbed(x,z),z,height,variant},near);
  }
  return [batch,foliage];
}

const tiles=[];
for(let col=tileBounds[0];col<=tileBounds[1];col++) for(let row=tileBounds[2];row<=tileBounds[3];row++) {
  const id=col+'_'+row;
  const {minX,minZ,maxX,maxZ,urban}=scenery.Footprint({column:col,row,size:tileSize});
  const tile={id,minX,minZ,maxX,maxZ,near:'tiles/'+id+'-near.glb',far:'tiles/'+id+'-far.glb'};
  if(urban)tile.detail='City.glb';
  for(const level of ['far','near']) {
    const near=level==='near';
    writeScene('Coastal tile '+id,join(out,tile[level]),[terrainTile(tile,near),skyline(tile,near),...homesAndPalms(tile,near)]);
  }
  tiles.push(tile);
}
for(const sign of signs)sign.height=roadbed(sign.x,sign.z);
surface.close();
const cityScene = JSON.parse(await readFile(join(city, 'Resources/Visualization/manifest.json'), 'utf8'));
await writeFile(join(out,'map.json'),JSON.stringify({layout,shore,tiles,paths,signs,signalOutputs:cityScene.signalOutputs}));
catalog.worlds[0].name=modelMetadata(pack).name;
const defender = join(content, 'Entities/Defender110');
const defenderMetadata = drivingMetadata(generated, modelMetadata(defender));
const {name, visualization} = defenderMetadata;
Object.assign(catalog.entities[0], {name, visualization});
await writeFile(join(out, catalog.entities[0].metadata), JSON.stringify(defenderMetadata));
await cp(join(defender, 'Resources/Visualization', visualization.glb), join(out, visualization.glb));
await cp(join(defender, 'Resources/Audio'), join(out, 'audio'), {recursive: true});
catalog.builtFrom={rumocaCommit:builtFrom.rumocaCommit,librarySha256:builtFrom.librarySha256};
await writeFile(join(out,'pack.json'),JSON.stringify(catalog));
await cp(join(city,'Resources/Visualization/City.glb'),join(out,'City.glb'));
await cp(runtime,join(out,'runtime'),{recursive:true});
const viewer=join(here,'viewer');
await cp(join(here,'preview/coastal'),out,{recursive:true});
await stageCityViewer(out);
for(const name of ['asset-pack-catalog.mjs','audio-system.mjs','gui-actions.mjs','model-audio.mjs','world-tile-streaming.mjs',
  'breaker-motion.mjs','generated/shore-motion.json','keyboard-sticks.mjs','library-model.mjs',
  'generated/drive.json','generated/flight.mjs','generated/coastal-view.mjs',
  'vehicle-lights.mjs','model-explorer.mjs','model-explorer.css','entity-picker.mjs','spawned-models.mjs',
  'runtime-inspector.mjs','linked-visual.mjs']){
  await cp(join(viewer,name),join(out,name));
}
