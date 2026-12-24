import {cp,mkdir,readFile,writeFile} from 'node:fs/promises';
import {join,resolve} from 'node:path';
import {fileURLToPath} from 'node:url';
import {Asset} from '../../modelica/packs/RumPakStd/Entities/Pedestrian/Resources/Source/gltf-source.mjs';
import {BoxGeometry,BufferAttribute,BufferGeometry,CatmullRomCurve3,Color,ConeGeometry,Vector3} from './viewer/vendor/three.module.mjs';
import {palmGeometry} from '../../modelica/packs/RumPakStd/Worlds/CoastalDrive/palms.mjs';
import {modelMetadata} from '../../modelica/packs/model-metadata.mjs';
import {openCoastalSurface} from './sample-coastal-surface.mjs';

const [runtime,output,surfaceRuntime]=process.argv.slice(2);
if (!surfaceRuntime) throw Error('Usage: node stage-coastal-preview.mjs RUNTIME OUTPUT SURFACE_RUNTIME');
const here=fileURLToPath(new URL('.',import.meta.url)),out=resolve(output);
const content=resolve(here,'../../modelica/packs/RumPakStd');
const city=join(content,'Worlds/City');
const pack=resolve(here,'../../modelica/packs/RumPakStd/Worlds/CoastalDrive');
const citySource=await readFile(join(city,'Layout.mo'),'utf8');
const {tileSize,tileBounds,routes,signs}=JSON.parse(await readFile(join(pack,'routes.json'),'utf8'));
await mkdir(join(out,'tiles'),{recursive:true});

const {builtFrom}=JSON.parse(await readFile(join(runtime,'manifest.json'),'utf8'));
const surface=await openCoastalSurface(surfaceRuntime,builtFrom);
const [,,seaLevel,beachSlope]=surface.sample(0,0);
const layout={seaLevel,beachSlope};
for (const name of ['avenueHalfSpan','sideStreetHalfSpan']) {
  const match=citySource.match(new RegExp(`constant Real ${name}(?:\\([^)]*\\))?=([-+.\\d]+)`));
  if (!match) throw Error('Missing City terrain constant '+name);
  layout[name]=Number(match[1]);
}
const start=-(tileBounds[3]+.5)*tileSize-96,end=-(tileBounds[2]-.5)*tileSize+96,step=2;
const shore={start,step,samples:Array.from({length:Math.ceil((end-start)/step)+1},
  (_,i)=>surface.sample(0,start+i*step)[1])};
const samples=new Map();
function roadbed(x,z) {
  const key=x+'/'+z;
  if(!samples.has(key))samples.set(key,surface.sample(x,-z)[0]);
  return samples.get(key);
}
const color=value=>new Color(value).toArray();
const unit=(x,z)=>{const v=Math.sin(x*127.1+z*311.7)*43758.5453;return v-Math.floor(v);};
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
function roadStrip(batch,samples,a,b,rgb,raise) {
  const points=[],indices=[];
  for (const {point,tangent,width} of samples) {
    for (const lateral of [a(width),b(width)]) {
      const x=point.x-tangent.z*lateral,z=point.z+tangent.x*lateral;
      points.push([x,roadbed(x,z)+raise,z]);
    }
    const i=points.length-4;
    if(i>=0)indices.push(i,i+1,i+2,i+1,i+3,i+2);
  }
  batch.surface(points,points.map(()=>rgb),indices);
}

const roads=new Batch();
const paths=routes.map(({name,points})=>{
  const segments=points.length-1;
  const curve=new CatmullRomCurve3(points.map(([x,z])=>new Vector3(x,0,z)),false,'centripetal');
  const count=Math.ceil(curve.getLength()/2.7);
  const samples=Array.from({length:count+1},(_,i)=>{
    const t=i/count,segment=Math.min(segments-1,Math.floor(t*segments)),u=t*segments-segment;
    const width=points[segment][2]*(1-u)+points[segment+1][2]*u;
    return {point:curve.getPoint(t),tangent:curve.getTangent(t),width};
  });
  roadStrip(roads,samples,width=>-width-.8,width=>width+.8,shoulder,.023);
  roadStrip(roads,samples,width=>-width,width=>width,asphalt,.035);
  for (const side of [-1,1]) {
    roadStrip(roads,samples,width=>side*(width-.25)-.07,width=>side*(width-.25)+.07,stripe,.046);
  }
  for (let i=0;i+1<samples.length;i+=4) {
    roadStrip(roads,samples.slice(i,i+2),()=>-.075,()=>.075,yellow,.046);
    if (samples[i].width>=8) for (const side of [-1,1]) {
      roadStrip(roads,samples.slice(i,i+2),width=>side*width*.48-.065,width=>side*width*.48+.065,stripe,.046);
    }
  }
  return {name,points:samples.filter((_,i)=>i%4===0).map(({point})=>[point.x,point.z])};
});
writeScene('Coastal roads',join(out,'roads.glb'),[roads]);

const grass=new Color(0x526348),sand=new Color(0xe4ce9e),seaFloor=new Color(0x507d77);
function landSample(x,z) {
  const coast=surface.sample(0,-z)[1];
  const beach=Math.max(0,Math.min(1,(x-coast+30)/19));
  const submerged=Math.max(0,Math.min(1,(x-coast)/15));
  const tint=grass.clone().lerp(sand,beach).lerp(seaFloor,submerged).multiplyScalar(.91+.16*unit(x,z)).toArray();
  const y=roadbed(x,z)-(Math.abs(x)<=layout.avenueHalfSpan && Math.abs(z)<=layout.sideStreetHalfSpan ? .22 : .015);
  return [y,...tint];
}

function terrainTile(tile,near) {
  const pieces=near?24:8,positions=[],colors=[],indices=[];
  for (let row=0;row<=pieces;row++) for (let col=0;col<=pieces;col++) {
    const x=tile.minX+col*tileSize/pieces,z=tile.minZ+row*tileSize/pieces;
    let sample=landSample(x,z);
    const edge=row===0 || row===pieces ? [x,z,0] : col===0 || col===pieces ? [z,x,1] : undefined;
    if (near && edge) {
      const [run,fixed,side]=edge,start=Math.floor(run/(tileSize/8))*(tileSize/8),end=start+tileSize/8;
      const a=side?landSample(fixed,start):landSample(start,fixed),b=side?landSample(fixed,end):landSample(end,fixed);
      sample=a.map((value,i)=>value+(b[i]-value)*(run-start)/(end-start));
    }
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
  for(let x=-262;x<=-84;x+=27) for(let z=-103;z<=95;z+=32) {
    if(x<tile.minX||x>=tile.maxX||z<tile.minZ||z>=tile.maxZ)continue;
    const h=15+36*unit(x,z)+25*unit(z,x),w=15+9*unit(x+1,z),d=17+5*unit(x,z-1),y=roadbed(x,z);
    box(batch,x,y+h/2,z,w,h,d,wallColors[Math.floor(unit(x,z+2)*4)]);
    box(batch,x,y+h,z,w+.65,.53,d+.65,roof);
    if(!near)continue;
    for(let floor=4;floor<h-2;floor+=3.6) for(let bay=-w/2+2;bay<w/2-1;bay+=3) {
      const finish=unit(x+bay,floor+z)>.61?litGlass:glass;
      box(batch,x+bay,y+floor,z+d/2+.015,1.8,1.65,.03,finish);
      box(batch,x+w/2+.015,y+floor,z+bay,.03,1.65,1.8,finish);
    }
  }
  return batch;
}

function homesAndPalms(tile,near) {
  const batch=new Batch(),foliage=new Batch('Palm fronds',true);
  for(let x=Math.ceil(tile.minX/17)*17;x<tile.maxX;x+=17) for(let z=Math.ceil(tile.minZ/19)*19;z<tile.maxZ;z+=19) {
    const random=unit(x,z),north=-z,shore=surface.sample(0,north)[1];
    if(x<-94 && x>-234 && z<-478 && z>-756 && random>.30 &&
        paths[1].points.every(([px,pz])=>Math.hypot(px-x,pz-z)>12)) {
      const y=roadbed(x,z),w=7+random*3,d=8,h=3.1+random*.5;
      box(batch,x,y+h/2,z,w,h,d,wallColors[Math.floor(unit(x,z+2)*4)]);
      batch.append(new ConeGeometry(Math.SQRT1_2*w,2.2,4).rotateY(Math.PI/4).scale(1,1,d/w).translate(x,y+h+.9,z),roof);
      if(near) for(const side of [-1,1])box(batch,x+side*w*.26,y+1.6,z+d/2+.017,1.6,1.25,.035,glass);
    }
    if(x>shore-31 && x<shore-11 && north>640 && random>.40) {
      palmGeometry(batch,foliage,{x,y:roadbed(x,z),z,height:4.3+3.9*random,variant:random},near);
    }
  }
  return [batch,foliage];
}

const tiles=[];
for(let col=tileBounds[0];col<=tileBounds[1];col++) for(let row=tileBounds[2];row<=tileBounds[3];row++) {
  const id=col+'_'+row,minX=(col-.5)*tileSize,minZ=(row-.5)*tileSize;
  const tile={id,minX,minZ,maxX:minX+tileSize,maxZ:minZ+tileSize,near:'tiles/'+id+'-near.glb',far:'tiles/'+id+'-far.glb'};
  if(col===0 && row===0)tile.detail='City.glb';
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
const catalog=JSON.parse(await readFile(join(pack,'pack.json'),'utf8'));
catalog.worlds[0].name=modelMetadata(pack).name;
const defender = join(content, 'Entities/Defender110');
const defenderMetadata = modelMetadata(defender);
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
await cp(join(pack,'web'),out,{recursive:true});
await mkdir(join(out,'vendor'),{recursive:true});
for(const name of ['asset-pack-catalog.mjs','audio-system.mjs','model-audio.mjs','world-tile-streaming.mjs','fmu-session.mjs','breaker-motion.mjs','shore-motion.mjs',
  'shore-cycle.mjs','vehicle-lights.mjs','street-lighting.mjs','model-explorer.mjs','model-explorer.css','entity-picker.mjs','spawned-models.mjs','runtime-inspector.mjs','linked-visual.mjs','rendered.mjs','render-system.mjs','frames.mjs','vendor/three.module.mjs','vendor/gltf-loader.mjs','vendor/sha256.mjs','vendor/THREE-LICENSE']){
  await cp(join(viewer,name),join(out,name));
}
for(const name of ['city-interiors.mjs','city-tree-wind.mjs']) {
  await cp(join(content,'Entities/Pedestrian/Resources/Preview',name),join(out,name));
}
