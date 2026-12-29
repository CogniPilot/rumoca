import {createRequire} from 'node:module';

import {Stair, Tread, Rail, Flight} from '../../generated/city.mjs';

const require=createRequire(import.meta.url);
const {BoxGeometry}=require('three');
const {mergeGeometries}=require('three/addons/utils/BufferGeometryUtils.js');

export function addFireEscape(document,scene,buffer,[x,y,z],levels){
  const pieces=[];
  const {width,rise,run,inset,top,bottom,railWidth}=Stair;
  const station=index=>Tread({...Stair,index});
  function box(w,h,d,cx,cy,cz,tilt=0){
    pieces.push(new BoxGeometry(w,h,d).rotateX(tilt).translate(cx,cy,cz));
  }
  function rail(edge,startY,startZ,endY,endZ){
    const r=Rail({startY,startZ,endY,endZ});
    box(railWidth,r.length,railWidth,edge,r.y,r.z,r.tilt);
  }
  for(let i=0;i<Stair.steps;i++){
    const t=station(i);
    box(width,t.treadHeight,t.treadDepth,t.center,t.stepY,t.stepZ);
  }
  for(let i=0;i<Stair.boards;i++){
    const t=station(i);
    box(width,t.boardHeight,t.boardDepth,t.center,0,t.boardZ);
  }
  const {outerEdge,upperEnd,lowerEnd}=station(0);
  for(const edge of [inset,outerEdge]){
    rail(edge,top,0,upperEnd,run);
    rail(edge,bottom,0,lowerEnd,run);
    for(let i=0;i<Stair.balusters;i++){
      const {uprightY,uprightZ,uprightTop}=station(i);
      rail(edge,uprightY,uprightZ,uprightTop,uprightZ);
    }
  }
  rail(outerEdge,top,Stair.landingEnd,top,0);
  for(let i=0;i<Stair.posts;i++){
    const {postZ}=station(i);
    rail(outerEdge,0,postZ,top,postZ);
  }
  const geometry=mergeGeometries(pieces);
  for(const piece of pieces)piece.dispose();
  const steel=document.createMaterial('Painted fire escape steel')
    .setBaseColorFactor(Stair.paint).setMetallicFactor(Stair.metallic).setRoughnessFactor(Stair.roughness);
  const primitive=document.createPrimitive().setMaterial(steel);
  for(const [semantic,name] of [['POSITION','position'],['NORMAL','normal']]){
    primitive.setAttribute(semantic,document.createAccessor().setType('VEC3').setBuffer(buffer)
      .setArray(geometry.getAttribute(name).array));
  }
  primitive.setIndices(document.createAccessor().setType('SCALAR').setBuffer(buffer).setArray(geometry.index.array));
  geometry.dispose();
  const mesh=document.createMesh('Steel fire escape flight').addPrimitive(primitive);
  for(let level=0;level<levels;level++){
    const flight=Flight({baseY:y,baseZ:z,level,rise,run});
    scene.addChild(document.createNode('Fire escape flight').setMesh(mesh)
      .setTranslation([x,flight.y,flight.z]).setScale([1,1,flight.scale]));
  }
}
