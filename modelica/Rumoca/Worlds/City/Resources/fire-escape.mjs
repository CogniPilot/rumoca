import {createRequire} from 'node:module';

const require=createRequire(import.meta.url);
const {BoxGeometry,Vector3}=require('three');
const {mergeGeometries}=require('three/addons/utils/BufferGeometryUtils.js');

export function addFireEscape(document,scene,buffer,[x,y,z],levels){
  const pieces=[],rise=2.94,run=3.12,width=1.17;
  function box(w,h,d,cx,cy,cz,tilt=0){
    pieces.push(new BoxGeometry(w,h,d).rotateX(tilt).translate(cx,cy,cz));
  }
  function rail(a,b){
    const end=new Vector3(...b).sub(new Vector3(...a));
    const center=a.map((n,i)=>(n+b[i])*.5);
    box(.037,end.length(),.037,...center,Math.atan2(end.z,end.y));
  }
  for(let i=0;i<=13;i++)box(width,.035,.19,width*.5,-i*rise/14,i*run/14);
  for(let i=0;i<7;i++)box(width,.038,.10,width*.5,0,-i*.115);
  for(const edge of [.025,width-.025]){
    rail([edge,.88,0],[edge,.88-rise,run]);
    rail([edge,-.13,0],[edge,-.13-rise,run]);
    for(let i=0;i<=12;i++)rail([edge,-i*rise/13,i*run/13],[edge,.88-i*rise/13,i*run/13]);
  }
  rail([width-.025,.88,-.76],[width-.025,.88,0]);
  for(let i=0;i<=6;i++)rail([width-.025,0,-.125*i],[width-.025,.88,-.125*i]);
  const geometry=mergeGeometries(pieces);
  for(const piece of pieces)piece.dispose();
  const steel=document.createMaterial('Painted fire escape steel')
    .setBaseColorFactor([.034,.039,.047,1]).setMetallicFactor(.32).setRoughnessFactor(.56);
  const primitive=document.createPrimitive().setMaterial(steel);
  for(const [semantic,name] of [['POSITION','position'],['NORMAL','normal']]){
    primitive.setAttribute(semantic,document.createAccessor().setType('VEC3').setBuffer(buffer)
      .setArray(geometry.getAttribute(name).array));
  }
  primitive.setIndices(document.createAccessor().setType('SCALAR').setBuffer(buffer).setArray(geometry.index.array));
  geometry.dispose();
  const mesh=document.createMesh('Steel fire escape flight').addPrimitive(primitive);
  for(let floor=0;floor<levels;floor++){
    const reversed=floor%2===1;
    const scale=reversed?[1,1,-1]:[1,1,1];
    scene.addChild(document.createNode('Fire escape flight').setMesh(mesh)
      .setTranslation([x,y+floor*rise,z+(reversed?run:0)]).setScale(scale));
  }
}
