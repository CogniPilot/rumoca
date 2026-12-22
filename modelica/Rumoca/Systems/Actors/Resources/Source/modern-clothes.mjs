// Tailor the casual outfits in the character's bind pose so they retain its skin weights.
import {BufferGeometry,Float32BufferAttribute} from '../../../../../../packages/sim/viewer/vendor/three.module.mjs';

import {garmentPanels} from './garment-panels.mjs';

function fabric(actor,name,rgb) {
  return actor.doc.materials.push({name,pbrMetallicRoughness:{
    baseColorFactor:[...rgb,1],metallicFactor:0,roughnessFactor:.9}})-1;
}

function sneakers(actor,parts,positions,side,materials) {
  const foot=actor.byName.get('foot_'+side);
  const joint=actor.doc.skins[0].joints.indexOf(foot);
  const sign=side==='l'?1:-1;
  const points=positions.filter(p=>sign*p[0]>0 && p[1]<.085);
  const bounds=[0,1,2].map(k=>[Math.min(...points.map(p=>p[k])),Math.max(...points.map(p=>p[k]))]);
  const center=(bounds[0][0]+bounds[0][1])/2,mid=(bounds[2][0]+bounds[2][1])/2;
  const width=(bounds[0][1]-bounds[0][0])/2+.006,length=(bounds[2][1]-bounds[2][0])/2+.009;
  const ankle=actor.origin(foot);
  const rings=[[.995,1,.002,mid],[1,1,.023,mid],[.97,.99,.035,mid],
    [.87,.95,.053,mid],[.67,.6,.083,mid-.025],[.6,.42,.115,ankle.z]];
  const vertices=[],groups=[[],[],[]],segments=24;
  for (const [w,l,h,z] of rings) for (let i=0;i<segments;i++) {
    const angle=2*Math.PI*i/segments,s=Math.sin(angle),c=Math.cos(angle);
    vertices.push([center+w*width*Math.sign(c)*Math.abs(c)**.78,h,z+l*length*Math.sign(s)*Math.abs(s)**.78]);
  }
  for (let row=0;row<rings.length-1;row++) for (let j=0;j<segments;j++) {
    const a=row*segments+j,b=row*segments+(j+1)%segments;
    groups[row<2?0:1].push(a,a+segments,b,b,a+segments,b+segments);
  }
  for(let i=1;i<segments-1;i++) {
    groups[0].push(0,i,i+1);
    const a=(rings.length-1)*segments;groups[1].push(a,a+i+1,a+i);
  }
  // The lace bands run across the sloping vamp.
  for(let i=0;i<3;i++) {
    const z=mid+.017+i*.017,y=.102-i*.005,half=.027+i*.003,start=vertices.length;
    vertices.push([center-half,y-.004,z],[center,y,z+.004],[center+half,y-.004,z],
      [center-half,y-.004,z+.004],[center,y,z+.008],[center+half,y-.004,z+.004]);
    groups[2].push(start,start+3,start+1,start+1,start+3,start+4,start+1,start+4,start+2,start+2,start+4,start+5);
  }
  const geometry=new BufferGeometry();
  geometry.setAttribute('position',new Float32BufferAttribute(vertices.flat(),3));
  geometry.setIndex(groups.flat());geometry.computeVertexNormals();
  const attributes={POSITION:actor.add(vertices,'VEC3',5126,true),
    NORMAL:actor.add(Array.from(geometry.attributes.normal.array),'VEC3'),
    JOINTS_0:actor.add(vertices.map(()=>[joint,0,0,0]),'VEC4',5123),
    WEIGHTS_0:actor.add(vertices.map(()=>[1,0,0,0]),'VEC4')};
  groups.forEach((indices,i)=>parts.push({attributes,indices:actor.add(indices,'SCALAR',5123),material:materials[i]}));
}

export function dress(actor,crewneck) {
  const meshes=actor.doc.meshes;
  for (const mesh of meshes) for (const {attributes} of mesh.primitives)
    for (const key of Object.keys(attributes)) if (key.startsWith('COLOR_')) delete attributes[key];
  const body=meshes.at(-1),primitive=body.primitives[0],attrs=primitive.attributes;
  const positions=actor.array(attrs.POSITION),normals=actor.array(attrs.NORMAL);
  const indices=actor.array(primitive.indices).flat();
  const stature=Math.max(...positions.map(p=>p[1]));
  const sleeve=actor.origin(actor.byName.get(crewneck?'hand_l':'lowerarm_l')).x-(crewneck?.022:.065);
  const collar=actor.origin(actor.byName.get('neck_01')).y+.012;
  const hem=stature*(crewneck?.536:.551);
  const groups=[[],[],[],[]]; // exposed skin, top, trousers, neck/sleeve/hem ribbing
  const materials=[primitive.material,fabric(actor,crewneck?'Crewneck':'T-shirt',[.043,.17,.18]),
    fabric(actor,crewneck?'Chinos':'Denim',crewneck?[.34,.26,.16]:[.047,.096,.16]),
    fabric(actor,'Binding',crewneck?[.077,.092,.10]:[.18,.21,.22])];
  // Keep the neckline round at the front and release the sleeve at the elbow or wrist.
  const neck=(x,z)=>collar+Math.min(.04,Math.abs(x)*.25)-Math.max(0,z+.03)*.25;
  const tailored=positions.map(([x,y,z],i)=>{
    const top=y>=hem && y<=neck(x,z) && Math.abs(x)<sleeve;
    const pants=y<hem && y>.075;
    if (!top && !pants) return [x,y,z];
    const ease=top?(crewneck?.016:.009):.015;
    let [nx,ny,nz]=normals[i];
    // A shirt drops from the ribs towards the hem, leaving space around the waist.
    const drape=top?Math.max(0,1-Math.abs(y-hem-.09)/.25):0;
    const ankle=pants?Math.max(0,1-Math.abs(y-.21)/.28):0;
    return [x+nx*(ease+.025*drape+.012*ankle),y+ny*ease,z+nz*(ease+.034*drape+.014*ankle)];
  });
  const panels=garmentPanels(actor,attrs,tailored);
  function triangles(polygon,region) {
    for(let j=1;j+1<polygon.length;j++) groups[region].push(polygon[0],polygon[j],polygon[j+1]);
  }
  const ankle=([,y])=>y-.093;
  const waist=([,y])=>y-hem;
  const neckline=([x,y,z])=>neck(x,z)-y;
  const sleeveEnd=([x])=>sleeve-Math.abs(x);
  const binding=p=>Math.min(Math.abs(p[0])<.115?neckline(p)-.009:1,
    sleeveEnd(p)-.012,crewneck?waist(p)-.018:1);
  for (let i=0;i<indices.length;i+=3) {
    const [aboveShoes]=panels.split(indices.slice(i,i+3),ankle);
    const [upper,pants]=panels.split(aboveShoes,waist);
    triangles(pants,2);
    const [belowNeck,head]=panels.split(upper,neckline);
    const [shirt,arms]=panels.split(belowNeck,sleeveEnd);
    triangles(head,0);triangles(arms,0);
    const [main,trim]=panels.split(shirt,binding);
    triangles(main,1);triangles(trim,3);
  }
  const fitted=panels.finish();
  body.primitives=groups.flatMap((indices,i)=>indices.length?[{attributes:fitted,
    material:materials[i],indices:actor.add(indices,'SCALAR',5123)}]:[]);
  const shoeMaterials=[fabric(actor,'Rubber sole',[.72,.72,.66]),
    fabric(actor,'Canvas upper',crewneck?[.077,.082,.078]:[.39,.41,.39]),fabric(actor,'Laces',[.83,.8,.74])];
  for(const side of ['l','r']) sneakers(actor,body.primitives,positions,side,shoeMaterials);
  actor.doc.scenes[0].extras={stature};
}
