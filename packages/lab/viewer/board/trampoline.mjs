import {
  trampWeave, trampTraveler, trampPanel, trampToeStrap, trampAftStrip, trampEye,
  trampSheetLimits, trampSupport, trampSpanContact, trampWeight, trampSettle
} from '../generated/earth-materials.mjs';

let materials;

function trampolineMaterials(T){
  if(materials)return materials;
  const canvas=document.createElement('canvas'),relief=document.createElement('canvas');
  const size=64;
  canvas.width=canvas.height=relief.width=relief.height=size;
  const ctx=canvas.getContext('2d'),height=relief.getContext('2d');
  const fabric=ctx.createImageData(size,size),bump=height.createImageData(size,size);
  for(let y=0;y<size;y++)for(let x=0;x<size;x++){
    const k=4*(y*size+x),pixel=trampWeave(x,y);
    fabric.data.set([pixel.red,pixel.green,pixel.blue,pixel.alpha],k);
    bump.data.set([pixel.bump,pixel.bump,pixel.bump,255],k);
  }
  ctx.putImageData(fabric,0,0);height.putImageData(bump,0,0);
  const weave=new T.CanvasTexture(canvas),fibers=new T.CanvasTexture(relief);
  for(const texture of [weave,fibers]){
    texture.wrapS=texture.wrapT=T.RepeatWrapping;
    texture.anisotropy=4;
  }
  weave.colorSpace=T.SRGBColorSpace;
  materials={
    cloth:new T.MeshPhysicalMaterial({name:'Open-weave trampoline',map:weave,bumpMap:fibers,bumpScale:.00075,
      side:T.DoubleSide,roughness:.84,sheen:.27,sheenColor:0x596174,sheenRoughness:.82,
      transparent:true,alphaTest:.07,depthWrite:false,forceSinglePass:true}),
    webbing:new T.MeshStandardMaterial({name:'Reinforced trampoline hems and webbing',color:0x25282e,roughness:.88,side:T.DoubleSide}),
    lace:new T.MeshStandardMaterial({color:0x5b5d5c,roughness:.94}),
    eyes:new T.MeshStandardMaterial({color:0xa8a295,metalness:.55,roughness:.43})
  };
  return materials;
}

export function forwardTravelerSeat(y){
  const {x,z}=trampTraveler(y);
  return {x,z};
}

const limits=trampSheetLimits(0);
const supports=Array.from({length:limits.panels},(_,i)=>trampSupport(i+1));

export function settleMainFalls(points,count,radius){
  keepFallsAboveTrampoline(points,count,radius);
  for(let pass=0;pass<limits.passes;pass++){
    let excess=0;
    for(let j=1;j<count-1;j++){
      const i=3*(pass%2?count-1-j:j);
      const {height,drop}=trampSettle(points[i-3],points[i-2],points[i-1],
        points[i],points[i+1],points[i+2],points[i+3],points[i+4],points[i+5]);
      points[i+2]=height;
      excess=Math.max(excess,drop);
    }
    keepFallsAboveTrampoline(points,count,radius);
    if(excess<limits.tolerance)break;
  }
}

export function keepFallsAboveTrampoline(points,count,radius,parabolic=false){
  const {ceiling}=trampSheetLimits(radius);
  let lift=0;
  for(let i=0;i<count-1;i++){
    const a=3*i,b=a+3;
    if(points[a+2]>=ceiling&&points[b+2]>=ceiling)continue;
    for(const {west,east,south,north,top} of supports){
      const contact=trampSpanContact(points[a],points[a+1],points[a+2],points[b],points[b+1],points[b+2],
        i,count-1,radius,Number(parabolic),west,east,south,north,top);
      points[a+2]=contact.a;
      points[b+2]=contact.b;
      lift=Math.max(lift,contact.lift);
    }
  }
  if(lift>0)for(let i=1;i<count-1;i++)points[3*i+2]+=lift*trampWeight(i,count-1).amount;
}

export function hobieTrampoline(T){
  const deck=new T.Group();
  deck.name='Laced Hobie 16 trampoline';
  const cloth=trampolineMaterials(T);
  const eyelets=[],laces=[];
  function mesh(position,index,material,uv){
    const g=new T.BufferGeometry();
    g.setAttribute('position',new T.Float32BufferAttribute(position,3));
    if(uv)g.setAttribute('uv',new T.Float32BufferAttribute(uv,2));
    g.setIndex(index);g.computeVertexNormals();
    deck.add(new T.Mesh(g,material));
  }
  function sheet(position,index,nu,nv,point,uv){
    const first=position.length/3;
    for(let i=0;i<=nu;i++)for(let j=0;j<=nv;j++){
      const {x,y,z,s,t}=point(i/nu,j/nv);
      position.push(x,y,z);
      if(uv)uv.push(s,t);
      const a=first+i*(nv+1)+j,b=a+nv+1;
      if(i<nu&&j<nv)index.push(a,b,a+1,b,b+1,a+1);
    }
  }
  const vertices=[],triangles=[],uv=[],straps=[],strapTriangles=[];
  for(const side of [-1,1]){
    sheet(vertices,triangles,18,18,(u,v)=>trampPanel(u,v,side,0,0),uv);
    sheet(straps,strapTriangles,20,1,(u,v)=>trampToeStrap(u,v,side));
    for(const hem of [-1,1])sheet(straps,strapTriangles,18,1,(u,v)=>trampPanel(u,v,side,hem,0));
    for(const hem of [-1,1])sheet(straps,strapTriangles,1,18,(u,v)=>trampPanel(u,v,side,0,hem));
  }
  sheet(vertices,triangles,3,24,trampAftStrip,uv);
  mesh(vertices,triangles,cloth.cloth,uv);
  mesh(straps,strapTriangles,cloth.webbing);

  const centres=[];
  for(let j=0;j<16;j++){
    const pair=[-1,1].map(side=>trampEye(side,j,0));
    eyelets.push(...pair);
    if(j)laces.push([centres[j-1][0],pair[1]],[centres[j-1][1],pair[0]]);
    centres.push(pair);
  }
  for(const side of [-1,1]){
    const aftEyelets=Array.from({length:10},(_,j)=>trampEye(side,j,1));
    eyelets.push(...aftEyelets);
    for(let j=0;j<aftEyelets.length-1;j++){
      const p=trampEye(side,j,2);
      eyelets.push(p);
      laces.push([p,aftEyelets[j]],[p,aftEyelets[j+1]]);
    }
  }
  const ring=new T.TorusGeometry(.010,.002,4,9);
  const eyes=new T.InstancedMesh(ring,cloth.eyes,eyelets.length);
  const transform=new T.Matrix4();
  eyelets.forEach(({x,y,z},i)=>eyes.setMatrixAt(i,transform.makeTranslation(x,y,z)));
  eyes.instanceMatrix.needsUpdate=true;deck.add(eyes);
  const laceShape=new T.CylinderGeometry(.0035,.0035,1,5,1);
  const ropes=new T.InstancedMesh(laceShape,cloth.lace,laces.length);
  const direction=new T.Vector3(),position=new T.Vector3(),scale=new T.Vector3(),rotation=new T.Quaternion();
  const up=new T.Vector3(0,1,0);
  laces.forEach(([a,b],i)=>{
    direction.subVectors(b,a);
    scale.set(1,direction.length(),1);
    rotation.setFromUnitVectors(up,direction.normalize());
    position.lerpVectors(a,b,.5);
    ropes.setMatrixAt(i,transform.compose(position,rotation,scale));
  });
  ropes.instanceMatrix.needsUpdate=true;deck.add(ropes);
  return deck;
}
