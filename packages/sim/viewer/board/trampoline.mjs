let materials;

function trampolineMaterials(T){
  if(materials)return materials;
  const canvas=document.createElement('canvas'),relief=document.createElement('canvas');
  const size=64,period=8;
  canvas.width=canvas.height=relief.width=relief.height=size;
  const ctx=canvas.getContext('2d'),height=relief.getContext('2d');
  const fabric=ctx.createImageData(size,size),bump=height.createImageData(size,size);
  const thread=(coordinate,width)=>{
    const distance=Math.abs((coordinate+.5)%period-period/2);
    return Math.max(0,Math.min(1,width+.68-distance));
  };
  for(let y=0;y<size;y++)for(let x=0;x<size;x++){
    const k=4*(y*size+x),warp=thread(x,2.35),weft=thread(y,2.10);
    const warpTop=(Math.floor(x/period)+Math.floor(y/period))%2;
    const raised=warpTop?Math.max(.73*weft,warp):Math.max(.73*warp,weft);
    const tone=39+10*raised+(warpTop?warp:-weft)*2;
    fabric.data[k]=tone;fabric.data[k+1]=tone+1;fabric.data[k+2]=tone+4;
    fabric.data[k+3]=247*(warp+weft-warp*weft);
    bump.data[k]=bump.data[k+1]=bump.data[k+2]=128+37*raised;
    bump.data[k+3]=255;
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

function beamCrown(y){
  return Math.max(0,1-(y/1.02)**2);
}

// The forward extrusion and its raised track share the same plan-view sweep.
export function forwardTravelerSeat(y){
  const crown=beamCrown(y);
  return {x:.405+.035*crown,z:.477+.033*crown};
}

const sheetSupports=[[-1.37,.39,-.99,.99,.425],[-1.475,-1.325,-1.075,1.075,.470],
  [.38,.49,-1.075,1.075,.481],[-1.43,.44,.977,1.075,.446],[-1.43,.44,-1.075,-.977,.446]];

// A free span cannot have an upward hump between two supports. A coarse
// contact sample can lift several centimetres of line on either side of a
// narrow rail. Settle that excess over the actual mesh, pinning both ends.
export function settleMainFalls(points,count,radius){
  keepFallsAboveTrampoline(points,count,radius);
  for(let pass=0;pass<16;pass++){
    let excess=0;
    for(let j=1;j<count-1;j++){
      const i=3*(pass%2?count-1-j:j);
      const left=Math.hypot(points[i]-points[i-3],points[i+1]-points[i-2]);
      const right=Math.hypot(points[i+3]-points[i],points[i+4]-points[i+1]);
      if(left+right<1e-6)continue;
      const level=(right*points[i-1]+left*points[i+5])/(left+right);
      const drop=.85*Math.max(0,points[i+2]-level);
      points[i+2]-=drop;
      excess=Math.max(excess,drop);
    }
    if(excess<.00001)break;
    keepFallsAboveTrampoline(points,count,radius);
  }
  keepFallsAboveTrampoline(points,count,radius);
}

export function keepFallsAboveTrampoline(points,count,radius,parabolic=false){
  // For a free fall, reduce sag just enough to clear the most restrictive
  // support. Interpolate the weights on the actual straight mesh segments.
  const weightAt=i=>4*i*(count-1-i)/((count-1)*(count-1));
  let lift=0;
  for(let i=0;i<count-1;i++){
    const a=3*i,b=a+3;
    if(Math.min(points[a+2],points[b+2])>=.481+radius)continue;
    for(const [xmin,xmax,ymin,ymax,top] of sheetSupports){
      const dx=points[b]-points[a],dy=points[b+1]-points[a+1];
      if(!dx&&(points[a]<xmin||points[a]>xmax)||!dy&&(points[a+1]<ymin||points[a+1]>ymax))continue;
      const x0=dx?(xmin-points[a])/dx:0,x1=dx?(xmax-points[a])/dx:1;
      const y0=dy?(ymin-points[a+1])/dy:0,y1=dy?(ymax-points[a+1])/dy:1;
      const first=Math.max(0,Math.min(x0,x1),Math.min(y0,y1));
      const last=Math.min(1,Math.max(x0,x1),Math.max(y0,y1));
      if(first>last)continue;
      for(const t of [first,last]){
        const from=i===0?0:1-t,to=i===count-2?0:t;
        const delta=top+radius-points[a+2]*(1-t)-points[b+2]*t;
        if(parabolic){
          const weight=(1-t)*weightAt(i)+t*weightAt(i+1);
          if(weight>1e-6)lift=Math.max(lift,delta/weight);
          continue;
        }
        const weight=from*from+to*to;
        if(delta>0&&weight>1e-6){
          points[a+2]+=from*delta/weight;
          points[b+2]+=to*delta/weight;
        }
      }
    }
  }
  if(lift>0)for(let i=1;i<count-1;i++)points[3*i+2]+=lift*weightAt(i);
}

export function hobieTrampoline(T){
  const deck=new T.Group();
  deck.name='Laced Hobie 16 trampoline';
  const cloth=trampolineMaterials(T);
  const rear=-1.225,edge=.996,seam=.040,sideSeat=.387;
  // The front edge feeds into the bowed crossbeam and the two outer hems feed
  // into the side rails. The aft edge and centre seam are laced under tension.
  function clothPoint(u,y){
    const crown=beamCrown(y),fore=.405+.035*crown-.049;
    const span=(Math.abs(y)-seam)/(edge-seam);
    const aft=.414+(sideSeat-.414)*span**2;
    const height=aft+u**3*(.379+.068*crown-aft);
    const sag=.024*Math.sin(Math.PI*u)*Math.sin(Math.PI*span);
    return [rear+(fore-rear)*u,y,height-sag];
  }
  const eyelets=[],laces=[];
  function mesh(position,index,material,uv){
    const g=new T.BufferGeometry();
    g.setAttribute('position',new T.Float32BufferAttribute(position,3));
    if(uv)g.setAttribute('uv',new T.Float32BufferAttribute(uv,2));
    g.setIndex(index);g.computeVertexNormals();
    deck.add(new T.Mesh(g,material));
  }
  function sheet(position,index,nu,nv,point){
    const first=position.length/3;
    for(let i=0;i<=nu;i++)for(let j=0;j<=nv;j++){
      position.push(...point(i/nu,j/nv));
      const a=first+i*(nv+1)+j,b=a+nv+1;
      if(i<nu&&j<nv)index.push(a,b,a+1,b,b+1,a+1);
    }
  }
  const vertices=[],triangles=[],uv=[],straps=[],strapTriangles=[];
  for(const side of [-1,1]){
    const minY=side===1?seam:-edge,maxY=side===1?edge:-seam;
    sheet(vertices,triangles,18,18,(u,v)=>{
      uv.push(u*19,v*9);
      return clothPoint(u,minY+(maxY-minY)*v);
    });
    sheet(straps,strapTriangles,20,1,(u,v)=>{
      const point=clothPoint(.035+.93*u,side*.40+(v-.5)*.058);
      point[2]+=.007+.039*Math.sin(Math.PI*u);
      return point;
    });
    for(const y of [minY,maxY])sheet(straps,strapTriangles,18,1,(u,v)=>{
      const inward=y===minY?1:-1;
      const point=clothPoint(u,y+.035*v*inward);
      point[2]+=.0015;
      return point;
    });
    for(const end of [0,1])sheet(straps,strapTriangles,1,18,(u,v)=>{
      const point=clothPoint(end===0?.024*u:1-.024*u,minY+(maxY-minY)*v);
      point[2]+=.0016;
      return point;
    });
  }
  // The third piece feeds into the rear crossbar and carries the aft row of
  // grommets. Its forward edge slopes down toward the two trampoline halves.
  function aftStripPoint(u,y){
    const crown=Math.max(0,1-(y/1.02)**2);
    return [-1.414+.106*u,y,.375+.035*crown+.024-.013*u];
  }
  sheet(vertices,triangles,3,24,(u,v)=>{
    uv.push(u*1.25,v*19);
    return aftStripPoint(u,edge*(2*v-1));
  });
  mesh(vertices,triangles,cloth.cloth,uv);
  mesh(straps,strapTriangles,cloth.webbing);

  const innerEye=seam+.014;
  const centres=[];
  for(let j=0;j<16;j++){
    const u=.022+.95*j/15;
    const pair=[-innerEye,innerEye].map(y=>{
      const p=clothPoint(u,y);p[2]+=.004;return p;
    });
    eyelets.push(...pair);
    if(j){laces.push([centres[j-1][0],pair[1]],[centres[j-1][1],pair[0]]);}
    centres.push(pair);
  }
  for(const side of [-1,1]){
    const aftEyelets=Array.from({length:10},(_,j)=>{
      const p=aftStripPoint(.85,side*(.069+j*.092));
      p[2]+=.004;
      return p;
    });
    eyelets.push(...aftEyelets);
    for(let j=0;j<9;j++){
      const y=side*(.115+j*.092),p=clothPoint(.011,y);p[2]+=.004;
      eyelets.push(p);
      laces.push([p,aftEyelets[j]],[p,aftEyelets[j+1]]);
    }
  }
  const ring=new T.TorusGeometry(.010,.002,4,9);
  const eyes=new T.InstancedMesh(ring,cloth.eyes,eyelets.length);
  const transform=new T.Matrix4();
  eyelets.forEach(([x,y,z],i)=>eyes.setMatrixAt(i,transform.makeTranslation(x,y,z)));
  eyes.instanceMatrix.needsUpdate=true;deck.add(eyes);
  const laceShape=new T.CylinderGeometry(.0035,.0035,1,5,1);
  const ropes=new T.InstancedMesh(laceShape,cloth.lace,laces.length);
  const direction=new T.Vector3(),position=new T.Vector3(),scale=new T.Vector3(),rotation=new T.Quaternion();
  const up=new T.Vector3(0,1,0);
  laces.forEach(([a,b],i)=>{
    direction.set(b[0]-a[0],b[1]-a[1],b[2]-a[2]);
    scale.set(1,direction.length(),1);
    rotation.setFromUnitVectors(up,direction.normalize());
    position.set((a[0]+b[0])/2,(a[1]+b[1])/2,(a[2]+b[2])/2);
    ropes.setMatrixAt(i,transform.compose(position,rotation,scale));
  });
  ropes.instanceMatrix.needsUpdate=true;deck.add(ropes);
  return deck;
}
