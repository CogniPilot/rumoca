import {keeperAttic,keeperShell,spiralStair,stairRunner} from './station-rooms.mjs';
import {chimneyBrick,firedClay,keeperFireplaces} from './keeper-fireplaces.mjs';
import {dormer,eave,mainRoofSections,roofPitch,roofRidge,wallThickness} from './station-layout.mjs';
import {decorate,interiorFinishes} from './keeper-furnishings.mjs';
import {deckReflection} from './marine-finishes.mjs';

// Dress the light station in local east, north, up coordinates. Bake the
// static joinery into a single indexed draw for each finish.
function masonry(T){
  const size=1024,canvas=document.createElement('canvas');
  canvas.width=canvas.height=size;
  const ctx=canvas.getContext('2d'),relief=canvas.cloneNode(),depth=relief.getContext('2d');
  let seed=417;
  const random=()=>((seed=Math.imul(seed,1664525)+1013904223>>>0)/4294967296);
  ctx.fillStyle='#b9a88e';ctx.fillRect(0,0,size,size);
  depth.fillStyle='#363636';depth.fillRect(0,0,size,size);
  for(let row=0;row<16;row++){
    const y=64*row,offset=-Math.floor(110*random());
    for(let x=offset;x<size+offset;){
      const width=Math.min(84+Math.floor(98*random()),size+offset-x);
      const c=115+random()*58,d=13+random()*18;
      const h=143+random()*55;
      for(const u of [x,x+size]){
        for(const [pen,ink] of [[ctx,`rgb(${c},${c-d},${c-d-16})`],[depth,`rgb(${h},${h},${h})`]]){
          pen.beginPath();pen.roundRect(u+2.1,y+2.1,Math.max(1,width-4.2),59.8,Math.min(width/3,4));
          pen.fillStyle=ink;pen.fill();
          pen.lineWidth=3;pen.strokeStyle='#22170b33';pen.stroke();
        }
      }
      x+=width;
    }
  }
  const diffuse=ctx.getImageData(0,0,size,size),bump=depth.getImageData(0,0,size,size);
  const grain=new Float32Array(size*size);
  for(const scale of [64,16,4,1]){
    const n=size/scale,field=Float32Array.from({length:n*n},()=>random()-.5);
    for(let i=0;i<grain.length;i++){
      const x=i%size/scale,y=Math.floor(i/size)/scale,a=Math.floor(x),b=Math.floor(y);
      const u=x-a,v=y-b,next=(a+1)%n,j=b*n,k=(b+1)%n*n;
      grain[i]+=((1-v)*(field[j+a]*(1-u)+field[j+next]*u)+v*(field[k+a]*(1-u)+field[k+next]*u))*38;
    }
  }
  for(let i=0;i<grain.length;i++)for(let j=0;j<3;j++){
    diffuse.data[4*i+j]+=grain[i];
    bump.data[4*i+j]+=.65*grain[i];
  }
  ctx.putImageData(diffuse,0,0);depth.putImageData(bump,0,0);
  const map=new T.CanvasTexture(canvas),bumpMap=new T.CanvasTexture(relief);
  map.colorSpace=T.SRGBColorSpace;
  for(const texture of [map,bumpMap]){
    texture.wrapS=texture.wrapT=T.RepeatWrapping;
    texture.anisotropy=8;
  }
  return new T.MeshStandardMaterial({map,bumpMap,bumpScale:.038,roughness:.89});
}

function workshop(T,root,stone,brickwork){
  const groups=new Map(),zAxis=new T.Vector3(0,0,1),v=new T.Vector3(),n=new T.Vector3();
  function add(g,material,x,y,z,rotation,wrap){
    if(!groups.has(material))groups.set(material,{p:[],n:[],uv:[],indices:[]});
    const out=groups.get(material),start=out.p.length/3;
    const {position,normal,uv}=g.attributes;
    for(let i=0;i<position.count;i++){
      v.fromBufferAttribute(position,i);n.fromBufferAttribute(normal,i);
      if(rotation){v.applyQuaternion(rotation);n.applyQuaternion(rotation);}
      out.p.push(v.x+x,v.y+y,v.z+z);out.n.push(n.x,n.y,n.z);
      if(material===stone){
        const horizontal=Math.abs(n.z)>.5;
        const u=horizontal?(v.x+x)/6:wrap?wrap[0]+uv.getX(i)*wrap[1]:(Math.abs(n.y)>Math.abs(n.x)?v.x+x:v.y+y)/6;
        out.uv.push(u,horizontal?(v.y+y)/6:(v.z+z)/5.6);
      }else if(material===brickwork){
        // Four 225 mm stretchers and eight 75 mm courses per repeat.
        const u=Math.abs(n.x)>.5?v.y+y:v.x+x;
        out.uv.push(u/.9,(Math.abs(n.z)>.5?v.y+y:v.z+z)/.6);
      }else out.uv.push(uv.getX(i),uv.getY(i));
    }
    if(g.index)for(const i of g.index.array)out.indices.push(start+i);
    else for(let i=0;i<position.count;i++)out.indices.push(start+i);
    g.dispose();
  }
  function box(m,x,y,z,w,d,h,rx=0,ry=0,rz=0){
    add(new T.BoxGeometry(w,d,h),m,x,y,z,new T.Quaternion().setFromEuler(new T.Euler(rx,ry,rz,'ZYX')));
  }
  function drum(m,x,y,z,rb,rt,height,sides=48){
    add(new T.CylinderGeometry(rt,rb,height,sides).rotateX(Math.PI/2),m,x,y,z,null,[0,2]);
  }
  function turned(m,x,y,z,profile){
    const points=profile.map(([r,h])=>new T.Vector2(r,h));
    add(new T.LatheGeometry(points,32).rotateX(Math.PI/2),m,x,y,z);
  }
  function sheet(m,x,y,z,w,d,pitch){
    add(new T.PlaneGeometry(w,d),m,x,y,z,new T.Quaternion().setFromAxisAngle(new T.Vector3(0,1,0),pitch));
  }
  function gable(m,x,depth,rise){
    const shape=new T.Shape();
    shape.moveTo(0,0).lineTo(depth,0).lineTo(depth/2,rise).closePath();
    const mesh=new T.ExtrudeGeometry(shape,{depth:wallThickness,bevelEnabled:false});
    mesh.rotateX(Math.PI/2).rotateZ(Math.PI/2);
    add(mesh,m,x,0,eave);
  }
  function towerFloor(m,x,y,radius,east){
    const half=.76,angle=Math.asin(half/radius),join=radius*Math.cos(angle);
    const shape=new T.Shape();
    shape.moveTo(east,-half).lineTo(join,-half);
    shape.absarc(0,0,radius,-angle,angle,true);
    shape.lineTo(east,half).closePath();
    add(new T.ExtrudeGeometry(shape,{depth:.06,bevelEnabled:false,curveSegments:32}),m,x,y,-.06);
  }
  function passageCap(m,x,y,z,radius,east,half,height){
    const angle=Math.asin(half/radius),join=radius*Math.cos(angle);
    const shape=new T.Shape();
    shape.moveTo(east,-half).lineTo(join,-half);
    shape.absarc(0,0,radius,-angle,angle,false);
    shape.lineTo(east,half).closePath();
    add(new T.ExtrudeGeometry(shape,{depth:height,bevelEnabled:false,curveSegments:12}),m,x,y,z);
  }
  function rod(m,a,b,r){
    const d=new T.Vector3(...b).sub(new T.Vector3(...a));
    const mid=a.map((x,i)=>(x+b[i])/2);
    add(new T.CylinderGeometry(r,r,d.length(),8).rotateX(Math.PI/2),m,...mid,
      new T.Quaternion().setFromUnitVectors(zAxis,d.normalize()));
  }
  function finish(){
    for(const [mat,{p,n,uv,indices}] of groups){
      const g=new T.BufferGeometry();
      for(const [key,array,count] of [['position',p,3],['normal',n,3],['uv',uv,2]])
        g.setAttribute(key,new T.Float32BufferAttribute(array,count));
      g.setIndex(indices);
      const mesh=new T.Mesh(g,mat);
      mesh.name='Light station '+mat.name;
      root.add(mesh);
    }
    groups.clear();
  }
  function sector(m,x,y,z,inner,outer,a,span,h){
    const shape=new T.Shape();
    shape.absarc(0,0,outer,a,a+span,false);
    shape.absarc(0,0,inner,a+span,a,true);
    shape.closePath();
    add(new T.ExtrudeGeometry(shape,{depth:h,bevelEnabled:false,curveSegments:Math.ceil(span*5)}),m,x,y,z);
  }
  function shell(m,x,y,z,rb,rt,h,gap=0,n=48,sweep=2*(Math.PI-gap)){
    const g=new T.CylinderGeometry(rt,rb,h,n,1,true,Math.PI/2+gap,sweep);
    add(g.rotateX(Math.PI/2),m,x,y,z,null,[gap/Math.PI,sweep/Math.PI]);
  }
  function cushion(mat,x,y,z,w,d,h,rx=0,ry=0){
    const g=new T.BoxGeometry(w,d,h,9,6,7),p=g.attributes.position;
    const radius=Math.min(.09,h*.4,d*.4);
    for(let i=0;i<p.count;i++){
      v.fromBufferAttribute(p,i);
      n.set(...[w,d,h].map((s,k)=>T.MathUtils.clamp(v.getComponent(k),radius-s/2,s/2-radius)));
      v.sub(n).setLength(radius).add(n);
      p.setXYZ(i,v.x,v.y,v.z);
    }
    g.computeVertexNormals();
    add(g,mat,x,y,z,new T.Quaternion().setFromEuler(new T.Euler(rx,ry,0)));
  }
  return {add,box,drum,turned,rod,finish,sector,shell,cushion,sheet,gable,towerFloor,passageCap};
}

function quarters({box,gable},m,depth,columns,foot){
  const {stone,iron,trim,roof,rib,green,oak,light,brass}=m;
  const mid=depth/2,pitch=roofPitch,ridge=roofRidge;

  box(stone,0,mid-.82,(foot-.06)/2,10.4,depth+1.98,-foot-.06);
  box(stone,0,mid-.82,-.16,10.53,depth+2.08,.18);
  box(stone,0,mid-.82,foot+.22,10.69,depth+2.23,.44);

  for(const side of [-1,1]){
    for(const z of [.16,.92])box(trim,side*4.9,-.76,z,.102,1.52,.093);
    for(let i=1;i<=9;i++)box(trim,side*4.9,-.15*i,.54,.048,.052,.74);
  }
  for(const [west,east,south,north] of mainRoofSections(depth)){
    const center=(south+north)/2, h=ridge-pitch*Math.abs(center-mid);
    const tilt=(center<mid?1:-1)*Math.atan(pitch),length=(north-south)*Math.hypot(1,pitch);
    box(roof,(west+east)/2,center,h,east-west,length,.15,tilt);
    box(oak,(west+east)/2,center,h-.098,east-west,length,.056,tilt);
    for(let i=-12;i<=12;i++)if(i*.44>west&&i*.44<east)box(rib,i*.44,center,h+.09,.031,length,.06,tilt);
  }
  // A continuous ridge over the two floors with a raking cornice on each gable.
  for(const side of [-1,1]){
    const run=mid+.39,tilt=-side*Math.atan(pitch),length=Math.hypot(run,pitch*run);
    const center=mid+side*run/2,h=ridge-run*pitch/2;
    box(trim,0,mid+side*run,ridge-run*pitch-.06,10.8,.13,.22);
    box(iron,0,mid+side*(run+.08),ridge-run*pitch-.05,10.8,.095,.095);
    for(const end of [-1,1])box(trim,end*5.36,center,h-.04,.13,length,.25,tilt);
  }
  gable(stone,-5,depth,ridge-eave);
  gable(stone,5-wallThickness,depth,ridge-eave);
  box(rib,0,mid,ridge+.07,10.87,.18,.14);
  // Window coordinates are relative to the outside face of each wall.
  function window(x,y,z,angle,shutters=true){
    const block=(mat,u,v,h,w,d,l)=>box(mat,x+u*Math.cos(angle)-v*Math.sin(angle),
      y+u*Math.sin(angle)+v*Math.cos(angle),z+h,w,d,l,0,0,angle);

    block(m.pane,0,-.064,0,1.03,.01,1.43);
    for(const s of [-1,1]){
      block(trim,.55*s,-.102,0,.084,.11,1.58);
      block(trim,0,-.118,.759*s,1.24,.16,.09);
      block(trim,.17*s,-.102,0,.023,.023,1.45);
      block(trim,0,-.102,.36*s,1.06,.025,.025);
      if(!shutters)continue;
      block(green,.833*s,-.066,0,.42,.1,1.57);
      for(let i=-8;i<=8;i++)block(green,.833*s,-.127,i*.081,.35,.04,.052);
      for(const h of [-.59,.59])block(iron,.74*s,-.15,h,.27,.035,.04);
    }
    block(trim,0,-.104,0,1.1,.056,.067);
    block(trim,0,-.164,-.843,1.4,.3,.114);
  }
  for(const z of [1.55,4.22]){
    for(const x of [-3.63,-1.23,1.23,3.63]){
      window(x,depth,z,Math.PI);
      if(z>2)window(x,0,z,0);
    }
    for(const x of [-3.65,3.65])if(z<2)window(x,0,z,0);
    for(const s of [-1,1])for(const y of [1.5,depth-1.5]){
      if(s>0||z>2)window(s*5,y,z,s*Math.PI/2);
    }
  }
  // The roof opening and the window pass through the dormer into the attic.
  for(let i=0;i<16;i++){
    const z=5.66+.13*i;
    const width=z<7?1.95:Math.max(.12,1.95-2.5*(z-7));
    if(z+.057>5.95&&z-.057<6.97){
      for(const side of [-1,1])box(trim,side*(width/4+.2575),-.025,z,width/2-.515,.13,.114);
    }else box(trim,0,-.025,z,width,.13,.114);
  }
  box(m.pane,0,-.174,6.46,1.03,.012,1.02);
  for(const s of [-1,1]){
    box(green,s*.562,-.11,6.46,.095,.14,1.19);
    box(green,0,-.11,6.46+s*.552,1.03,.14,.085);
    box(trim,s*.19,-.224,6.46,.034,.03,1.02);
    box(trim,0,-.224,6.46+s*.17,1.05,.03,.033);
    box(roof,s*.57,1.22,7.37,1.48,2.98,.12,0,s*.68);
    box(trim,s*.57,-.28,7.37,1.53,.11,.15,0,s*.68);
    box(trim,s*dormer.halfWidth,dormer.back/2,6.32,.12,dormer.back,1.48);
  }
  box(trim,0,-.19,5.83,1.34,.22,.09);
  for(const s of [-1,1]){
    box(trim,s*.7,-.11,1.22,.15,.23,2.44);
    box(iron,s*1.05,-.18,1.9,.22,.22,.43);
    box(light,s*1.05,-.21,1.9,.18,.21,.32);
    box(green,s*.67,.54,1.15,.074,.63,2.30);
    for(const z of [.39,1.03,1.77])box(oak,s*.628,.54,z,.025,.47,.51);
    box(brass,s*.576,.77,1.07,.097,.055,.09);
  }
  box(trim,0,-.12,2.39,1.63,.32,.18);
  // Covered seaward veranda with brackets, handrails and an open central bay.
  box(roof,0,-.95,2.93,10.76,2.22,.115,.22);
  for(let i=-12;i<=12;i++)box(rib,i*.44,-.95,3.002,.031,2.22,.045,.22);
  box(trim,0,-2,2.63,10.8,.15,.21);
  box(trim,0,-1.52,2.63,10.24,.18,.21);
  for(const x of columns){
    box(trim,x,-1.52,1.37,.148,.148,2.74);
    box(trim,x,-1.52,.26,.22,.22,.52);
    box(trim,x,-1.52,2.44,.26,.23,.19);
    box(trim,x,-1.07,2.49,.094,1.28,.11,.72);
  }
  for(const s of [-1,1]){
    for(const z of [.16,.92])box(trim,s*3.02,-1.52,z,3.78,.102,.093);
    for(let i=0;i<23;i++)box(trim,s*(1.27+i*.157),-1.52,.54,.048,.052,.74);
    box(iron,s*5.08,.06,2.6,.084,.091,5.35);
  }
}
function towerWindows(radius){
  const windows=[];
  for(let level=0;level<3;level++)for(let direction=0;direction<4;direction++){
    if(level===0&&direction===0)continue;
    const height=2.23+level*3, r=radius-(height-.62)*.082;
    windows.push({height,r,angle:direction*Math.PI/2,half:Math.asin(.32/r)});
  }
  return windows;
}

function towerMasonry(shell,stone,x,y,radius,windows){
  const tau=Math.PI*2, doorHalf=.317, doorTop=2.42;
  const openings=[{angle:0,half:doorHalf,bottom:.62,top:doorTop},
    ...windows.map(({angle,half,height})=>({angle,half,bottom:height-.49,top:height+.49}))];
  const levels=[...new Set([.62,10.16,...openings.flatMap(({bottom,top})=>[bottom,top])])].sort((a,b)=>a-b);
  const cuts=[...new Set([0,tau,...openings.flatMap(({angle,half})=>[
    (angle-half+tau)%tau,(angle+half)%tau])])].sort((a,b)=>a-b);
  const outer=height=>radius-(height-.62)*.082;
  for(let i=1;i<levels.length;i++){
    const lo=levels[i-1],hi=levels[i],mid=(lo+hi)/2;
    for(let j=1;j<cuts.length;j++){
      const angle=cuts[j-1],sweep=cuts[j]-angle,center=angle+sweep/2;
      if(openings.some(o=>mid>o.bottom&&mid<o.top&&Math.abs(Math.atan2(
        Math.sin(center-o.angle),Math.cos(center-o.angle)))<o.half))continue;
      shell(stone,x,y,mid,outer(lo),outer(hi),hi-lo,angle,Math.ceil(sweep*12),sweep);
    }
  }
}

function tower({box,rod,drum,shell,towerFloor,passageCap},m,x,y,radius,foot){
  const {stone,iron,trim,green,lens,brass,lantern}=m;
  const tau=Math.PI*2;
  const ring=(mat,z,base,top,h,n)=>drum(mat,x,y,z,base,top,h,n);
  const polar=(r,a,h)=>[x+r*Math.cos(a),y+r*Math.sin(a),h];
  ring(stone,(foot-.06)/2,radius+.33,radius+.33,-foot-.06);
  ring(stone,foot+.35,radius+.55,radius+.45,.70);
  ring(stone,-.14,radius+.41,radius+.41,.2);
  shell(stone,x,y,.31,radius+.33,radius,.62,.30);
  const windows=towerWindows(radius);
  towerMasonry(shell,stone,x,y,radius,windows);
  for(const h of [1,4,7,9.97]){
    const r=radius-(h-.62)*.082;
    shell(stone,x,y,h,r+.085,r+.054,.155,h<2?.31:0);
  }
  for(const {height,r,angle:a} of windows){
    const panel=(mat,u,v,w,b,d,c)=>box(mat,...polar(r+v,a,height+w).map((p,k)=>
      k===0?p-u*Math.sin(a):k===1?p+u*Math.cos(a):p),b,d,c,-.082,0,a+Math.PI/2);
    panel(m.pane,0,.078,0,.63,.012,.99);
    panel(trim,0,.122,0,.05,.045,1.03);
    panel(trim,0,.122,0,.63,.045,.056);
    for(const s of [-1,1]){
      panel(iron,s*.348,.057,0,.095,.105,1.11);
      panel(iron,0,.057,s*.518,.63,.105,.07);
      panel(trim,0,.088,s*.58,.88,.2,.10);
      panel(green,s*.5,.026,0,.27,.084,1.09);
    }
  }
  for(let i=0;i<16;i++){
    const a=tau*i/16;
    rod(iron,polar(1.7,a,9.55),polar(2.22,a,10.23),.079);
    rod(iron,polar(2.26,a,10.33),polar(2.26,a,11.39),.034);
    for(const h of [10.64,10.97,11.34])
      rod(iron,polar(2.26,a,h),polar(2.26,a+tau/16,h),.025);
  }
  shell(iron,x,y,10.16,1.95,2.38,.23,0,32);
  shell(iron,x,y,10.335,2.4,2.4,.15,0,32);
  shell(iron,x,y,10.86,1.55,1.55,.93,0,12);
  shell(iron,x,y,11.35,1.58,1.58,.115,0,12);
  shell(lantern,x,y,12.16,1.55,1.55,1.56,0,12);
  for(let i=0;i<12;i++){
    const a=tau*i/12;
    rod(iron,polar(1.55,a,11.34),polar(1.55,a,13),.046);
    rod(iron,polar(1.55,a,12.24),polar(1.55,a+tau/12,12.24),.019);
    rod(iron,polar(1.57,a,13.03),polar(.21,a,13.82),.038);
  }
  ring(brass,11.61,.4,.24,.57);
  for(let i=-7;i<=7;i++){
    const r=.526-.0027*i*i;
    ring(lens,12.18+i*.066,r,r-.044,.066,32);
  }
  for(const z of [11.66,12.7])ring(brass,z,.49,.49,.09);
  ring(iron,12.99,1.58,1.58,.17,12);
  ring(iron,13.425,1.58,.18,.79,12);
  ring(iron,13.92,.21,.15,.26);
  ring(brass,14.08,.152,.152,.16);
  ring(iron,14.54,.055,.026,.98);
  // The passage joins the keeper's west wall above the sand.
  box(stone,x+2.55,y,(foot-.06)/2,1.45,2.02,-foot-.06);
  towerFloor(stone,x,y,radius+.33,wallThickness-5-x);
  passageCap(stone,x,y,2.395,radius-(2.395-.62)*.082,3.275,1.01,.18);
  for(const sign of [-1,1])box(stone,x+2.59,y+sign*.88,1.2,1.27,.24,2.4);
  passageCap(m.roof,x,y,2.575,radius-(2.575-.62)*.082,3.335,1.15,.18);
}

export function lightStation(T,station,skyMap){
  const {porch,north,deck,tower:[east,northing],radius}=station;
  const cx=(porch.west+porch.east)/2,cy=porch.back;
  const group=new T.Group();
  group.name='Lighthouse and keeper quarters';
  group.position.set(cx,cy,deck);
  const finish=(color,roughness=.64,metalness=0)=>new T.MeshStandardMaterial({color,roughness,metalness});
  const m={stone:masonry(T),trim:finish(0xefe8d3),green:finish(0x2d5a4d),iron:finish(0x20272e,.43,.43),
    oak:finish(0x614331),brick:finish(0x934c38),roof:finish(0x983c32,.57,.18),rib:finish(0xb35642,.49,.26),
    brass:finish(0xc2904a,.32,.62),light:finish(0xffe4a4),
    lantern:new T.MeshStandardMaterial({color:0x9db6ca,metalness:.36,roughness:.19,transparent:true,opacity:.28,depthWrite:false}),
    lens:finish(0xffefc9,.22)};
  Object.assign(m,interiorFinishes(T,finish),{
    chimneyBrick:chimneyBrick(T),clay:firedClay(T),soot:finish(0x29231f,.99),
    coping:finish(0x9b9180,.95),flashing:finish(0x53595a,.72,.35),
  });
  m.stone.side=m.iron.side=m.lantern.side=T.DoubleSide;
  for(const [key,mat] of Object.entries(m))mat.name=key;
  for(const mat of [m.lantern,m.iron,m.brass])deckReflection(mat,skyMap);
  const tools=workshop(T,group,m.stone,m.chimneyBrick);
  quarters(tools,m,north-cy,station.columns,station.footing-deck);
  keeperFireplaces(tools,m,north-cy);
  tower(tools,m,east-cx,northing-cy,radius,station.footing-deck);
  keeperShell(tools,m,north-cy,[-3.63,-1.23,1.23,3.63]);
  tools.add(stairRunner(T),m.stairCarpet,0,0,0);
  keeperAttic(tools,m,north-cy);
  spiralStair(tools,m,east-cx,northing-cy);
  decorate(T,group,tools,m,east-cx,northing-cy);
  tools.finish();
  const vane=new T.Group();
  vane.name="Lighthouse wind vane";
  vane.position.set(east-cx,northing-cy,14.7);
  const rotor=workshop(T,vane,m.stone);
  rotor.rod(m.iron,[-.58,0,0],[.58,0,0],.028);
  rotor.box(m.brass,.46,0,.06,.28,.05,.25);
  rotor.finish();
  group.add(vane);
  const bulb=new T.Vector3(east,northing,deck+12.18);
  const beam=new T.SpotLight(0xffedbe,0,110,.093,.69,1.25);
  beam.position.copy(bulb).sub(group.position);
  const porchLamp=new T.SpotLight(0xffc780,0,5,1.15,.44,1.7);
  porchLamp.position.set(0,-.86,2.28);
  porchLamp.target.position.set(0,-.37,.32);
  group.add(beam,beam.target,porchLamp,porchLamp.target);
  const glow=beaconGlow(T);
  glow.position.copy(beam.position);
  group.add(glow);
  function update(time,sun,camera){
    const dark=1-T.MathUtils.smoothstep(sun,-.10,.06);
    const a=time*Math.PI/5,dx=Math.cos(a),dy=Math.sin(a);
    const bearing=Math.atan2(camera.y-northing,camera.x-east);
    const flash=Math.pow(Math.max(0,Math.cos(bearing-a)),112);
    beam.target.position.copy(beam.position).add(new T.Vector3(dx,dy,-.07));
    beam.intensity=dark*720;
    porchLamp.intensity=dark*4.6;
    glow.visible=dark>.001;
    glow.rotation.z=a;
    glow.material.uniforms.strength.value=dark*(.22+.4*flash);
    m.lens.emissive.setRGB(1,.83,.52).multiplyScalar(.34+dark*(1.5+12*flash));
    m.light.emissive.setRGB(1,.54,.21).multiplyScalar(2*dark);
  }
  function dispose(){
    group.removeFromParent();
    for(const node of vane.children)node.geometry.dispose();
    for(const node of group.children)node.geometry?.dispose();
    m.stone.bumpMap.dispose();
    for(const mat of Object.values(m)){mat.map?.dispose();mat.dispose();}
    for(const node of group.children)if(node.isLight)node.dispose();
    glow.material.dispose();

  }
  return {group,vane,update,dispose,beacon:beam};
}

// Optical scattering along the rotating lamp axis. Orient the cross-section
// towards the eye, using the same origin and pitch as the incident light.
function beaconGlow(T){
  const material=new T.ShaderMaterial({
    transparent:true,depthWrite:false,blending:T.AdditiveBlending,side:T.DoubleSide,
    uniforms:{strength:{value:0}},
    vertexShader:`
      varying vec2 coord;
      void main(){
        vec3 origin=modelViewMatrix[3].xyz;
        vec3 axis=mat3(modelViewMatrix)*vec3(1.,0.,-.07);
        vec3 side=cross(axis,origin);
        side/=max(length(side),.0001);
        float distance=uv.x*68.;
        coord=vec2(distance,2.*uv.y-1.);
        vec3 p=origin+axis*distance+side*coord.y*(.52+.069*distance);
        gl_Position=projectionMatrix*vec4(p,1.);
      }`,
    fragmentShader:`
      varying vec2 coord;
      uniform float strength;
      void main(){
        float haze=exp(-4.8*coord.y*coord.y-.062*coord.x)*(1.-smoothstep(45.,68.,coord.x));
        gl_FragColor=vec4(1.,.91,.68,haze*strength);
      }`
  });
  material.forceSinglePass=true;
  const mesh=new T.Mesh(new T.PlaneGeometry(1,1),material);
  mesh.frustumCulled=false;
  return mesh;
}
