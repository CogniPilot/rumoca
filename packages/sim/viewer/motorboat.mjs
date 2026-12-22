import {compartmentWater} from './compartment-water.mjs';
import {boatAnchorView} from './boat-anchor.mjs';
import {liftMechanism,liftX,hingeY,davitReach,tipZ,bridleHeight} from './stern-lift.mjs';
import {showInLowWaterCapture} from './render-layers.mjs';
import {sonarMount} from './cruiser-sonar-view.mjs';
import {loadVehicleShell,vehicleShell} from './vehicle-assets.mjs';

const cruiserModel='sundancer-320';
export function preloadSundancer(){return loadVehicleShell(cruiserModel);}

// Shore.cruiserVertices uses these same hull dimensions and 21° bottom face.
// Body frame is bow +X, port +Y, up +Z.
const hullSections=[[-3.74,1.22,.80,-.49],[-3.53,1.38,.82,-.56],[-2.75,1.55,.87,-.67],
  [-1.55,1.615,.92,-.73],[-.20,1.61,.96,-.76],[1.05,1.55,1.02,-.72],[2.10,1.42,1.11,-.61],
  [2.85,1.29,1.17,-.55],[3.52,1.11,1.22,-.45],[4.30,.83,1.27,-.25],[4.94,.51,1.31,.02],[5.48,.015,1.35,.32]];
const hullPlating=[[1,1],[.972,.65],[.85,.23],[0,0]];
const deadriseTangent=Math.tan(21*Math.PI/180),CHINE=.23;
const bowX=hullSections.at(-1)[0],sternX=hullSections[0][0];
const stemRake=x=>1.18*Math.max(0,(x-1.5)/(bowX-1.5))**2;
const transomCurve=x=>.14*Math.max(0,(-3.39-x)/.35);
const chineHeight=(half,keel)=>keel+.85*half*deadriseTangent;
const interpolate=(a,b,t)=>a+(b-a)*t;
function hullSection(x){
  const index=hullSections.findIndex((row,i)=>i&&row[0]>=x);
  if(index<0)return hullSections.at(-1);
  const prev=hullSections[index-1],next=hullSections[index];
  const t=Math.max(0,(x-prev[0])/(next[0]-prev[0]));
  return [x,...prev.slice(1).map((value,j)=>interpolate(value,next[j+1],t))];
}
function hullPoint([x,half,top,keel],side,fraction,t){
  const chine=chineHeight(half,keel);
  return [x-stemRake(x)*(1-t)+transomCurve(x)*fraction*fraction,side*half*fraction,
    t<CHINE?interpolate(keel,chine,t/CHINE):interpolate(chine,top,(t-CHINE)/(1-CHINE))];
}
function bottomFixture(station,fraction,clearance){
  const [x,y,z]=hullPoint(hullSection(station),1,fraction,CHINE*fraction/.85);
  return [x,y,z-clearance];
}
// Lens faces are set just below the bottom plating.
export const hullLamps=[-1,1].flatMap(side=>[
  [-3.58,.63],[-2.75,.65],[-.20,.63],[1.59,.57],[3.66,.44]
].map(([station,fraction])=>{
  const [x,y,z]=bottomFixture(station,fraction,.023);return [x,side*y,z];
}));
const [bowLensX,bowLensY,bowLensZ]=bottomFixture(3.82,.24,.034);
const [sideLensX,sideLensY,sideLensZ]=bottomFixture(-.38,.79,.048);
export const cruiserUnderwaterViews={
  motorBow:[[bowLensX,-bowLensY,bowLensZ],[8.63,-bowLensY,-2.901]],
  // The stern lens sits on centreline between the two drives.
  motorStern:[[-3.805,.03,-.426],[-9.98,.03,-3.02]],
  motorPort:[[sideLensX,sideLensY,sideLensZ],[-.38,7.4,-3.20]],
  motorStarboard:[[sideLensX,-sideLensY,sideLensZ],[-.38,-7.4,-3.20]],
  motorKeel:[[.45,0,-.88],[.45,0,-2],[1,0,0]]
};
// Overlapping underwater illumination from the twin lamp rows.
export const hullGlowLobes=[-1,1].flatMap(side=>[
  {center:[-3.02,side*.90,-.86],radius:[1.52,1.36,.95],weight:.61},
  {center:[-.70,side*.99,-.95],radius:[1.55,1.29,.96],weight:.34},
  {center:[2.00,side*.79,-.76],radius:[1.46,1.16,.82],weight:.27}
]);
// Opaque surfaces that block the searchlight. Each has z=base+slope*x.
const deckPanels=[
  [2.22,0,-2.01,1.19,1.22,1.06],[2.43,-.44,1.79,2.9,1.07,.78],
  [.953,.079,1.18,2.85,1.52,1.19],[1.003,.064,2.85,4.30,1.19,.75],
  [.99,.065,4.30,5.48,.75,.01],[.54,0,-3.70,1.18,1.06,1.12],[.203,0,-4.53,-3.57,1.04,1.24]
];
function deckHit(origin,d,range){
  let distance=range;
  for(const [base,slope,x0,x1,w0,w1] of deckPanels){
    const denom=d.z-slope*d.x;
    if(Math.abs(denom)<.0001)continue;
    const t=(base+slope*origin.x-origin.z)/denom;
    if(t<=0||t>=distance)continue;
    const x=origin.x+t*d.x;
    if(x>=x0&&x<=x1&&Math.abs(origin.y+t*d.y)<w0+(w1-w0)*(x-x0)/(x1-x0))distance=t;
  }
  return distance;
}
const glslFloat=n=>Number.isInteger(n)?n.toFixed(1):String(n);
// Use an inset of the same stations as the render hull to exclude the
// exterior water surface from the sealed hull and recessed cockpit.
export const cruiserHullGLSL=`
 uniform vec2 cruiserTilt[5];uniform int cruiserCount;uniform vec4 cruiserPose[5],cruiserAim[5];
 vec3 cruiserLocal(vec3 surface,vec4 pose,vec2 tilt){
   vec2 forward=vec2(cos(pose.w),sin(pose.w)),delta=surface.xy-pose.xy;
   vec2 horizontal=vec2(dot(delta,forward),dot(delta,vec2(-forward.y,forward.x)));
   float dz=surface.z-pose.z;
   float unpitchedZ=sin(tilt.y)*horizontal.x+cos(tilt.y)*dz;
   return vec3(cos(tilt.y)*horizontal.x-sin(tilt.y)*dz,
               cos(tilt.x)*horizontal.y+sin(tilt.x)*unpitchedZ,
               -sin(tilt.x)*horizontal.y+cos(tilt.x)*unpitchedZ);
 }
 vec3 cruiserSectionAt(float station){
   ${hullSections.slice(1).map(([end,...right],i)=>{
     const [start,...left]=hullSections[i];
     return `${i?'else ':''}if(station<=${glslFloat(end)})return mix(vec3(${left.map(glslFloat).join(',')}),vec3(${right.map(glslFloat).join(',')}),clamp((station-(${glslFloat(start)}))/${glslFloat(end-start)},0.,1.));`;
   }).join('\n')}
   return vec3(.015,1.35,.32);
 }
 float cruiserHeightFraction(float z,vec3 section){
   float chine=section.z+.85*section.x*${glslFloat(deadriseTangent)};
   if(z<chine)return ${CHINE}*(z-section.z)/(chine-section.z);
   return ${CHINE}+${1-CHINE}*(z-chine)/(section.y-chine);
 }
 float cruiserStemX(float station,float z,vec3 section){
   float rake=1.18*pow(max(0.,(station-1.5)/${bowX-1.5}),2.);
   return station-rake*(1.-clamp(cruiserHeightFraction(z,section),0.,1.));
 }
 float cruiserHalfFraction(float t){
   if(t<.23)return .85*t/.23;
   if(t<.65)return mix(.85,.972,(t-.23)/.42);
   return mix(.972,1.,(t-.65)/.35);
 }
 // Intersect the view ray with the platform in the moving hull frame.
 // A shallow wash should still show the opaque deck beneath the surface.
 float platformWash(vec3 p,vec3 eye,inout float bendLimit){
   if(eye.z<=.02)return 1.;
   float path=(p.z-.205)/eye.z;
   if(path<0.||path>.72)return 1.;
   vec2 hit=p.xy-path*eye.xy;
   vec2 edge=abs(hit+vec2(4.14,0.))-vec2(.47,1.27);
   float margin=.16-length(max(edge,0.))-min(max(edge.x,edge.y),0.);
   // Limit refraction across the silhouette. The adjacent depth
   // texel may contain open water many metres below the platform.
   float nearEdge=(1.-smoothstep(.06,.31,abs(margin)))*(1.-smoothstep(.42,.72,path));
   bendLimit=min(bendLimit,1.-nearEdge);
   float cover=smoothstep(-.012,.045,margin);
   return mix(1.,.08+.92*smoothstep(.01,.72,path),cover);
 }
 bool cruiserWaterExcluded(vec3 world,vec3 eye,inout float opacity,inout float bendLimit){
   for(int i=0;i<5;i++){
     if(i>=cruiserCount)break;
     vec4 pose=cruiserPose[i];
     vec2 d=world.xy-pose.xy;
     if(dot(d,d)>34.)continue;
     vec3 p=cruiserLocal(world,pose,cruiserTilt[i]);
     if(p.x< -2.8&&p.z>.205&&p.z<.925&&abs(p.y)<2.2){
       vec3 view=cruiserLocal(eye,vec4(0.,0.,0.,pose.w),cruiserTilt[i]);
       opacity=min(opacity,platformWash(p,view,bendLimit));
     }
     if(p.x < ${sternX} || p.x > ${bowX} || abs(p.y)>1.62 || p.z < -.77 || p.z > 1.36)continue;
     float station=p.x;
     if(p.x>1.5){
       if(p.x>=cruiserStemX(${bowX},p.z,cruiserSectionAt(${bowX}))-.006)continue;
       float lo=p.x,hi=${bowX};
       for(int stepIndex=0;stepIndex<8;stepIndex++){
         float mid=(lo+hi)*.5;
         if(cruiserStemX(mid,p.z,cruiserSectionAt(mid))<p.x)lo=mid;
         else hi=mid;
       }
       station=(lo+hi)*.5;
     }
     vec3 section=cruiserSectionAt(station);
     float transom=${sternX}+.14*pow(min(1.,abs(p.y)/1.22),2.);
     if(p.x<transom+.004 || p.z<=section.z || p.z>=section.y+.025)continue;
     float width=section.x*cruiserHalfFraction(cruiserHeightFraction(p.z,section));
     if(abs(p.y)<width-.018)return true;
   }
   return false;
 }`;
export const cruiserBeamGLSL=`
 bool crossesDeck(vec3 origin,vec3 delta,float base,float slope,vec2 ends,vec2 widths){
   float denom=delta.z-slope*delta.x;
   if(abs(denom)<.0001)return false;
   float t=(base+slope*origin.x-origin.z)/denom;
   if(t<=0.||t>=.999)return false;
   vec2 hit=origin.xy+t*delta.xy;
   return hit.x>=ends.x&&hit.x<=ends.y&&abs(hit.y)<mix(widths.x,widths.y,(hit.x-ends.x)/(ends.y-ends.x));
 }
 bool cruiserBlocksBeam(vec3 origin,vec3 point){
   vec3 d=point-origin;
   return ${deckPanels.map(([base,slope,x0,x1,w0,w1])=>
     `crossesDeck(origin,d,${glslFloat(base)},${glslFloat(slope)},vec2(${glslFloat(x0)},${glslFloat(x1)}),vec2(${glslFloat(w0)},${glslFloat(w1)}))`).join('||')};
 }`;

// The cruiser projection stores the first deck hit rather than a colour cookie.
// Compare in the standard material lighting path so the deck still receives
// light up to that surface, while the beam and geometry beyond it stay dark.
function installSearchlightDepth(T){
  const original='directLight.color = inSpotLightMap ? directLight.color * spotColor.rgb : directLight.color;';
  if(!T.ShaderChunk.lights_fragment_begin.includes(original))return;
  T.ShaderChunk.lights_fragment_begin=T.ShaderChunk.lights_fragment_begin.replace(original,`
    if(inSpotLightMap){
      if(spotColor.a>.0015&&spotColor.a<.006){
        float blocker=48.*dot(spotColor.rg,vec2(65280.,255.))/65535.;
        directLight.color*=1.-smoothstep(blocker+.035,blocker+.10,length(spotLight.position-geometryPosition));
      }else directLight.color*=spotColor.rgb;
    }`);
}
const defaultDriveGeometry=[.40,.58,-3.74,-.84,.37];
function foilLoft(T,sections,point){
  const samples=18,positions=[],indices=[];
  for(let section=0;section<sections;section++){
    for(let index=0;index<samples;index++){
      const angle=2*Math.PI*index/samples;
      const u=.5*(1-Math.cos(angle));
      const thickness=5*(.2969*Math.sqrt(u)-.126*u-.3516*u*u+.2843*u**3-.1036*u**4);
      positions.push(...point(section,u,Math.sign(Math.sin(angle))*thickness));
    }
  }
  for(let section=0;section<sections-1;section++)for(let index=0;index<samples;index++){
    const a=section*samples+index,b=section*samples+(index+1)%samples;
    indices.push(a,b,a+samples,b,b+samples,a+samples);
  }
  for(let i=1;i<samples-1;i++){
    const tip=(sections-1)*samples;
    indices.push(0,i+1,i,tip,tip+i,tip+i+1);
  }
  const geometry=new T.BufferGeometry();
  geometry.setAttribute('position',new T.Float32BufferAttribute(positions,3));
  geometry.setIndex(indices);
  geometry.computeVertexNormals();
  return geometry;
}
function cruiserDrive(T,group,geometry,collectPart,addBatch){
  const [diameter,halfSpacing,transom,shaftZ,axleOffset]=geometry?.length===5?geometry:defaultDriveGeometry;
  const cast=new T.MeshStandardMaterial({color:0x1f2529,metalness:.31,roughness:.44,side:T.DoubleSide});
  const rubber=new T.MeshStandardMaterial({color:0x252727,roughness:.78});
  const steel=new T.MeshStandardMaterial({color:0x9ea8aa,metalness:.65,roughness:.29});
  const propellerMetal=new T.MeshStandardMaterial({color:0xb1b7ba,metalness:.77,roughness:.31,side:T.DoubleSide});
  const propellers=[],drives=[],tabs=[],firstFixture=group.children.length;
  const v3=(x,y,z)=>new T.Vector3(x,y,z);
  function mesh(parent,geometry,material,position){
    const item=new T.Mesh(geometry,material);
    if(position)item.position.set(...position);
    parent.add(item);return item;
  }
  function rod(parent,start,end,radius,material){
    const a=v3(...start),delta=v3(...end).sub(a);
    const item=mesh(parent,new T.CylinderGeometry(radius,radius,delta.length(),12),material);
    item.position.copy(a).addScaledVector(delta,.5);
    item.quaternion.setFromUnitVectors(v3(0,1,0),delta.normalize());
    return item;
  }
  const hubGeometry=new T.LatheGeometry(
    [[-.066,.023],[-.052,.039],[.040,.046],[.054,.026]].map(([x,r])=>new T.Vector2(r,x)),18);
  const radius=diameter/2;
  // Adjustable propeller planes straddle the single effective disk used by
  // TwinSterndrive. The leading and trailing propellers counter-rotate.
  const bladeGeometries=[1,-1].map(hand=>foilLoft(T,17,(row,u,t)=>{
    const v=row/16,r=radius*(.22+.78*v),width=radius*(.15+.97*v)*Math.sqrt(1.012-v*v);
    const beta=Math.atan(.94*diameter/(2*Math.PI*r)),chord=(.43-u)*width;
    const normal=.18*width*t,theta=hand*(-.50*v*v+(Math.cos(beta)*chord-Math.sin(beta)*normal)/r);
    return [Math.sin(beta)*chord+Math.cos(beta)*normal-.10*radius*v*v,r*Math.cos(theta),r*Math.sin(theta)];
  }));
  for(const [side,name] of [[1,'Port'],[-1,'Starboard']]){
    const y=side*halfSpacing;
    mesh(group,new T.BoxGeometry(.15,.30,.43),cast,[transom+.015,y,-.085]);
    rod(group,[transom-.073,y,-.166],[transom+.006,y,-.166],.116,rubber);
    for(const dx of [-.066,-.045,-.024]){
      const rib=mesh(group,new T.TorusGeometry(.107,.009,6,16),rubber,[transom+dx,y,-.166]);
      rib.rotation.y=Math.PI/2;
    }
    for(const dy of [-.113,.113])for(const z of [-.234,.075]){
      const fastener=mesh(group,new T.CylinderGeometry(.016,.016,.021,6),steel,[transom-.068,y+dy,z]);
      fastener.rotation.z=Math.PI/2;
    }
    const hinge=new T.Group();
    hinge.name=name+' trim tab';hinge.position.set(transom,.97*side,-.12);
    hinge.rotation.x=side*T.MathUtils.degToRad(21);group.add(hinge);tabs.push(hinge);
    mesh(hinge,new T.BoxGeometry(.28,.375,.012),steel,[-.14,0,0]);
    const drive=new T.Group();drive.name=name+' sterndrive';drive.position.set(transom,y,shaftZ);
    drive.userData.physicsJoint={axis:[0,0,1],label:name+' sterndrive steering axis'};
    group.add(drive);drives.push(drive);

    const stations=[
      [-.148,-axleOffset+.068,.104,.032],[-.06,-axleOffset+.061,.218,.068],
      [.03,-axleOffset+.085,.258,.095],[.24,-axleOffset+.111,.291,.090],
      [.43,-axleOffset+.119,.318,.101],[.66,-axleOffset+.147,.324,.118],
      [.762,-axleOffset+.169,.262,.110],[.842,-axleOffset+.174,.220,.082]
    ];
    mesh(drive,foilLoft(T,stations.length,(row,u,t)=>{
      const [z,x,chord,half]=stations[row];
      return [x+(.54-u)*chord,half*t,z];
    }),cast);
    mesh(drive,new T.BoxGeometry(.414,.312,.025),cast,[-axleOffset+.080,0,.252]);
    mesh(drive,new T.BoxGeometry(.306,.241,.020),cast,[-axleOffset+.094,0,.445]);
    rod(drive,[-axleOffset-.071,0,0],[-axleOffset+.139,0,0],.042,cast);
    for(const sign of [-1,1]){
      rod(drive,[-.017,sign*.135,.565],[-axleOffset+.122,sign*.105,.428],.017,steel);
      rod(drive,[-axleOffset+.160,sign*.114,.454],[-.011,sign*.138,.575],.031,cast);
    }
    const disk=new T.Group();
    disk.name=name+' propeller disk';disk.position.set(-axleOffset,0,0);drive.add(disk);
    for(const [index,direction] of [[0,1],[1,-1]]){
      const rotor=new T.Group();
      rotor.name=name+(index?' aft propeller':' forward propeller');
      rotor.position.x=index?-.047:.037;
      rotor.scale.setScalar(index?.91:1);
      if(index)rotor.rotation.x=Math.PI/3;
      rotor.userData.physicsJoint={axis:[1,0,0],label:rotor.name};
      disk.add(rotor);propellers.push({rotor,direction,index:side===1?0:1});
      const hub=mesh(rotor,hubGeometry,propellerMetal);hub.rotation.z=-Math.PI/2;
      for(let i=0;i<3;i++){
        mesh(rotor,bladeGeometries[index],propellerMetal).rotation.x=2*Math.PI*i/3;
      }
    }
  }
  // Keep each drive pivot and propeller shaft independent while batching
  // their rigid fittings for repeated fleet views.
  const discarded=new Set();
  function batchFixtures(parent,fixtures){
    const materials=new Map();
    for(const item of fixtures.filter(child=>child.isMesh)){
      item.updateMatrix();
      collectPart(item.geometry.clone(),0xffffff,item.matrix,item.material,materials);
      discarded.add(item.geometry);item.removeFromParent();
    }
    for(const [material,batch] of materials)showInLowWaterCapture(addBatch(parent,material,batch));
  }
  batchFixtures(group,group.children.slice(firstFixture));
  for(const drive of drives)batchFixtures(drive,drive.children);
  for(const {rotor} of propellers)batchFixtures(rotor,rotor.children);
  for(const geometry of discarded)geometry.dispose();
  return {propellers,drives,tabs};
}

function portHoist(T,hull,{fittings,collectPart,addBatch,metal,steel}){
  const {box,rod}=fittings(),alloy=0xb3bdbf,paint=0x48565c,rubber=0x293130,lineColor=0x75878b;
  // A bolted socket and an exterior doubler share the port gunwale frame.
  box(liftX,hingeY,.817,.23,.195,.034,paint);
  box(liftX,1.271,.68,.19,.032,.26,paint,new T.Euler(-.055,0,0));
  for(const dx of [-.075,.075]){
    for(const dy of [-.06,.06])rod([liftX+dx,hingeY+dy,.831],[liftX+dx,hingeY+dy,.846],.012,steel);
    for(const z of [.59,.76])rod([liftX+dx,1.264,z],[liftX+dx,1.293,z],.012,steel);
  }
  rod([liftX,hingeY,.831],[liftX,hingeY,1.84],.051,alloy);
  for(const z of [.864,1.45,1.80])rod([liftX,hingeY,z],[liftX,hingeY,z+.034],.069,paint);
  // Two padded crossbearers span the engine hatch on four cockpit sole feet.
  for(const x of [liftX-.265,liftX+.215]){
    box(x,.0175,.611,.065,.905,.032,alloy);
    box(x,.13,.6335,.060,.325,.013,rubber);
    for(const y of [-.408,.443]){
      box(x,y,.565,.09,.065,.06,paint);
      box(x,y,.541,.11,.085,.012,alloy);
    }
  }
  const jib=new T.Group(),bins=new Map();
  jib.name='Slewing davit jib';jib.position.set(liftX,hingeY,0);hull.add(jib);
  const ax=new T.Vector3(0,1,0);
  function part(geometry,color,pos,q){
    const matrix=new T.Matrix4().compose(new T.Vector3(...pos),q??new T.Quaternion(),new T.Vector3(1,1,1));
    collectPart(geometry,color,matrix,metal,bins);
  }
  function tube(from,to,width,depth,color){
    const a=new T.Vector3(...from),b=new T.Vector3(...to),delta=b.clone().sub(a);
    part(new T.BoxGeometry(width,delta.length(),depth),color,a.lerp(b,.5).toArray(),
      new T.Quaternion().setFromUnitVectors(ax,delta.normalize()));
  }
  function wheel(x,y,z,r,length,color){
    part(new T.CylinderGeometry(r,r,length,20),color,[x,y,z],new T.Quaternion().setFromAxisAngle(new T.Vector3(0,0,1),Math.PI/2));
  }
  tube([0,0,1.84],[0,davitReach,tipZ],.073,.09,alloy);
  tube([0,0,1.48],[0,.64,2.01],.055,.060,paint);
  for(const x of [-.044,.044])tube([x,.97,2.075],[x,1.075,2.135],.018,.10,paint);
  wheel(0,davitReach,tipZ,.055,.062,paint);wheel(.053,davitReach,tipZ,.014,.022,steel);
  // The line winds onto a transverse drum and passes up the jib to the head sheave.
  for(const x of [-.066,.066])tube([x,-.035,1.48],[x,-.035,1.65],.018,.10,paint);
  wheel(0,-.04,1.615,.056,.12,paint);
  for(let i=-4;i<=4;i++)wheel(.011*i,-.04,1.615,.059,.011,lineColor);
  for(const x of [-.065,.065])wheel(x,-.04,1.615,.071,.014,alloy);
  tube([.072,-.04,1.615],[.072,-.12,1.565],.013,.014,paint);
  wheel(.10,-.12,1.565,.012,.057,rubber);
  tube([0,-.07,1.657],[0,-.035,1.88],.006,.006,lineColor);
  tube([0,-.035,1.88],[0,1.038,2.171],.006,.006,lineColor);
  for(const [mat,batch] of bins)showInLowWaterCapture(addBatch(jib,mat,batch));

  const ropeMat=new T.MeshStandardMaterial({color:lineColor,roughness:.6,metalness:.2});
  const segments=8,line=new T.InstancedMesh(new T.CylinderGeometry(.0045,.0045,1,6),ropeMat,segments);
  line.name='Davit winch line';line.frustumCulled=false;hull.add(showInLowWaterCapture(line));
  // The electromagnet face is the solver attachment point, with the cable
  // entering the potted coil through its insulated gland on top.
  const magnet=new T.Group();magnet.name='Davit electromagnet';hull.add(magnet);
  const bright=new T.MeshStandardMaterial({color:0xaab7b6,roughness:.38,metalness:.5});
  const coil=new T.MeshStandardMaterial({color:0x39484f,roughness:.62,metalness:.25});
  function disc(name,radius,height,z,material){
    const mesh=new T.Mesh(new T.CylinderGeometry(radius,radius,height,20),material);
    mesh.name=name;mesh.rotation.x=Math.PI/2;mesh.position.z=z;magnet.add(mesh);
  }
  disc('Magnet landing face',.0335,.003,.0015,bright);
  disc('Potted magnet winding',.034,.028,.017,coil);
  disc('Magnet cover',.029,.004,.033,bright);
  disc('Cable strain relief',.007,.014,.042,coil);
  const magnetLight=new T.MeshStandardMaterial({color:0x27312b,emissive:0x37c565,emissiveIntensity:0});
  disc('Magnet energized indicator',.006,.002,.036,magnetLight);magnet.children.at(-1).position.x=.016;
  // Folding hook keeper stands on the forward saddle when the empty cable is parked.
  const keeper=new T.Group();keeper.name='Folding magnet keeper';
  const parked=liftMechanism(1);
  keeper.position.set(liftX+.215,parked.padY,.645);
  const socket=new T.Vector3(-.215,0,parked.padZ+bridleHeight-.645);
  const stalk=new T.Mesh(new T.CylinderGeometry(.006,.009,socket.length(),7),bright);
  stalk.position.copy(socket).multiplyScalar(.5);
  stalk.quaternion.setFromUnitVectors(ax,socket.clone().normalize());
  const clip=new T.Mesh(new T.CylinderGeometry(.030,.02,.005,12),bright);
  clip.rotation.x=Math.PI/2;clip.position.copy(socket);clip.position.z-=.0025;
  keeper.add(stalk,clip);hull.add(keeper);
  const tip=new T.Vector3(),load=new T.Vector3(),bulge=new T.Vector3(),v=new T.Vector3(),a=new T.Vector3(),b=new T.Vector3();
  const section=new T.Object3D(),inverse=new T.Quaternion(),origin=new T.Vector3(),frame=new T.Euler(0,0,0,'ZYX');
  const localUp=new T.Vector3(),cableEnd=new T.Vector3(),upAxis=new T.Vector3(0,0,1);
  function setLift(level,cable,carrier,occupied=false,riderPose,goal=level){
    const m=liftMechanism(level);jib.rotation.z=m.slew;hull.userData.portLiftLevel=level;
    let paid=m.paid;
    if(cable?.length===8&&carrier){
      inverse.setFromEuler(frame.set(carrier.heel,carrier.pitch,carrier.yaw,'ZYX')).invert();
      origin.set(carrier.x,carrier.y,carrier.z);
      tip.fromArray(cable).sub(origin).applyQuaternion(inverse);
      load.fromArray(cable,3).sub(origin).applyQuaternion(inverse);paid=cable[6];
      if(riderPose?.length===15)localUp.fromArray(riderPose,9).applyQuaternion(inverse).normalize();
      else localUp.copy(upAxis);
    }else{
      localUp.copy(upAxis);tip.set(m.padX,m.padY,tipZ);load.set(m.padX,m.padY,m.padZ+bridleHeight);
    }
    keeper.visible=!occupied&&level>.995&&Math.hypot(load.x-parked.padX,load.y-parked.padY,load.z-parked.padZ-bridleHeight)<.04;
    magnetLight.emissiveIntensity=occupied&&(level<.99999||goal===0)?1.2:0;
    magnet.position.copy(load);magnet.quaternion.setFromUnitVectors(upAxis,localUp);
    cableEnd.copy(load).addScaledVector(localUp,.049);a.copy(tip);
    const chord=tip.distanceTo(load),sag=Math.min(.16,Math.sqrt(Math.max(0,paid-chord)*Math.max(.02,chord)*.375));
    // Sag perpendicular to a sloped span; a nearly vertical slack fall bows
    // away from the hull. A taut span reduces to exactly its two endpoints.
    v.copy(load).sub(tip).normalize();bulge.set(0,0,-1).addScaledVector(v,v.z);
    if(bulge.lengthSq()<.01)bulge.set(0,1,0);
    bulge.normalize().multiplyScalar(sag);
    for(let i=0;i<segments;i++){
      const f=(i+1)/segments;b.lerpVectors(tip,cableEnd,f).addScaledVector(bulge,4*f*(1-f));
      section.position.copy(a).lerp(b,.5);v.subVectors(b,a);section.scale.set(1,v.length(),1);
      section.quaternion.setFromUnitVectors(ax,v.normalize());section.updateMatrix();
      line.setMatrixAt(i,section.matrix);a.copy(b);
    }
    line.instanceMatrix.needsUpdate=true;
  }
  setLift(1);return setLift;
}

export function cabinCruiser(T,sonarCanvas,chartCanvas,driveGeometry,interior=vehicleShell(cruiserModel)){
  // Keep local light counts fixed so toggle changes are uniform updates.
  // Remote cruisers add lights only when they actually illuminate the scene.
  const fixedLightCount=Boolean(sonarCanvas);
  function switchFixture(fixture,on){
    fixture.userData.ratedIntensity??=fixture.intensity;
    fixture.visible=fixedLightCount||on;
    fixture.intensity=on?fixture.userData.ratedIntensity:0;
  }
  const group=new T.Group();group.name='Sea Ray Sundancer 320';group.rotation.order='ZYX';
  const trim=0x253b40,steel=0xb8c9c8;
  const solid=new T.MeshStandardMaterial({vertexColors:true,side:T.DoubleSide,roughness:.62}),
    metal=new T.MeshStandardMaterial({vertexColors:true,side:T.DoubleSide,roughness:.33,metalness:.35});
  let sky;
  function deckReflection(finish){
    finish.customProgramCacheKey=()=>finish.type+(sky?'-cruiser-sky':'-cruiser');
    finish.onBeforeCompile=shader=>{
      if(!sky)return;
      shader.uniforms.deckSky=sky;
      shader.fragmentShader='uniform sampler2D deckSky;\n'+shader.fragmentShader.replace('#include <opaque_fragment>',`
        vec3 ray=normalize(vViewPosition);
        vec3 r=inverseTransformDirection(reflect(-ray,normal),viewMatrix);
        float fresnel=pow(1.-clamp(dot(ray,normal),0.,1.),5.);
        vec2 coord=vec2(.5+atan(r.y,r.x)/6.2831853,(asin(clamp(r.z,0.,1.))+.09)/1.66079633);
        vec3 skyLight=textureLod(deckSky,coord,3.).rgb;
        vec3 incident=mix(skyLight*vec3(.08,.24,.34),skyLight,smoothstep(-.14,.11,r.z));
        vec3 steel=mix(incident,vec3(dot(incident,vec3(.2126,.7152,.0722))),.62);
        outgoingLight+=incident*(.028+.28*fresnel)+steel*metalnessFactor*.68;
        #include <opaque_fragment>`);
    };
  }
  deckReflection(metal);deckReflection(solid);
  function reflectGlass(glazing,hullWindow){
    glazing.customProgramCacheKey=()=>sky?(hullWindow?'cruiser-acrylic':'cruiser-glass-sky'):'cruiser-glass';
    glazing.onBeforeCompile=shader=>{
      if(!sky)return;
      shader.uniforms.windowSky=sky;
      shader.fragmentShader='uniform sampler2D windowSky;\n'+shader.fragmentShader.replace('#include <opaque_fragment>',`
        vec3 eye=normalize(vViewPosition);
        vec3 r=inverseTransformDirection(reflect(-eye,normal),viewMatrix);
        float edge=pow(1.-abs(dot(eye,normal)),4.);
        vec2 uvSky=vec2(.5+atan(r.y,r.x)/6.2831853,(asin(clamp(r.z,0.,1.))+.09)/1.66079633);
        vec3 reflected=textureLod(windowSky,uvSky,1.5).rgb*mix(vec3(.10,.28,.32),vec3(1.),smoothstep(-.06,.09,r.z));
        outgoingLight=mix(outgoingLight,reflected,${hullWindow?'(.09+.73*edge)':'.36+.60*edge'});
        ${hullWindow?'if(!gl_FrontFacing)diffuseColor.a*=.30;':''}
        diffuseColor.a+=.47*edge;
        #include <opaque_fragment>`);
    };
  }
  // Use warm reflected light under the valances instead of exposing the
  // cabin metalwork directly to the open sea reflection.
  function cabinReflection(finish){
    finish.customProgramCacheKey=()=>'sundancer-interior';
    finish.onBeforeCompile=shader=>{
      shader.vertexShader='varying vec3 room;\n'+shader.vertexShader.replace('#include <begin_vertex>',
        '#include <begin_vertex>\n room=vec3(position.x,-position.z,position.y);');
      shader.fragmentShader='varying vec3 room;\n'+shader.fragmentShader.replace('#include <opaque_fragment>',`
        float wall=min(3.55-room.x,.822-abs(room.y));
        float strip=exp(-abs(room.z-.34)*16.)*smoothstep(.22,.53,abs(room.y)+max(0.,room.x-2.96));
        float lightWell=exp(-12.*abs(room.z-.685))*smoothstep(.34,.68,abs(room.y));
        float toe=smoothstep(.225,.39,room.z);
        float facing=clamp(dot(normal,normalize(vViewPosition)),0.,1.);
        float sheen=.09+.43*pow(abs(sin(8.*facing)),3.);
        vec3 tint=vec3(1.,.89,.78);
        vec3 bounce=diffuseColor.rgb*(.295+.14*toe+.25*lightWell+.24*smoothstep(.0,.4,wall));
        vec3 trim=vec3(.028,.022,.016)*strip;
        outgoingLight+=tint*(bounce*(1.-metalnessFactor)+metalnessFactor*sheen)+trim;
        #include <opaque_fragment>`);
    };
  }
  function setSkyReflection(uniform){sky=uniform;}
  const panelCentres=[-2.56,-.25,2.10,-2.56,-.25,2.10];
  const damage=panelCentres.map(x=>({
    condition:{value:100},radius:{value:0},centre:{value:new T.Vector2(x,-.30)},
  }));
  function hullFinish({condition,radius,centre},index,source){
    const material=new T.MeshPhysicalMaterial({vertexColors:true,side:T.DoubleSide,
      roughness:.34,clearcoat:.64,clearcoatRoughness:.22});
    material.name='Hull panel '+(index+1);
    if(source){
      material.map=source.map;
      material.normalMap=source.normalMap;
      material.roughnessMap=source.roughnessMap;
    }
    material.onBeforeCompile=shader=>{
      if(sky){
        shader.uniforms.gelcoatSky=sky;
        shader.fragmentShader='uniform sampler2D gelcoatSky;\n'+shader.fragmentShader.replace('#include <opaque_fragment>',`
          // Sample the same sky as the sea. Downward reflections pick up
          // blue-green water light, attenuated by surface wear.
          vec3 viewRay=normalize(vViewPosition);
          vec3 reflectionDir=inverseTransformDirection(reflect(-viewRay,normal),viewMatrix);
          float grazing=pow(1.-clamp(dot(viewRay,normal),0.,1.),5.);
          vec2 skyUV=vec2(atan(reflectionDir.y,reflectionDir.x)/6.2831853+.5,
            (asin(clamp(reflectionDir.z,0.,1.))+.09)/1.66079633);
          vec3 skyLight=textureLod(gelcoatSky,skyUV,4.).rgb;
          vec3 seaLight=skyLight*vec3(.085,.21,.28);
          vec3 environment=mix(seaLight,skyLight,smoothstep(-.33,.18,reflectionDir.z));
          outgoingLight+=environment*(.055+.50*grazing)*(1.-roughFibreglass);
          #include <opaque_fragment>`);
      }
      shader.uniforms.panelCondition=condition;
      shader.uniforms.holeRadius=radius;
      shader.uniforms.holeCentre=centre;
      shader.uniforms.fractureSeed={value:5.23+index*13.61};
      shader.vertexShader='varying vec3 hullPoint;\n'+shader.vertexShader.replace('#include <begin_vertex>',
        '#include <begin_vertex>\n hullPoint='+(source?'vec3(position.x,-position.z,position.y)':'position')+';');
      shader.fragmentShader=`varying vec3 hullPoint;
        uniform float panelCondition,holeRadius,fractureSeed;
        uniform vec2 holeCentre;
        float hashFracture(float x){return fract(sin(x*43.853)*2517.31);}
      `+shader.fragmentShader.replace('#include <color_fragment>',`
          #include <color_fragment>
          float wear=clamp(1.-panelCondition/100.,0.,1.);
          float roughFibreglass=0.;
          diffuseColor.rgb*=mix(vec3(1.),vec3(.75,.69,.57),wear*.42);
          if(holeRadius>.002){
            vec2 rel=hullPoint.xz-holeCentre;
            float range=length(rel);
            if(range<holeRadius*1.4+.14){
              float angle=atan(rel.y,rel.x);
              float sector=24.*(angle/6.283185307+.5);
              float tooth=hashFracture(mod(floor(sector),24.)+fractureSeed);
              float next=hashFracture(mod(floor(sector)+1.,24.)+fractureSeed);
              float torn=mix(tooth,next,fract(sector))-.5;
              float subSector=sector*3.+fractureSeed;
              float splinter=(1.-abs(2.*fract(subSector)-1.))
                *hashFracture(mod(floor(subSector),72.)+fractureSeed);
              float edge=holeRadius*(1.+.112*sin(3.*angle+fractureSeed)
                +.076*cos(7.*angle-fractureSeed)+.28*torn+.047*splinter);
              float lip=range-edge;
              if(lip<0.)discard;

              // The innermost strip is dark wet resin. The torn laminate
              // outside it catches light in short radial strands.
              float width=clamp(holeRadius*.57,.023,.074)*mix(.65,1.2,tooth);
              float chip=1.-smoothstep(.62*width,width,lip);
              float layer=smoothstep(.002,.22*width,lip);
              float grainSlot=floor(sector*12.+fractureSeed);
              float strand=hashFracture(grainSlot+tooth*17.);
              vec2 chips=floor(hullPoint.xz*420.);
              float speckle=hashFracture(dot(chips,vec2(3.31,11.9))+fractureSeed);
              float fibers=(.14+.60*smoothstep(.39,.75,strand)+.26*speckle)
                *(1.-smoothstep(.36*width,.98*width,lip));
              float wetSide=.52+.48*smoothstep(-.9,.72,cos(angle+.77));
              vec3 resin=vec3(.049,.041,.031)*wetSide;
              vec3 laminate=mix(vec3(.30,.238,.163),vec3(.88,.82,.69),fibers);
              diffuseColor.rgb=mix(diffuseColor.rgb,mix(resin,laminate,layer),chip);

              // Thin cracks spread into the gelcoat past the exposed layers.
              float crackCount=31.*(angle/6.283185307+.5);
              float crackId=floor(crackCount);
              float fleck=hashFracture(crackId+fractureSeed*2.);
              float crackLine=abs(fract(crackCount+fleck*.41+lip*(.72-fleck))- .46);
              float crackMask=(1.-smoothstep(.018,.056,crackLine))
                *(1.-smoothstep(width,width+.10*fleck,lip))*step(.59,fleck);
              diffuseColor.rgb*=1.-.41*crackMask;
              roughFibreglass=max(chip,.56*crackMask);
            }
          }
        `).replace('#include <roughnessmap_fragment>',
          '#include <roughnessmap_fragment>\n roughnessFactor=mix(roughnessFactor,.96,roughFibreglass);');
    };
    return material;
  }
  const panelMaterials=damage.map((state,index)=>hullFinish(state,index));
  // Dynamic fixtures share their finish and hull damage state.
  const batches=new Map(),v3=(x,y,z)=>new T.Vector3(x,y,z);
  function collectPart(geometry,color,matrix,material,collection){
    geometry.applyMatrix4(matrix);
    let batch=collection.get(material);
    if(!batch){
      batch={attributes:{position:[],normal:[],color:[]},indices:[]};
      if(material.map)batch.attributes.uv=[];
      collection.set(material,batch);
    }
    const positions=geometry.attributes.position,offset=batch.attributes.position.length/3;
    const rgb=new T.Color(color);
    for(const [name,data] of Object.entries(batch.attributes)){
      if(name==='color'){
        for(let i=0;i<positions.count;i++)data.push(rgb.r,rgb.g,rgb.b);
      }else{
        const source=geometry.attributes[name];
        for(let i=0;i<source.array.length;i++)data.push(source.array[i]);
      }
    }
    const index=geometry.index;
    for(let i=0;i<(index?.count??positions.count);i++)batch.indices.push(offset+(index?index.getX(i):i));
    geometry.dispose();
  }
  function addBatch(parent,material,batch){
    const geometry=new T.BufferGeometry();
    for(const [name,data] of Object.entries(batch.attributes))
      geometry.setAttribute(name,new T.Float32BufferAttribute(data,name==='uv'?2:3));
    geometry.setIndex(batch.indices);
    const mesh=new T.Mesh(geometry,material);
    parent.add(mesh);
    return mesh;
  }
  function fittings(frame){
    function part(geometry,color,pos,rot,scale,material=solid){
      const matrix=new T.Matrix4().compose(v3(...(pos??[0,0,0])),
        new T.Quaternion().setFromEuler(rot??new T.Euler()),v3(...(scale??[1,1,1])));
      if(frame)matrix.premultiply(frame);
      collectPart(geometry,color,matrix,material,batches);
    }
    function box(x,y,z,l,w,h,color,rotation){
      part(new T.BoxGeometry(l,w,h),color,[x,y,z],rotation);
    }
    function rod(a,b,r,color,material=metal){
      const start=v3(...a),end=v3(...b),dir=end.clone().sub(start);
      const rot=new T.Euler().setFromQuaternion(new T.Quaternion().setFromUnitVectors(v3(0,1,0),dir.clone().normalize()));
      part(new T.CylinderGeometry(r,r,dir.length(),8),color,start.lerp(end,.5).toArray(),rot,null,material);
    }
    return {part,box,rod};
  }
  const {part,box,rod}=fittings();
  // The shell cache owns the geometry and maps. Reflection uniforms and
  // damage vary per vessel, so only the material instances are local.
  const finishes=new Map();
  const node=name=>interior.getObjectByName(name);
  interior.name='Sundancer 320';
  interior.traverse(mesh=>{
    showInLowWaterCapture(mesh);
    if(!mesh.isMesh)return;
    const source=mesh.material;
    const panel=/^Panel([1-6])$/.exec(mesh.name);
    if(panel){
      const index=Number(panel[1])-1;
      mesh.material=hullFinish(damage[index],index,source);
      finishes.set(mesh.name,mesh.material);
      return;
    }
    const below=mesh.parent.name==='Interior';
    const key=source.uuid+(below?'-inside':'');
    if(!finishes.has(key)){
      const local=source.clone();
      if(source.transparent)reflectGlass(local,mesh.name==='HullWindows');
      else if(!source.emissive.getHex()){
        if(below)cabinReflection(local);
        else deckReflection(local);
      }
      finishes.set(key,local);
    }
    mesh.material=finishes.get(key);
  });
  group.add(interior);
  function pad(x,y,z,l,w,h,color,material=solid){
    part(new T.SphereGeometry(1,16,10),color,[x,y,z],null,[l,w,h],material);
  }
  // Flood surfaces and sensor mounts follow the collision hull stations.
  const stations=hullSections.flatMap(([x],index)=>{
    if(index===hullSections.length-1)return [x];
    const next=hullSections[index+1][0],segments=Math.ceil((next-x)/.20);
    return Array.from({length:segments},(_,i)=>interpolate(x,next,i/segments));
  });
  const sections=stations.map(x=>{
    const dimensions=hullSection(x),[,w,top,k]=dimensions;
    return {x,w,top,k,point:(side,f,t)=>hullPoint(dimensions,side,f,t)};
  });
  function heightFraction(section,z){
    const {w,top,k}=section,chine=chineHeight(w,k);
    return T.MathUtils.clamp(z<chine?CHINE*(z-k)/(chine-k):CHINE+(1-CHINE)*(z-chine)/(top-chine),0,1);
  }
  function beamFraction(t){
    if(t<CHINE)return .85*t/CHINE;
    if(t<.65)return interpolate(.85,.972,(t-CHINE)/(.65-CHINE));
    return interpolate(.972,1,(t-.65)/.35);
  }
  const splits=[0,sections.findIndex(k=>k.x>=-1.40),sections.findIndex(k=>k.x>=.95),sections.length-1];
  const [sonarX,sonarY,sonarZ]=sonarMount;
  const [, , , sonarKeel]=hullSection(sonarX);
  rod([sonarX,sonarY,sonarKeel+.02],[sonarX-.04,sonarY,sonarZ+.024],.058,trim);
  pad(sonarX-.06,sonarY,sonarZ+.029,.17,.095,.047,trim);

  const setLift=portHoist(T,group,{fittings,collectPart,addBatch,metal,steel});
  const {propellers,drives,tabs}=cruiserDrive(T,group,driveGeometry,collectPart,addBatch);
  const fixed=(geometry,color,parent=group,basic=false)=>{
    const material=basic?new T.MeshBasicMaterial({color}):new T.MeshStandardMaterial({color,roughness:.44});
    const m=new T.Mesh(geometry,material);parent.add(m);return m;
  };
  const steeringWheel=node('Steering_wheel_pivot');
  const throttleLevers=['port','starboard'].map(side=>node('Throttle_'+side+'_pivot'));
  const wheelAxis=v3(-.981625,.190822,0).normalize();
  const helmTravel=T.MathUtils.degToRad(150),leverTravel=T.MathUtils.degToRad(32);
  const neutral=T.MathUtils.degToRad(28);
  function setSteeringWheel(rudderAngle){
    steeringWheel.quaternion.setFromAxisAngle(wheelAxis,T.MathUtils.clamp(-rudderAngle/.52,-1,1)*helmTravel);
  }
  function setHelmControls(portThrottle,rudderAngle,starboardThrottle=portThrottle){
    const portTravel=T.MathUtils.clamp(portThrottle,-1,1)*leverTravel;
    const starboardTravel=T.MathUtils.clamp(starboardThrottle,-1,1)*leverTravel;
    throttleLevers[0].rotation.z=neutral-portTravel;
    throttleLevers[1].rotation.z=neutral-starboardTravel;
    setSteeringWheel(rudderAngle);
  }
  setHelmControls(0,0);
  const cabin=new T.Group();cabin.name='Forward cabin';group.add(cabin);
  const cabinObjects=new Map();
  let electricalPower=true;
  function cabinPart(g,color,position,parent=cabin,basic=false){
    const piece=fixed(g,color,parent,basic);
    piece.position.set(...position);return piece;
  }
  const deckObjects=new Map(),helmIndicators=new Map(),wiperPivots=[];
  deckObjects.set('cabin',node('Companionway'));
  for(const [i,id] of ['search','underwater','wipers','anchor','bilge'].entries()){
    const mount=new T.Group();
    mount.name=id+' switch';mount.position.set(-.034,-.448+i*.074,1.272);group.add(mount);
    cabinPart(new T.BoxGeometry(.020,.066,.061),0x293d40,[0,0,0],mount);
    const rocker=cabinPart(new T.BoxGeometry(.016,.043,.038),id==='bilge'?0x8a4631:0x5b6765,[-.014,0,0],mount);
    const light=cabinPart(new T.BoxGeometry(.009,.022,.009),0x61726a,[-.024,0,.012],mount);
    if(id==='bilge'&&sonarCanvas){
      const labelCanvas=document.createElement('canvas');labelCanvas.width=128;labelCanvas.height=36;
      const ctx=labelCanvas.getContext('2d');
      ctx.fillStyle='#253230';ctx.fillRect(0,0,128,36);
      ctx.font='bold 27px sans-serif';ctx.textAlign='center';ctx.textBaseline='middle';
      ctx.fillStyle='#f1ede0';ctx.fillText('BILGE',64,20);
      const labelTexture=new T.CanvasTexture(labelCanvas);labelTexture.colorSpace=T.SRGBColorSpace;
      const label=cabinPart(new T.PlaneGeometry(.062,.018),0xffffff,[-.022,0,-.042],mount);
      label.material.map=labelTexture;
      label.rotation.set(Math.PI/2,0,-Math.PI/2,'ZXY');
    }
    helmIndicators.set(id,{rocker,light});deckObjects.set(id,mount);
  }
  function setHelmSwitch(id,on){
    const {rocker,light}=helmIndicators.get(id);
    rocker.rotation.y=on?.23:-.23;
    light.material.emissive.setHex(on&&electricalPower?0x44e7a9:0);
    light.material.emissiveIntensity=on&&electricalPower?.85:0;
  }
  const gate=node('Walkthrough');
  deckObjects.set('windshield',gate);
  gate.add(node('PortWiper'));
  for(const marker of [node('StarboardWiper'),node('PortWiper')]){
    const mount=new T.Group();
    mount.rotation.x=-Math.PI/2;
    marker.add(mount);
    cabinPart(new T.CylinderGeometry(.031,.031,.025,14),trim,[0,0,0],mount).rotation.x=Math.PI/2;
    const pivot=new T.Group();pivot.name='Windshield wiper';mount.add(pivot);wiperPivots.push(pivot);
    cabinPart(new T.BoxGeometry(.012,.24,.015),trim,[0,.122,.014],pivot);
    cabinPart(new T.BoxGeometry(.020,.31,.015),0x121416,[.018,.287,.005],pivot);
  }
  function setWiper(angle){for(const pivot of wiperPivots)pivot.rotation.z=angle-.68;}
  setWiper(0);
  let opening=false;
  function toggleWindshield(){opening=!opening;}
  function slideWindshield(dt){
    // Local -Z in glTF is port in the simulation.
    gate.position.z=T.MathUtils.damp(gate.position.z,opening?.685:0,9,dt);
  }
  const setAnchor=boatAnchorView(T,group);
  // Intersect the rendered plating triangles so fittings and joinery follow
  // both the narrowing bow in plan and the V of the lower hull in section.
  const plating=sections
    .map(section=>hullPlating.map(([f,t])=>v3(...section.point(1,f,t))));
  const mouldRay=new T.Ray(v3(0,2,0),v3(0,-1,0)),mouldHit=v3(0,0,0);
  function hullHalfBeam(x,z){
    mouldRay.origin.set(x,2,z);
    for(let i=1;i<plating.length;i++){
      const aft=plating[i-1],forward=plating[i];
      if(x<aft.at(-1).x||x>forward[0].x)continue;
      for(let j=1;j<aft.length;j++){
        if(mouldRay.intersectTriangle(aft[j-1],forward[j-1],aft[j],false,mouldHit)||
           mouldRay.intersectTriangle(aft[j],forward[j-1],forward[j],false,mouldHit))return mouldHit.y;
      }
    }
    return 0;
  }
  const cabinAft=1.19,cabinFore=3.68,cabinSole=.23,cabinInset=.052;
  const cabinRoof=x=>Math.min(1.064,.963+.118*(x-cabinAft));
  const innerBeam=(x,z)=>hullHalfBeam(x,z)-cabinInset;
  const media=node('Screen');
  const display=cabinPart(new T.BoxGeometry(.006,.022,.004),0x4a5457,[3.471,0,.686]);
  cabinObjects.set('radio',media);
  const dome=new T.Group();dome.name='Cabin lamp';dome.position.set(1.972,.065,cabinRoof(1.972)-.02);cabin.add(dome);
  const bezelCabin=cabinPart(new T.CylinderGeometry(.12,.126,.032,32),0x9d8e71,[0,0,0],dome);
  bezelCabin.rotation.x=Math.PI/2;
  const filament=cabinPart(new T.SphereGeometry(1,24,12),0xbdb69d,[0,0,-.022],dome);
  filament.scale.set(.106,.106,.040);
  const cabinLamp=new T.PointLight(0xffdfbc,1.9,2.6,2);
  cabinLamp.name='Cabin lamp emitter';cabinLamp.position.copy(dome.position);cabinLamp.position.z-=.14;
  switchFixture(cabinLamp,false);cabin.add(cabinLamp);
  cabinObjects.set('light',dome);
  function setCabinLight(on){
    on=on&&electricalPower;
    switchFixture(cabinLamp,on);filament.material.emissive.setHex(on?0xffc77a:0);filament.material.emissiveIntensity=on?.8:0;
  }
  function setRadio(on){display.material.emissive.setHex(on&&electricalPower?0x6dcc91:0);}
  // In the accelerating hull frame gravity and inertia drive flow along
  // both axes. The Modelica reservoirs own all boarding and discharge.
  const localUp=new T.Vector3(),inversePose=new T.Quaternion();
  let lastPoolTime,previousSpeed,previousSway,forward=0,starboard=0,slopeX=0,slopeY=0;
  function poolForcing(time,speed=0,drives){
    const dt=time-lastPoolTime,sway=drives?.[7]??0,yawRate=drives?.[8]??0;
    const surge=Math.sqrt(Math.max(0,speed*speed-sway*sway))*Math.sign(drives?.[0]??1);
    // The hull uses +Y to port. Express a constant world Z surface in
    // hull coordinates, using the same attitude as the rendered deck.
    localUp.set(0,0,1).applyQuaternion(inversePose.copy(group.quaternion).invert());
    slopeX=-localUp.x/Math.max(.25,localUp.z);
    slopeY=-localUp.y/Math.max(.25,localUp.z);
    const ax=dt>0&&dt<.5?(surge-previousSpeed)/dt-yawRate*sway:0;
    const ay=dt>0&&dt<.5?(sway-previousSway)/dt+yawRate*surge:0;
    forward=-T.MathUtils.clamp(ax,-9,9);
    starboard=T.MathUtils.clamp(ay,-9,9);
    lastPoolTime=time;previousSpeed=surge;previousSway=sway;
  }
  function pool(name,nx,ny,aft,fore,beam,floor,width,roof){
    const slosh=compartmentWater(nx+1,ny+1,fore-aft,2*beam);
    const g=new T.PlaneGeometry(1,1,nx,ny);
    const water=cabinPart(g,0x4c9ba6,[0,0,0],group);
    water.name=name;water.frustumCulled=false;water.visible=false;
    Object.assign(water.material,{side:T.DoubleSide,transparent:true,roughness:.15,depthWrite:false});
    // Ripples below the mesh spacing disturb the reflection where the
    // resolved flow is moving. Calm water keeps its unperturbed normal.
    const clock={value:0};
    water.material.onBeforeCompile=shader=>{
      shader.uniforms.poolTime=clock;
      const varying='varying vec4 poolFlow; varying vec3 poolX, poolY;\n';
      shader.vertexShader=varying+'attribute float poolDepth, poolSpeed;\n'+
        shader.vertexShader.replace('#include <begin_vertex>',`
          #include <begin_vertex>
          poolFlow=vec4(position.xy,poolDepth,poolSpeed);
          poolX=normalMatrix[0];poolY=normalMatrix[1];`);
      shader.fragmentShader=varying+'uniform float poolTime;\n'+shader.fragmentShader
        .replace('#include <normal_fragment_maps>',`
          #include <normal_fragment_maps>
          vec2 p=poolFlow.xy;
          vec2 ripple=vec2(.8,.6)*cos(dot(p,vec2(24.,18.))-17.1*poolTime)
                     +vec2(-.4,.7)*cos(dot(p,vec2(-22.,38.))-20.7*poolTime)
                     +vec2(.5,-.2)*cos(dot(p,vec2(64.,-26.))+26.*poolTime);
          float amplitude=.065*smoothstep(0.,.19,poolFlow.w)*smoothstep(0.,.02,poolFlow.z);
          normal=normalize(normal+amplitude*(ripple.x*poolX+ripple.y*poolY));`)
        .replace('#include <opaque_fragment>',`
          if(poolFlow.z<.0007)discard;
          float glance=1.-clamp(abs(dot(normal,normalize(vViewPosition))),0.,1.);
          float sheen=pow(glance,3.);
          outgoingLight+=vec3(.28,.46,.49)*(.026+sheen*.72);
          diffuseColor.a=mix(diffuseColor.a,.85,sheen);
          #include <opaque_fragment>`);
    };
    const points=g.attributes.position,fill=new T.BufferAttribute(new Float32Array(points.count),1);
    const motion=new T.BufferAttribute(new Float32Array(points.count),1);
    g.setAttribute('poolDepth',fill);g.setAttribute('poolSpeed',motion);
    const widths=new Float64Array(nx+1);
    function update(depth,time){
      if(depth>0){
        for(let i=0;i<=nx;i++){
          const x=interpolate(aft,fore,i/nx);
          widths[i]=width(x,Math.min(roof(x),floor+depth));
          for(let j=0;j<=ny;j++){
            const y=widths[i]*(1-2*j/ny);
            slosh.level[j*(nx+1)+i]=slopeX*(x-(aft+fore)*.5)+slopeY*y;
          }
        }
      }
      const depths=slosh.update(time,Math.max(0,depth),forward,starboard);
      water.visible=depth>.001;
      if(!water.visible)return;
      clock.value=time;
      water.material.opacity=.29+.36*(1-Math.exp(-depth*6));
      for(let i=0;i<=nx;i++){
        const x=interpolate(aft,fore,i/nx),limit=roof(x);
        for(let j=0;j<=ny;j++){
          const k=j*(nx+1)+i,initial=floor+depths[k],fraction=1-2*j/ny;
          // Follow the flared liner without tilting the waterline where
          // the side of the cabin narrows beneath the mean depth.
          const y=fraction*width(x,Math.min(limit,initial));
          const z=initial+slopeY*(y-fraction*widths[i]);
          points.setXYZ(k,x,y,Math.max(floor,Math.min(limit,z)));
          motion.setX(k,Math.hypot(slosh.u[k],slosh.v[k]));
          fill.setX(k,z>limit||depths[k]===0?0:Math.max(0,z-floor));
        }
      }
      points.needsUpdate=true;fill.needsUpdate=true;motion.needsUpdate=true;g.computeVertexNormals();
    }
    function surfaceAt(x,y){
      const i=T.MathUtils.clamp((x-aft)/(fore-aft)*nx,0,nx);
      const ix=Math.min(nx-1,Math.floor(i));
      const halfWidth=interpolate(widths[ix],widths[ix+1],i-ix)||beam;
      const j=T.MathUtils.clamp((1-y/halfWidth)*.5*ny,0,ny);
      const iy=Math.min(ny-1,Math.floor(j));
      const k=iy*(nx+1)+ix,d=slosh.depth;
      return floor+interpolate(interpolate(d[k],d[k+1],i-ix),interpolate(d[k+nx+1],d[k+nx+2],i-ix),j-iy);
    }
    return {update,surfaceAt};
  }
  const cabinPool=pool('Cabin flood surface',32,32,cabinAft,cabinFore,1.25,cabinSole,
    (x,z)=>Math.max(0,innerBeam(x,z)-.01),cabinRoof);
  const cockpitPool=pool('Cockpit flood surface',64,32,-3.59,1.16,1.085,.535,()=>1.085,()=>Infinity);
  const bowPool=pool('Bow lounge flood surface',32,24,2.72,4.69,.76,1.09,x=>.71*hullSection(x)[1],()=>Infinity);
  const runnel=cabinPart(new T.PlaneGeometry(1,1,16,8),0xade4e8,[0,0,0],group);
  runnel.name='Companionway inflow';runnel.frustumCulled=false;runnel.visible=false;
  Object.assign(runnel.material,{side:T.DoubleSide,transparent:true,opacity:.66,roughness:.14,depthWrite:false});
  let cabinWaterLevel=-.65;
  function setPools(level,bowDepth,deckDepth,flow,time){
    cabinWaterLevel=level;
    cabinPool.update(level-cabinSole,time);
    cockpitPool.update(deckDepth,time);
    bowPool.update(bowDepth,time);
    // Show the flow over the two steps even while the bilge below the
    // cabin sole is still filling. A breached hull has its own jets.
    runnel.visible=flow>.00005&&level<.55+deckDepth;
    if(!runnel.visible)return;
    const points=runnel.geometry.attributes.position;
    const spread=Math.min(1,Math.sqrt(flow/.026));
    for(let i=0;i<=16;i++){
      const u=i/16,x=1.16+.32*u;
      const z=Math.max(level,cabinSole+.004,interpolate(.55+deckDepth,.23,u));
      for(let j=0;j<=8;j++){
        const v=j/4-1,froth=.006*Math.sin(23*u-15*time+4*v);
        points.setXYZ(j*17+i,x,.454+v*(.03+.115*spread+froth),z+.01+froth);
      }
    }
    points.needsUpdate=true;runnel.geometry.computeVertexNormals();
  }
  // Intersect each bilge surface with the loft. At low fill, even the
  // centreline can be dry at the ends of a compartment.
  const bilgeSegments=32;
  function fitBilge(level,z,sign){
    const g=level.geometry,position=g.attributes.position,row=bilgeSegments+1;
    let first=row,last=-1;
    for(let j=0;j<row;j++){
      const dx=2.18*(j/bilgeSegments-.5);
      const x=level.position.x+dx,centre=z+dx*slopeX;
      if(hullHalfBeam(x,centre)<=.025)continue;
      // Find where the inclined surface intersects this side of the V.
      let beam=0,outer=.93;
      for(let n=0;n<10;n++){
        const y=(beam+outer)*.5;
        if(y<hullHalfBeam(x,centre+sign*y*slopeY)-.025)beam=y;
        else outer=y;
      }
      first=Math.min(first,j);last=j;
      position.setXYZ(sign>0?j:j+row,dx,sign*beam,dx*slopeX+sign*beam*slopeY);
      position.setXYZ(sign>0?j+row:j,dx,0,dx*slopeX);
    }
    g.setDrawRange(last>first?6*first:0,6*Math.max(0,last-first));
    position.needsUpdate=true;
    g.computeVertexNormals();
    level.position.z=z;
  }
  const floodingEffects=panelCentres.map((x,index)=>{
    const sign=index<3?1:-1,particles=new Float32Array(60*3),geometry=new T.BufferGeometry();
    geometry.setAttribute('position',new T.BufferAttribute(particles,3).setUsage(T.DynamicDrawUsage));
    const spray=new T.Points(geometry,new T.PointsMaterial({color:0x8ad4e7,size:.061,transparent:true,
      opacity:.72,depthWrite:false}));
    spray.name='Flood inflow '+(index+1);spray.frustumCulled=false;spray.visible=false;group.add(spray);
    const level=cabinPart(new T.PlaneGeometry(2.18,.94,bilgeSegments,1),0x4d9eac,[x,0,0],group);
    level.name='Bilge water '+(index+1);
    level.frustumCulled=false;
    level.material.transparent=true;level.material.opacity=.58;level.material.depthWrite=false;level.visible=false;
    return {sign,spray,particles,level};
  });
  function updateDamage(health,flood,panels,time,bowDepth=0,deckDepth=0,intoCabin,speed,drives){
    poolForcing(time,speed,drives);
    setPools(.5*(flood[13]+flood[28]),bowDepth,deckDepth,intoCabin?intoCabin[0]+intoCabin[1]:0,time);
    for(let i=0;i<floodingEffects.length;i++){
      const {sign,spray,particles,level}=floodingEffects[i],rate=flood[5*i+1],o=3*i;
      const panel=damage[i],holeArea=Math.max(0,flood[5*i+2]);
      panel.condition.value=health[i];
      panel.radius.value=Math.sqrt(holeArea/Math.PI);
      if(holeArea&&sign*panels[o+1]>0)panel.centre.value.set(panels[o],panels[o+2]);
      const z=flood[5*i+3];
      level.visible=flood[5*i]>.025&&(i%3!==2||z<cabinSole);
      if(level.visible)fitBilge(level,z,sign);
      // Companionway inflow raises the interior level without a hull jet.
      spray.visible=holeArea>0&&rate>.002&&(i%3!==2||cabinWaterLevel<cabinRoof(cabinFore));
      if(!spray.visible)continue;
      const originX=holeArea?panel.centre.value.x:panels[o],dims=hullSection(originX);
      const [,w,top,keel]=dims;
      const originZ=holeArea?panel.centre.value.y:top-.025;
      const throughHull=sign*w*beamFraction(heightFraction({w,top,k:keel},originZ));
      for(let k=0;k<60;k++){
        const u=(k/60+time*(1.0+rate*1.7))%1,splay=Math.sin(k*2.3);
        particles[3*k]=originX+splay*(.022+.20*u);
        particles[3*k+1]=throughHull-sign*.68*u;
        particles[3*k+2]=originZ+.05*u*Math.sin(k*8.2)-.47*u*u;
      }
      spray.geometry.attributes.position.needsUpdate=true;
      spray.material.opacity=Math.min(.82,.25+rate*8);
    }
  }
  // Round, flush-mounted downlights. The lens face, opaque-scene light and
  // optical scattering use the same position and boat-frame negative Z axis.
  const bezel=new T.CylinderGeometry(.081,.081,.025,16);bezel.rotateX(Math.PI/2);
  const disk=new T.CircleGeometry(.063,16);disk.rotateY(Math.PI);
  const emitters=new T.InstancedMesh(disk,new T.MeshBasicMaterial({color:0xffd38a}),hullLamps.length);
  emitters.name='Underwater downlight lenses';emitters.visible=false;group.add(emitters);
  const underwaterLamps=hullLamps.map(([x,y,z],i)=>{
    const zone=x<sections[splits[1]].x?0:x<sections[splits[2]].x?1:2;
    part(bezel.clone(),steel,[x,y,z+.015],null,null,panelMaterials[zone+(y>0?0:3)]);
    emitters.setMatrixAt(i,new T.Matrix4().makeTranslation(x,y,z));
    const flood=i===1||i===8;
    const led=new T.SpotLight(0xffc476,flood?122:62,flood?22:11,.91,.89,1.25);
    led.name='Hull downlight '+(i+1);switchFixture(led,false);
    led.userData.scatterGain=.24;led.userData.diffuseHullOnly=!flood;
    if(!flood)led.layers.set(31); // Overlapping hull glow carries these fixtures in the water.
    led.position.set(x,y,z-.002);led.target.position.set(x,y,z-1.002);
    group.add(led,led.target);return led;
  });
  bezel.dispose();
  // Bake each housing into the existing hull batches. Keep its glass just
  // behind the feed origin so the sensor can see out across its whole field.
  for(const [id,[position,target]] of Object.entries(cruiserUnderwaterViews)){
    const lensCentre=v3(...position),axis=v3(...target).sub(lensCentre).normalize();
    const behind=distance=>lensCentre.clone().addScaledVector(axis,-distance).toArray();
    if(id==='motorBow'){
      // Recess the rear of the port in the rising forefoot. Only the bezel
      // and the tapered nose protrude below the plating.
      const aft=v3(...behind(.12)),front=v3(...behind(.022));
      const shell=new T.CylinderGeometry(.037,.054,aft.distanceTo(front),16);
      shell.applyQuaternion(new T.Quaternion().setFromUnitVectors(v3(0,1,0),axis));
      part(shell,trim,aft.lerp(front,.5).toArray(),null,null,metal);
      rod(behind(.025),behind(.006),.038,steel);
      rod(behind(.006),behind(.003),.031,0x234450);
      continue;
    }
    // The side camera mounts are part of the two midship hull plates.
    const cameraMaterial=id==='motorPort'?panelMaterials[1]:
      id==='motorStarboard'?panelMaterials[4]:metal;
    if(id!=='motorKeel' && id!=='motorStern'){
      const [x,y,z]=behind(.18);
      rod([x,y,-.16],[x,y,z],.041,steel,cameraMaterial);
    }
    rod(behind(.23),behind(.022),.067,trim,cameraMaterial);
    rod(behind(.025),behind(.006),.069,steel,cameraMaterial);
    rod(behind(.006),behind(.003),.052,0x234450,cameraMaterial);
  }
  const swivel=new T.Group();swivel.name='Roof searchlight';swivel.userData.physicsJoint={axis:[0,0,1],label:'Searchlight swivel'};
  node('SearchlightPivot').getWorldPosition(swivel.position);
  group.worldToLocal(swivel.position);
  group.add(swivel);
  const housing=fixed(new T.CylinderGeometry(.116,.129,.18,18),steel,swivel);
  housing.rotation.z=-Math.PI/2;
  const lens=fixed(new T.CircleGeometry(.11,20),0xfff1c6,swivel,true);
  lens.rotation.y=Math.PI/2;lens.position.x=.096;
  const light=new T.SpotLight(0xffedcd,125,48,.21,.65,1.25);light.position.set(.097,0,0);
  light.name='Roof searchlight emitter';switchFixture(light,false);lens.visible=false;
  light.target.position.set(1,0,0);swivel.add(light,light.target);
  installSearchlightDepth(T);
  const resolution=64,depthPixels=new Uint8Array(4*resolution*resolution);
  const depthMap=new T.DataTexture(depthPixels,resolution,resolution);light.map=depthMap;light.shadow.camera.near=.055;
  const worldOrigin=new T.Vector3(),direction=new T.Vector3(),inverseBody=new T.Quaternion();
  let lastBearing,lastTilt;
  function updateSearchDepth(){
    light.updateWorldMatrix(true,false);light.target.updateWorldMatrix(true,false);
    group.getWorldQuaternion(inverseBody);light.shadow.camera.up.set(0,0,1).applyQuaternion(inverseBody);
    light.shadow.updateMatrices(light);
    if(lastBearing===swivel.rotation.z&&lastTilt===swivel.rotation.y)return;
    lastBearing=swivel.rotation.z;lastTilt=swivel.rotation.y;inverseBody.invert();
    light.getWorldPosition(worldOrigin);
    const origin=beam.material.uniforms.lensInHull.value;
    for(let y=0;y<resolution;y++)for(let x=0;x<resolution;x++){
      direction.set((2*x+1)/resolution-1,(2*y+1)/resolution-1,.5).unproject(light.shadow.camera)
        .sub(worldOrigin).normalize().applyQuaternion(inverseBody);
      const depth=Math.round(65535*deckHit(origin,direction,48)/48),k=4*(y*resolution+x);
      depthPixels[k]=depth>>8;depthPixels[k+1]=depth&255;depthPixels[k+3]=1;
    }
    depthMap.needsUpdate=true;
  }
  const beam=new T.Mesh(new T.ConeGeometry(1,1,24,1,true),new T.ShaderMaterial({transparent:true,depthWrite:false,side:T.FrontSide,
    uniforms:{beamToHull:{value:new T.Matrix4()},lensInHull:{value:new T.Vector3()}},
    vertexShader:'uniform mat4 beamToHull;varying vec3 localPoint;varying vec2 v;void main(){v=uv;localPoint=(beamToHull*vec4(position,1.)).xyz;gl_Position=projectionMatrix*modelViewMatrix*vec4(position,1.);}',
    fragmentShader:`${cruiserBeamGLSL}
     uniform vec3 lensInHull;varying vec3 localPoint;varying vec2 v;void main(){
       if(cruiserBlocksBeam(lensInHull,localPoint))discard;
       gl_FragColor=vec4(1.,.91,.72,.10*pow(v.y,2.));
     }`}));swivel.add(beam);
  beam.geometry.rotateZ(Math.PI/2);beam.scale.set(15,2.6,2.6);beam.position.x=7.61;
  for(const [material,batch] of batches)showInLowWaterCapture(addBatch(group,material,batch));
  let panel,lastPanel=-Infinity;
  const panelScreens=[];
  if(sonarCanvas){
    function createDisplay(name,width,height,position,pixelWidth,pixelHeight){
      const canvas=document.createElement('canvas');canvas.width=pixelWidth;canvas.height=pixelHeight;
      const texture=new T.CanvasTexture(canvas);texture.colorSpace=T.SRGBColorSpace;
      const face=new T.Mesh(new T.PlaneGeometry(width,height),new T.MeshBasicMaterial({map:texture}));
      face.name=name;face.position.set(...position);
      face.rotation.set(Math.PI/2,0,-Math.PI/2,'ZXY');
      face.rotateX(-.28);group.add(face);panelScreens.push(face.material);
      return {ctx:canvas.getContext('2d'),texture,width:pixelWidth,height:pixelHeight};
    }
    function paintScreen(display,image,title,footer,x=0,width=display.width){
      const {ctx,height,texture}=display;
      ctx.fillStyle='#152028';ctx.fillRect(x,0,width,height);
      const contentHeight=height-49;
      const scale=Math.min((width-14)/image.width,contentHeight/image.height);
      const sourceWidth=scale*image.width,sourceHeight=scale*image.height;
      ctx.drawImage(image,x+(width-sourceWidth)/2,25+(contentHeight-sourceHeight)/2,sourceWidth,sourceHeight);
      ctx.fillStyle='#d6e8ec';ctx.font='bold 14px sans-serif';
      ctx.fillText(title,x+9,17);
      ctx.font='13px monospace';ctx.fillText(footer,x+9,height-10);
      texture.needsUpdate=true;
    }
    const chart=createDisplay('Live harbor chart',.235,.130,[-.038,-.405,1.518],320,176);
    const sonar=createDisplay('Live imaging sonar',.235,.130,[-.038,-.689,1.518],320,176);
    panel=rpm=>{
      const bearing=(450-group.rotation.z*180/Math.PI)%360;
      paintScreen(chart,chartCanvas,'HARBOR CHART','HDG '+Math.round(bearing)+'°');
      paintScreen(sonar,sonarCanvas,'3D IMAGING SONAR','0–'+sonarCanvas.dataset.range+' m   '+Math.round(Math.abs(rpm))+' RPM');
    };
  }
  beam.visible=false;
  function setElectricalPower(on){
    if(electricalPower===on)return;
    electricalPower=on;
    for(const screen of panelScreens)screen.color.setHex(on?0xffffff:0x000000);
    media.material.emissiveIntensity=on?1.25:0;
    if(on)return;
    setCabinLight(false);setRadio(false);
    emitters.visible=beam.visible=lens.visible=false;
    switchFixture(light,false);
    for(const led of underwaterLamps)switchFixture(led,false);
    for(const indicator of helmIndicators.values())indicator.light.material.emissiveIntensity=0;
  }
  function positionSearchlight(bearing,tilt){
    swivel.rotation.set(0,tilt,bearing,'ZYX');
    swivel.updateMatrix();beam.updateMatrix();
    beam.material.uniforms.beamToHull.value.multiplyMatrices(swivel.matrix,beam.matrix);
    beam.material.uniforms.lensInHull.value.copy(light.position).applyMatrix4(swivel.matrix);
  }
  async function preloadLighting(bearing,tilt,compile){
    positionSearchlight(bearing,tilt);
    updateSearchDepth();
    const meshes=[beam,lens,emitters];
    const visibility=meshes.map(mesh=>mesh.visible);
    try{
      for(const mesh of meshes)mesh.visible=true;
      await compile();
    }finally{
      meshes.forEach((mesh,index)=>{mesh.visible=visibility[index];});
    }
  }
  let previousTime,shaftRPM=0;
  function update(t,rpm,steer,settings,seaTime=t,driveState){
    if(previousTime!==undefined)slideWindshield(Math.max(0,t-previousTime));
    if(previousTime!==undefined){
      const advance=(t-previousTime)*Math.PI/30;
      for(const {rotor,direction,index} of propellers)rotor.rotation.x=(rotor.rotation.x+direction*advance*(driveState?.[index]??rpm))%(2*Math.PI);
    }
    for(let i=0;i<2;i++){
      drives[i].rotation.z=driveState?.[2+i]??steer;
      tabs[i].rotation.y=-T.MathUtils.degToRad(driveState?.[4+i]??0);
    }
    previousTime=t;shaftRPM=rpm;setSteeringWheel(steer);
    if(electricalPower&&panel&&t-lastPanel>=.2){panel(rpm);lastPanel=t;}
    emitters.visible=electricalPower&&Boolean(settings[1]);
    for(const led of underwaterLamps)switchFixture(led,emitters.visible);
    positionSearchlight(settings[2],settings[3]);
    beam.visible=lens.visible=electricalPower&&Boolean(settings[0]);
    switchFixture(light,beam.visible);
    if(beam.visible)updateSearchDepth();
  }
  function dispose(){
    depthMap.dispose();
    for(const material of finishes.values())material.dispose();

    const geometries=new Set(),materials=new Set();
    group.traverse(o=>{
      if(o.userData.sharedVehicleAsset)return;
      if(o.geometry)geometries.add(o.geometry);
      if(o.material)materials.add(o.material);
    });
    for(const g of geometries)g.dispose();
    for(const m of materials){m.map?.dispose();m.dispose();}
  }
  const lamps=[{swivel,light,beam,lens,under:underwaterLamps[1]},{under:underwaterLamps[8]}];
  return {group,toggleWindshield,setSkyReflection,setLift,update,updateDamage,cabinObjects,deckObjects,setCabinLight,setRadio,setElectricalPower,setWiper,setHelmSwitch,setHelmControls,setAnchor,lamps,searchlight:{swivel,light},underwaterLamps,preloadLighting,dispose,
    cabinSurfaceAt:cabinPool.surfaceAt,get cabinWaterLevel(){return cabinWaterLevel;},get shaftRPM(){return shaftRPM;}};
}
