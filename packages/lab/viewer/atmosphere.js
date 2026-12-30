// Modified by Rumoca for tiered ocean optics, foam, sky and capture lifecycle.
const bowAtlasLayout={width:80,height:64,coarse:1,foam:35};
// A single camera-centred batch. The two vertices of each streak share a seed
// and wrap together, so drops never stretch across the edge of the rain volume.
function stormRain(T,scene,water,mobile){
 const count=mobile?700:1800,points=new Float32Array(count*6),ends=new Float32Array(count*2);
 let seed=83121;
 function random(){seed=(Math.imul(1664525,seed)+1013904223)>>>0;return seed/4294967296;}
 for(let i=0;i<count;i++){
   const x=random(),y=random(),z=random();
   points.set([x,y,z,x,y,z],i*6);ends[2*i+1]=1;
 }
 const geometry=new T.BufferGeometry();
 geometry.setAttribute('position',new T.BufferAttribute(points,3));geometry.setAttribute('tail',new T.BufferAttribute(ends,1));
 const material=new T.ShaderMaterial({transparent:true,depthWrite:false,uniforms:{...water.U,rainWind:{value:new T.Vector2()},
   precipitationSnow:{value:0},precipitationGain:{value:1}},
 vertexShader:water.grid.rainVertex,fragmentShader:water.grid.rainFragment});
 const rain=new T.LineSegments(geometry,material);rain.frustumCulled=false;rain.visible=false;rain.renderOrder=2;
 scene.add(rain);return rain;
}
// Rasterize the disturbed stern water in current-relative coordinates.
function sternFoamField(uniforms,{segment,extent,bounds,pixel}){
 const size=256,bytes=new Uint8Array(size*size*4);
 const map=new THREE.DataTexture(bytes,size,size);
 map.minFilter=map.magFilter=THREE.LinearFilter;
 const region=new THREE.Vector4();
 uniforms.sternFoamMap={value:map};uniforms.sternFoamRegion={value:region};
 function clear(){region.set(0,0,0,0);}
 function sample(...trails){
   const segments=[];
   let west=Infinity,south=Infinity,east=-Infinity,north=-Infinity;
   for(const trail of trails)for(let i=4;i<(trail?.length??0);i+=4){
     const x=trail[i-4],y=trail[i-3],opacity=trail[i-2],width=trail[i-1];
     const part=segment(x,y,opacity,width,trail[i],trail[i+1],trail[i+2],trail[i+3]);
     if(!part.visible)continue;
     west=Math.min(west,part.left);east=Math.max(east,part.right);
     south=Math.min(south,part.bottom);north=Math.max(north,part.top);
     segments.push({x,y,opacity,width,part});
   }
   if(!segments.length){clear();return;}
   const patch=extent(west,south,east,north,size);
   const {stepE,stepN}=patch;
   bytes.fill(0);
   for(const {x,y,opacity,width,part} of segments){
     const {left,right,bottom,top,dx,dy,du,dv,widthDelta,opacityDelta}=part;
     const box=bounds(left,right,bottom,top,patch.x,patch.y,stepE,stepN,size,x,y);
     for(let row=box.j0;row<=box.j1;row++){
       const v=box.rowOrigin+(row+.5)*stepN;
       let u=box.firstX,k=4*(row*size+box.i0);
       for(let col=box.i0;col<=box.i1;col++,u+=stepE,k+=4){
         const value=pixel(u,v,dx,dy,du,dv,width,widthDelta,opacity,opacityDelta);
         // Only quantize a texel that can raise the stored coverage.
         if(value>bytes[k])bytes[k]=Math.round(value);
       }
     }
   }
   region.set(patch.x,patch.y,patch.inverseWidth,patch.inverseHeight);map.needsUpdate=true;
 }
 return {sample,clear,dispose:()=>map.dispose()};
}
// Each stern feeds an independent track. Retain dry samples to separate contacts.
function sailingFoam(uniforms,field,{continuous,contact,spread}){
 const count=52,tracks=[[],[]],coverage=[new Float32Array(4*count),new Float32Array(4*count)];
 let stamp;
 function clear(){
   for(const track of tracks)track.length=0;
   stamp=undefined;
 }
 function sample(strips,time,speed,cat){
   if(!strips||time===stamp)return;
   const drift=uniforms.spectrumDrift.value,twin=cat?1:0;
   if(stamp!==undefined&&!continuous(time,stamp))clear();
   stamp=time;
   for(let h=0;h<tracks.length;h++){
     const track=tracks[h],i=18*h;
     if(h===0||cat){
       const release=contact(strips[i],strips[i+1],strips[i+2],strips[i+3],strips[i+4],strips[i+5],
         drift.x,drift.y,speed,twin);
       track.unshift({born:time,release});
       if(track.length>count)track.pop();
     }
     const values=coverage[h];
     for(let j=0;j<track.length;j++){
       const {born,release}=track[j],{east,north,strength,breaking}=release;
       const {opacity,width}=spread(time,born,strength,breaking,twin);
       values[4*j]=east;values[4*j+1]=north;
       values[4*j+2]=opacity;values[4*j+3]=width;
     }
   }
   field.sample(coverage[0].subarray(0,4*tracks[0].length),
     coverage[1].subarray(0,cat?4*tracks[1].length:0));
 }
 return {clear,sample};
}
// R contains drifting foam, G the cross-section along a breaking lip and B shoreline noise.
function makeFoamTexture(T){
 const texture=new T.TextureLoader().load('./assets/whitecap-coverage.png');
 texture.wrapS=texture.wrapT=T.RepeatWrapping;
 texture.minFilter=T.LinearMipmapLinearFilter;
 return texture;
}
const windTextureRange=32;
// More samples near the boat and progressively larger cells offshore. Use
// the inverse mapping for history and shading so the foam stays in world space.
const foamPatchNearWidth=128,foamPatchCurvature=640;
const windFraction=.025,crestSpeed=2.4;
// Short, directionally spread gravity waves close the unresolved end of
// the wind-wave spectrum. Their deformation seeds foam, which then advects
// and decays in a world-space atlas independently of the breaking crest.
function whitecapField(T,U,contacts,bindings){
 let size=320;
 const targets=Array.from({length:2},()=>new T.WebGLRenderTarget(size,size,{
   depthBuffer:false,stencilBuffer:false,magFilter:T.LinearFilter,minFilter:T.LinearMipmapLinearFilter,
   generateMipmaps:true
 }));
 const bounds={value:new T.Vector3()};
 const map={value:targets[0].texture};
 const controls={
   ...U,breakingFeet:{value:contacts},history:{value:targets[1].texture},patchCenter:{value:new T.Vector2()},
   previousCenter:{value:new T.Vector2()},surfaceCurrent:{value:new T.Vector2()},
   elapsed:{value:0},hasHistory:{value:0}
 };
 const quad=new T.PlaneGeometry(2,2),scene=new T.Scene();
 const camera=new T.OrthographicCamera(-1,1,1,-1,0,1);
 const material=new T.ShaderMaterial({uniforms:controls,depthTest:false,depthWrite:false,blending:T.NoBlending,
   ...bindings});
 scene.add(new T.Mesh(quad,material));
 const previousDrift=new T.Vector2();
 // Integrate mean transport for the two material layers. Using the current
 // wind times the age of the session makes foam jump when the wind changes.
 const transport=new T.Vector4(0,0,0,0);
 U.foamTravel={value:transport};
 let slot=0,lastTime=-Infinity;
 function update(renderer,east,north,currentEast,currentNorth){
   const cell=foamPatchNearWidth/size,time=U.tm.value,cx=Math.round(east/cell)*cell,cy=Math.round(north/cell)*cell;
   const old=controls.patchCenter.value,dt=time-lastTime;
   const moved=(cx-old.x)**2+(cy-old.y)**2>4;
   // The viewer already paces draws. A second wall-time cutoff skips
   // alternating frames and leaves both the normals and crest positions stale.
   if(!moved&&dt===0)return;
   controls.hasHistory.value=Number(dt>=0&&dt<15&&bounds.value.z>0);
   controls.elapsed.value=dt>0&&dt<15?dt:0;
   controls.previousCenter.value.copy(old);old.set(cx,cy);
   // Recover transport from the same interpolated drift as the spectrum.
   const drift=U.spectrumDrift.value;
   if(controls.hasHistory.value&&dt>0&&U.spectrumPeriod.value>0)
     controls.surfaceCurrent.value.subVectors(drift,previousDrift).multiplyScalar(1/dt);
   else controls.surfaceCurrent.value.set(currentEast,currentNorth);
   if(controls.hasHistory.value&&dt>0){
     const current=controls.surfaceCurrent.value,angle=U.bearing.value;
     const dx=dt*Math.cos(angle),dy=dt*Math.sin(angle),speed=windFraction*U.referenceWind.value;
     transport.x+=dt*current.x+speed*dx;
     transport.y+=dt*current.y+speed*dy;
     transport.z+=dt*current.x+crestSpeed*dx;
     transport.w+=dt*current.y+crestSpeed*dy;
   }
   previousDrift.copy(drift);
   controls.history.value=targets[slot].texture;
   slot=1-slot;
   const previous=renderer.getRenderTarget();
   renderer.setRenderTarget(targets[slot]);renderer.render(scene,camera);renderer.setRenderTarget(previous);
   map.value=targets[slot].texture;
   bounds.value.set(cx,cy,1);
   lastTime=time;
 }
 function setResolution(resolution){
   if(resolution===size)return;
   size=resolution;
   for(const target of targets)target.setSize(size,size);
   bounds.value.z=0;lastTime=-Infinity;
 }
 return {update,bounds,map,setResolution,dispose(){
   for(const target of targets)target.dispose();
   quad.dispose();material.dispose();
 }};
}
// Use the displayed pose, including interpolation between ECS steps. All
// Whaler instances share the launch's six CAD sections, ordered stern to bow.
function whalerWater(THREE,U){
  const transforms=Array.from({length:5},()=>new THREE.Matrix4());
  const centers=transforms.map(()=>new THREE.Vector3());
  const sections=new Float32Array(36);
  U.whalerLocal={value:transforms};
  U.whalerCenter={value:centers};
  U.whalerSections={value:sections};
  U.whalerCount={value:0};
  let previous;
  function include(group){
    const i=U.whalerCount.value;
    if(!group?.visible||i>=transforms.length)return;
    group.updateWorldMatrix(true,false);
    centers[i].setFromMatrixPosition(group.matrixWorld);
    transforms[i].copy(group.matrixWorld).invert();
    U.whalerCount.value++;
  }
  return (vertices,committee,tender,peers)=>{
    U.whalerCount.value=0;
    if(!vertices)return;
    if(vertices!==previous){
      for(let i=0;i<6;i++)sections.set(vertices.slice(21*i,21*i+6),6*i);
      previous=vertices;
    }
    include(committee);
    include(tender);
    for(const peer of peers)include(peer.group);
  };
}

function atmosphere(scene,{oceanSurface,sun,hasHullWake,waterCaptureLayer,objectDrawRange,cruiserSurface,hobieSurface,bowFoamGrid,islandBed,planing},makeSwimmerWater,makeSpray){
 const U={underwaterFogDensity:{value:0},underwaterFogColor:{value:new THREE.Color()},cruiserTilt:{value:new Float32Array(10)},cruiserCount:{value:0},cruiserPose:{value:new Float32Array(20)},cruiserAim:{value:new Float32Array(20)},cloudTravel:{value:new THREE.Vector2()},lightning:{value:new THREE.Vector2()},storm:{value:0},tm:{value:0},sunDir:{value:new THREE.Vector3()},moonDir:{value:new THREE.Vector3()},under:{value:1},waveAmp:{value:1},tidalPhase:{value:.5}};
 U.searchlightPivot={value:new THREE.Vector3()};
 U.subPortCount={value:0};
 U.subPorts={value:new Float32Array(40)};
 U.subForwards={value:new Float32Array(30)};
 U.nearHousing={value:0};
 U.islandBedMap={value:islandBed.texture};U.islandBedBounds={value:islandBed.bounds};
 const swimmerWater=makeSwimmerWater(THREE,U);
 const sky=oceanSurface.createOceanSky(THREE,scene,U,oceanSurface);
 const {dome,updateSky}=sky;
 const {oceanProbe:probe,cameraCapture,cameraObliqueClip,cameraReflection,cameraWaveClip,
   cameraTransmission}=oceanSurface.materials;
 const grid=oceanSurface.materials.bindWaterGrid({bowAtlasLayout,
   foamPatchNearWidth,foamPatchCurvature,windTextureRange,windFraction,crestSpeed});
 const spectrumBytes=new Uint8Array(64*64*4),spectrumTexture=new THREE.DataTexture(spectrumBytes,64,64);
 spectrumTexture.wrapS=spectrumTexture.wrapT=THREE.RepeatWrapping;
 spectrumTexture.minFilter=spectrumTexture.magFilter=THREE.LinearFilter;
 Object.assign(U,{spectrumMap:{value:spectrumTexture},spectrumDrift:{value:new THREE.Vector2()},spectrumPeriod:{value:0},spectrumBlend:{value:1},swell:{value:new THREE.Vector4()},swellCenter:{value:new THREE.Vector2()}});
 const windBytes=new Uint8Array(48*48*4),windMap=new THREE.DataTexture(windBytes,48,48);
 windMap.wrapS=windMap.wrapT=THREE.RepeatWrapping;windMap.minFilter=windMap.magFilter=THREE.LinearFilter;windMap.needsUpdate=true;
 U.windMap={value:windMap};U.windPeriod={value:288};U.windFieldActive={value:0};
 U.windBlend={value:1};U.referenceWind={value:11};U.rippleScale={value:1};
 let gustField;
 // Bilinear lookup uses the same 48-cell periodic grid as MarineWind.sampleWind.
 function sampleWind(east,north,result){
   if(!gustField)return result.set(U.wind.value*Math.cos(U.bearing.value),U.wind.value*Math.sin(U.bearing.value));
   const wrap=v=>((v%48)+48)%48,x=wrap(east*48/U.windPeriod.value),y=wrap(north*48/U.windPeriod.value);
   const i=Math.floor(x),j=Math.floor(y),u=x-i,v=y-j,k=(i+1)%48,l=(j+1)%48;
   const a=3*(48*j+i),b=3*(48*j+k),c=3*(48*l+i),d=3*(48*l+k);
   const value=n=>(1-v)*((1-u)*gustField[a+n]+u*gustField[b+n])+v*((1-u)*gustField[c+n]+u*gustField[d+n]);
   return result.set(value(0),value(1));
 }
 function updateWind(field){
   gustField=field;
   for(let i=0;i<48*48;i++){
     const k=i*4;
     // Store the displayed and incoming speed / roughness together. The next
     // puff can then arrive between frames without resetting the ripple phase.
     for(let channel=0;channel<2;channel++){
       const speed=channel===0?Math.hypot(field[3*i],field[3*i+1]):field[3*i+2];
       const next=Math.round(Math.max(0,Math.min(255,speed*255/windTextureRange)));
       const start=k+2*channel;
       windBytes[start]=U.windFieldActive.value?Math.round(windBytes[start]+
         U.windBlend.value*(windBytes[start+1]-windBytes[start])):next;
       windBytes[start+1]=next;
     }
   }
   windMap.needsUpdate=true;U.windFieldActive.value=1;
 }
 const incidentBytes=new Uint8Array(64*64*4);
 const incidentTexture=new THREE.DataTexture(incidentBytes,64,64);
 incidentTexture.wrapS=incidentTexture.wrapT=THREE.RepeatWrapping;
 incidentTexture.minFilter=incidentTexture.magFilter=THREE.LinearFilter;
 U.incidentMap={value:incidentTexture};U.wakeAvailable={value:0};U.hullSpectrumOnly={value:0};
 const {x:fineX,y:fineY,columns:fineColumns,rows:fineRows,spacing:fineStep,extent:bowLength}=bowFoamGrid;
 const bowBytes=new Uint8Array(32*32*4);
 const {width:atlasWidth,height:atlasHeight,coarse:coarseColumn,foam:foamColumn}=bowAtlasLayout;
 const bowOrigin=new THREE.Vector2(coarseColumn+.5,1.5);
 const bowAtlas=new Uint8Array(atlasWidth*atlasHeight*4),bowTexture=new THREE.DataTexture(bowAtlas,atlasWidth,atlasHeight);
 bowTexture.minFilter=bowTexture.magFilter=THREE.LinearFilter;
 U.bowLength={value:bowLength};U.bowMap={value:bowTexture};U.bowAvailable={value:0};
 U.bowFoamAvailable={value:0};
 U.bowFoamSpacing={value:fineStep};
 U.bowFoamBounds={value:new THREE.Vector4(fineX,fineY,fineX+(fineColumns-1)*fineStep,fineY+(fineRows-1)*fineStep)};
 const sprayLight={sunDir:U.sunDir,storm:U.storm};
 let sprayEnabled=true;
 let spray=planing?.(sampleSurface,sprayLight);
 function blendedHeight(data,k,blend){
   const old=(data[k]<<8)+data[k+1],latest=(data[k+2]<<8)+data[k+3];
   return old+blend*(latest-old);
 }
 function displayedHeight(data,k,blend){
   return Math.round(blendedHeight(data,k,blend));
 }
 // Read the same packed endpoints as the ocean grid, including the
 // intermediate endpoint saved when a new packet interrupts a blend.
 let wakeGrid;
 function readWakeGrid(){
   if(!U.wakeAvailable.value||!U.spectrumPeriod.value)return;
   wakeGrid??=new Float32Array(spectrumBytes.length/4);
   const blend=U.spectrumBlend.value,drift=U.spectrumDrift.value;
   for(let i=0;i<wakeGrid.length;i++){
     const incident=U.hullSpectrumOnly.value?32768:blendedHeight(incidentBytes,i*4,blend);
     wakeGrid[i]=(blendedHeight(spectrumBytes,i*4,blend)-incident)/8192;
   }
   return {values:wakeGrid,length:U.spectrumPeriod.value,east:drift.x,north:drift.y,
     wakeWeight:probe.WakeWindow,focus:U.boat.value};
 }
 function readBowGrid(target){
   const blend=U.spectrumBlend.value;
   for(let i=0;i<target.length;i++)target[i]=probe.Decode(displayedHeight(bowBytes,i*4,blend),0);
 }
 function encodeSpectrum(data,frame,initialized,subtract){
   for(let i=0;i<frame.length;i++){
     const level=frame[i]-(subtract?subtract[i]:0);
     const packed=probe.Encode(level,0);
     const k=i*4,old=initialized?displayedHeight(data,k,U.spectrumBlend.value):packed;
     data[k]=old>>8;data[k+1]=old&255;data[k+2]=packed>>8;data[k+3]=packed&255;
   }
 }
 function updateFullSpectrum(heights,x,y,period,bow,foam){
   if(bow){
     encodeSpectrum(bowBytes,bow,U.bowAvailable.value);
     // Repeat the first row and column for bilinear sampling across the periodic seam.
     for(let row=0;row<=32;row++){
       const start=(row%32)*32*4,offset=((row+1)*atlasWidth+coarseColumn)*4;
       bowAtlas.set(bowBytes.subarray(start,start+32*4),offset);
       bowAtlas.set(bowBytes.subarray(start,start+4),offset+32*4);
     }
     if(foam?.length===fineColumns*fineRows){
       for(let row=0;row<fineRows;row++)for(let col=0;col<fineColumns;col++){
         const k=((row+1)*atlasWidth+foamColumn+col)*4,next=foam[row*fineColumns+col];
         bowAtlas[k]=U.bowFoamAvailable.value?Math.round(THREE.MathUtils.lerp(bowAtlas[k],bowAtlas[k+1],U.spectrumBlend.value)):next;
         bowAtlas[k+1]=next;
       }
       U.bowFoamAvailable.value=1;
     }else U.bowFoamAvailable.value=0;
     bowTexture.needsUpdate=true;U.bowAvailable.value=1;
   }
   encodeSpectrum(spectrumBytes,heights,U.spectrumPeriod.value);
   spectrumTexture.needsUpdate=true;
   U.spectrumDrift.value.set(x,y);U.spectrumPeriod.value=period;
 }
 // Integrated worlds get their incident sea from boatWater.tile. Their 64²
 // spectrum contains only local and shared hull radiation.
 function updateHullSpectrum(heights,x,y,period,bow,foam){
   U.hullSpectrumOnly.value=U.wakeAvailable.value=1;
   updateFullSpectrum(heights,x,y,period,bow,foam);
 }
 function updateSpectrum(heights,x,y,period,wake){
   U.hullSpectrumOnly.value=0;
   if(wake){
     encodeSpectrum(incidentBytes,heights,U.wakeAvailable.value,wake);
     incidentTexture.needsUpdate=true;U.wakeAvailable.value=1;
   }
   updateFullSpectrum(heights,x,y,period);
 }
 const pixels=new Uint8Array(32*32*4),tile=new THREE.DataTexture(pixels,32,32);
 tile.wrapS=tile.wrapT=THREE.RepeatWrapping;tile.minFilter=tile.magFilter=THREE.LinearFilter;tile.needsUpdate=true;
 Object.assign(U,{tile:{value:tile},blend:{value:1},tide:{value:0},dockLevel:{value:.84},wind:{value:11},bearing:{value:.45},boat:{value:new THREE.Vector4()},reflection:{value:null},transmission:{value:null},planarCapture:{value:0},mirrorMatrix:{value:new THREE.Matrix4()},viewport:{value:new THREE.Vector2(1,1)}});
 U.shortModes={value:new Float32Array(48)};
 // Present the unwrapped Modelica phases on the same clock as the swell,
 // including frames between solver packets. Never advance the source state.
 const previousPhase=new Float64Array(12),phaseRate=new Float64Array(12);
 let phaseTime;
 function updateShortWaves(modes,time){
   const dt=time-(phaseTime??time),delay=U.tm.value-time;
   const shown=U.shortModes.value;
   shown.set(modes);
   for(let i=0;i<12;i++){
     const j=4*i+3;
     const mode=probe.ShortPhase(modes[j],previousPhase[i],dt,delay,phaseRate[i]);
     if(time!==phaseTime)previousPhase[i]=modes[j];
     phaseRate[i]=mode.rate;
     shown[j]=mode.angle;
   }
   phaseTime=time;
 }
 const updateWhalers=whalerWater(THREE,U);
 U.waveWashCount={value:0};
 U.waveWash={value:Array.from({length:24},()=>new THREE.Vector4(0,0,0,0))};
 const whitecaps=whitecapField(THREE,U,spray?.contacts,grid.whitecaps(spray?.contacts));
 U.whitecapMap=whitecaps.map;U.whitecapBounds=whitecaps.bounds;
 const lightField={glsl:grid.lightShader,uniforms:{
   whitecapMap:U.whitecapMap,whitecapBounds:U.whitecapBounds,swell:U.swell,swellCenter:U.swellCenter
 }};
 const waterLayout=(profile={},mobile=false)=>oceanSurface.materials.oceanGridProfile(
   profile.mesh??0,profile.foam??0,profile.sky??0,profile.detail??0,Number(mobile),
   Number(!!profile.compactOnMobile),Number(!!profile.vertexSlope),Number(!!hobieSurface),
   objectDrawRange,Number(profile.spray??-1));
 const initialGrid=waterLayout();
 let waterMeshKey=initialGrid.segments;
 U.foamTexture={value:makeFoamTexture(THREE)};
 const swimmerFoam=new THREE.TextureLoader().load('./assets/swimmer-foam.webp');
 swimmerFoam.wrapS=swimmerFoam.wrapT=THREE.MirroredRepeatWrapping;
 swimmerFoam.minFilter=THREE.LinearMipmapLinearFilter;
 U.swimmerFoam={value:swimmerFoam};
 // Share the short crests with the camera port at the air-water interface.
 U.shortWaveRange={value:new THREE.Vector2()};
 U.cameraPort={value:new THREE.Vector4(0,0,0,0)};
 U.surfControl={value:new THREE.Vector4(0,0,0,0)};
 U.shoreLine={value:null};
 U.shoreWind={value:0};
 const {breakerShader,heightShader,waterline,vertexShader,fragmentShader}=oceanSurface.materials.bindOpenWater(grid,{
   hasHullWake,hobieSurface,planing,windTextureRange});
 const water=new THREE.Mesh(oceanSurface.waterMesh(THREE,waterMeshKey,initialGrid.horizon),new THREE.ShaderMaterial({
   uniforms:U,side:THREE.DoubleSide,vertexShader,fragmentShader}));
 // Draw after the bed, still writing depth before transparent spray and wash.
 water.renderOrder=1;
 water.material.blending=THREE.CustomBlending;
 water.material.blendSrcAlpha=THREE.OneFactor;
 oceanSurface.receiveSun(THREE,water,sun);
 scene.add(water);

 const {sternTrack}=oceanSurface.materials;
 const sternField=sternFoamField(U,sternTrack),bowSprayArea=new Float64Array(4);
 const trails=cruiserSurface?null:sailingFoam(U,sternField,sternTrack);
 let shoulders;
 function sampleCruiserFoam(trail){
   if(!trail?.length){sternField.clear();return;}
   if(shoulders?.[0].length!==trail.length)shoulders=[new Float32Array(trail.length),new Float32Array(trail.length)];
   for(let i=0;i+7<trail.length;i+=4){
     const pair=sternTrack.shoulders(i/4,trail[i],trail[i+1],trail[i+2],trail[i+4],trail[i+5],trail[i+6]);
     shoulders[0].set([pair.portE,pair.portN,pair.strength,pair.width],i);
     shoulders[1].set([pair.starboardE,pair.starboardN,pair.strength,pair.width],i);
   }
   sternField.sample(trail,...shoulders);
 }
 function updateHullFoam(strips,time,speed,cat,cruiser=false,jets,frame,sternTrail){
   if(U.oceanDetail.value===0)return;
   if(cruiser)sampleCruiserFoam(sternTrail);
   else trails?.sample(strips,time,speed,cat);
   if(planing||!sprayEnabled||U.oceanDetail.value<2)return;
   if(cat||jets&&frame){
     spray??=makeSpray(THREE,scene,'Bow spray',4,sampleSurface,{bow:true,light:sprayLight});
     if(jets&&frame){spray.sampleShoulders(time,jets,frame);return;}
     if(!strips)return;
     const course=sternTrack.course(strips[0],strips[1],strips[15],strips[16],speed);
     for(let h=0;h<2;h++){
       const k=h*18+9;
       const pair=sternTrack.spray(h,course.heading,strips[k],strips[k+1],
         strips[k+3],strips[k+4],strips[k+5],strips[k+6],strips[k+7],strips[k+8]);
       spray.positions[2*h].set(pair.midJetE,pair.midJetN,0);
       spray.positions[2*h+1].set(pair.bowJetE,pair.bowJetN,0);
       bowSprayArea[2*h]=pair.midArea;
       bowSprayArea[2*h+1]=pair.bowArea;
     }
     spray.sample(time,bowSprayArea,course.speed,course.heading);
   }
 }
 const encodeHeight=h=>probe.Encode(h,1);
 let firstTile=true;
 function readIncidentWaveFrame(){
   return {tile:firstTile?null:tile,blend:U.blend.value,swell:U.swell.value,center:U.swellCenter.value,
     shortModes:U.shortModes.value,bearing:U.bearing.value,wind:U.referenceWind.value,
     spectrum:spectrumTexture,incident:incidentTexture,period:U.spectrumPeriod.value,drift:U.spectrumDrift.value,
     spectrumBlend:U.spectrumBlend.value,wakeAvailable:U.wakeAvailable.value,hullSpectrumOnly:U.hullSpectrumOnly.value,
     boat:U.boat.value,sternFoam:U.sternFoamMap.value,sternRegion:U.sternFoamRegion.value,
     bow:bowTexture,bowOrigin,bowLength,bowAvailable:U.bowAvailable.value};
 }
 function update(old,f){
   if(!f.tile || f.tile.length!==1024)throw Error('Missing Modelica spectral tile');
   for(let i=0;i<1024;i++){
     const k=i*4,b=encodeHeight(f.tile[i]);
     const a=firstTile?encodeHeight(old.tile[i]):displayedHeight(pixels,k,U.blend.value);
     pixels[k]=a>>8;pixels[k+1]=a&255;
     pixels[k+2]=b>>8;pixels[k+3]=b&255;
   }
   firstTile=false;tile.needsUpdate=true;U.tide.value=f.tide;U.wind.value=f.wind;
 }
 // Read the same four packed texels as the renderer's linear sampler.
 function sampleGrid(data,n,{column,row},blend,tile=0){
   const x=Math.floor(column),y=Math.floor(row);
   const read=(i,j)=>blendedHeight(data,4*((j%n)*n+(i%n)),blend);
   return probe.PackedSample(read(x,y),read(x+1,y),read(x,y+1),read(x+1,y+1),column,row,tile);
 }
 function sampleSurface(east,north,optical=false){
   const period=U.spectrumPeriod.value,boat=U.boat.value;
   const tile=firstTile?0:sampleGrid(pixels,32,probe.PeriodicCell(east,north,64,32),U.blend.value,1);
   let spectral=tile,bow=0;
   if(period>0){
     const drift=U.spectrumDrift.value,blend=U.spectrumBlend.value;
     const wake=U.wakeAvailable.value,hullOnly=U.hullSpectrumOnly.value;
     const cell=probe.PeriodicCell(east-drift.x,north-drift.y,period,64);
     const weight=optical&&wake?probe.WakeWindow(Math.hypot(east-boat.x,north-boat.y),period):0;
     const full=!wake||weight>0?sampleGrid(spectrumBytes,64,cell,blend):0;
     const incident=wake&&!hullOnly?sampleGrid(incidentBytes,64,cell,blend):0;
     const levels=probe.GridElevations(tile,full,incident,wake,hullOnly,weight);
     spectral=optical?levels.total:levels.ambient;
     if(optical&&U.bowAvailable.value){
       const patch=probe.VesselPatch(east,north,boat.x,boat.y,boat.z,bowLength,U.bowAvailable.value);
       if(patch.inside)bow=sampleGrid(bowBytes,32,patch,blend);
     }
   }
   const swell=U.swell.value,center=U.swellCenter.value;
   const h=probe.HarborWave(east,north,U.tide.value,spectral,swell.x,swell.y,center.x,center.y,swell.z,swell.w,bow);
   return optical?h+swimmerWater.elevation(east,north):h;
 }
 function swellPhase(east,north){
   const swell=U.swell.value,center=U.swellCenter.value;
   return probe.SwellPhase(east,north,center.x,center.y,swell.y,swell.z,swell.w);
 }
 // Match the displaced mesh at a hull probe. Keep this out of bulk samples
 // for sonar, wildlife and the background sea.
 function sampleHullWater(east,north){
   const h=sampleSurface(east,north,true),wind=U.referenceWind.value;
   const range=U.shortWaveRange.value,offset=Math.max(Math.abs(east-water.position.x),Math.abs(north-water.position.y));
   const boat=U.boat.value,bearing=U.bearing.value;
   const detail=probe.WaveDetail(offset,range.x,range.y,Math.hypot(east-boat.x,north-boat.y),hasHullWake?1:0,wind);
   if(detail<=0)return h;
   const {along,across}=probe.LocalAxes(east,north,0,0,bearing);
   const swell=U.swell.value;
   const exposure=probe.Exposure(probe.HarborGain(east,north),swell.x,swellPhase(east,north),
     probe.LocalAxes(swell.z,swell.w,0,0,bearing).along);
   const modes=U.shortModes.value;
   let chop=0;
   for(let i=0;i<modes.length;i+=4)chop+=probe.WindMode(along,across,modes[i],modes[i+1],modes[i+2],modes[i+3]);
   return h+probe.Lift(chop,wind,detail,exposure);
 }
 // Copy the presented physical wave cells for a Modelica observation in another worker.
 function waterSnapshot(east,north){
   const {x:amplitude,y:phase,z:kEast,w:kNorth}=U.swell.value;
   const center=U.swellCenter.value,drift=U.spectrumDrift.value,period=U.spectrumPeriod.value;
   const origins=new Float64Array(4),spacing=new Float64Array(2),tiles=new Float64Array(32);
   function copyTile(index,data,size,cellWidth,driftX,driftY,blend){
     const ix=Math.floor((east-driftX)/cellWidth)-1,iy=Math.floor((north-driftY)/cellWidth)-1;
     origins[index*2]=driftX+ix*cellWidth;
     origins[index*2+1]=driftY+iy*cellWidth;
     spacing[index]=cellWidth;
     for(let y=0;y<4;y++)for(let x=0;x<4;x++){
       const k=4*(((iy+y)&(size-1))*size+((ix+x)&(size-1)));
       tiles[index*16+y*4+x]=probe.Decode(displayedHeight(data,k,blend),index===0?1:0);
     }
   }
   if(!firstTile)copyTile(0,pixels,32,2,0,0,U.blend.value);
   if(period>0&&!U.hullSpectrumOnly.value)copyTile(1,U.wakeAvailable.value?incidentBytes:spectrumBytes,
     64,period/64,drift.x,drift.y,U.spectrumBlend.value);
   return {tide:U.tide.value,swell:[amplitude,phase-center.x*kEast-center.y*kNorth,kEast,kNorth],origins,spacing,tiles};
 }
 U.meshCenter={value:water.position};
 const mirrorCamera=new THREE.PerspectiveCamera();
 const initialCapture=cameraCapture(-1,-1,1,0),baseCapture=cameraCapture(-1,-1,0,0);
 const reflectRT=new THREE.WebGLRenderTarget(initialCapture.columns,initialCapture.rows);
 const throughRT=new THREE.WebGLRenderTarget(initialCapture.throughColumns,initialCapture.throughRows);
 // Mip-filter thin silhouettes as ripple distortion minifies the reflected image.
 reflectRT.depthTexture=new THREE.DepthTexture(reflectRT.width,reflectRT.height,THREE.UnsignedIntType);
 U.reflectionDepth={value:null};U.mirrorInverse={value:new THREE.Matrix4()};
 U.reflectionSize={value:new THREE.Vector2(reflectRT.width,reflectRT.height)};
 reflectRT.texture.generateMipmaps=true;
 reflectRT.texture.minFilter=THREE.LinearMipmapLinearFilter;
 throughRT.depthTexture=new THREE.DepthTexture(throughRT.width,throughRT.height,THREE.UnsignedIntType);
 U.throughMatrix={value:new THREE.Matrix4()};U.throughEye={value:new THREE.Vector3()};
 U.transmissionDepth={value:null};U.cameraRange={value:new THREE.Vector2()};
 U.transmissionSize={value:new THREE.Vector2(throughRT.width,throughRT.height)};
 // Keep unallocated depth attachments out of the sampler bindings. Otherwise
 // Three can allocate them at the previous size during a sky-only frame.
 function detachCaptures(){
   U.reflection.value=U.reflectionDepth.value=null;
   U.transmission.value=U.transmissionDepth.value=null;
   U.planarCapture.value=0;
 }
 const mirrorLook=new THREE.Vector3(),mirrorClip=new THREE.Plane(new THREE.Vector3(0,0,1));
 const viewPlane=new THREE.Plane(),clip=new THREE.Vector4(),corner=new THREE.Vector4();
 const clearThrough=new THREE.Color(0x144958);
 let skyOnly=false,allowRefraction=true,simpleCapture=false,simpleReflection=false,compactCapture=false,captureScale=1,captureRatio=1;
 let baseThroughWidth=baseCapture.throughColumns,baseThroughHeight=baseCapture.throughRows;
 function clipReflectionAtSurface(){
   // Replace the reflected camera's near plane. Geometry is clipped in the
   // rasterizer, so the reflection uses the regular material programs.
   const side=mirrorClip.distanceToPoint(mirrorCamera.position);
   const matrix=mirrorCamera.projectionMatrix,projection=matrix.elements;
   viewPlane.copy(mirrorClip).applyMatrix4(mirrorCamera.matrixWorldInverse);
   clip.set(viewPlane.normal.x,viewPlane.normal.y,viewPlane.normal.z,viewPlane.constant);
   corner.set(Math.sign(clip.x),Math.sign(clip.y),1,1).applyMatrix4(mirrorCamera.projectionMatrixInverse);
   const row=cameraObliqueClip(side,clip.dot(corner),clip.x,clip.y,clip.z,clip.w);
   if(!row.valid)return false;
   projection[2]=row.rx;projection[6]=row.ry;projection[10]=row.rz;projection[14]=row.rw;
   mirrorCamera.projectionMatrixInverse.copy(matrix).invert();
   return true;
 }
 function capture(renderer,camera,submergedScenery,terrain,compact=false,refraction=true){
   refraction=allowRefraction&&refraction;
   // The simplified layer retains hulls and sails without drawing their
   // small fittings in both optical targets in a crowded fleet.
   const captureSilhouettes=simpleCapture||compact;
   reflectRT.samples=Math.min(2,renderer.capabilities.maxSamples??0);
   if(compact!==compactCapture){
     compactCapture=compact;
     resizeCaptures(captureRatio);
   }
   camera.updateMatrixWorld();
   const oldBackground=scene.background,oldFog=scene.fog;
   const sprayVisible=spray?.points.visible;
   if(spray)spray.points.visible=false;
   water.visible=false;dome.visible=false;scene.fog=null;
   {
     camera.getWorldDirection(mirrorLook).add(camera.position);
     mirrorCamera.copy(camera);
     if(captureSilhouettes||simpleReflection)mirrorCamera.layers.set(waterCaptureLayer);
     const surfaceZ=sampleSurface(water.position.x,water.position.y,true);
     mirrorCamera.up.setFromMatrixColumn(camera.matrixWorld,1);
     const mirror=cameraReflection(surfaceZ,camera.position.z,mirrorLook.z,mirrorCamera.up.z);
     mirrorCamera.position.z=mirror.eye;mirrorLook.z=mirror.aim;mirrorCamera.up.z=mirror.vertical;
     mirrorCamera.lookAt(mirrorLook);mirrorCamera.updateMatrixWorld();
     // A crest between two hulls can be higher than their waterlines. Keep
     // their lowest local surface in the capture. The depth sample in the
     // water shader clips each hit to its wave at the actual hit position.
     const bx=water.position.x,by=water.position.y,r=mirror.probeRadius;
     mirrorClip.constant=cameraWaveClip(surfaceZ,sampleSurface(bx+r,by,true),sampleSurface(bx-r,by,true),
       sampleSurface(bx,by+r,true),sampleSurface(bx,by-r,true)).plane;
     const obliqueClip=clipReflectionAtSurface();
     U.mirrorMatrix.value.multiplyMatrices(mirrorCamera.projectionMatrix,mirrorCamera.matrixWorldInverse);
     U.mirrorInverse.value.copy(U.mirrorMatrix.value).invert();
     scene.background=null;
     renderer.setClearColor(0x000000,0);renderer.setRenderTarget(reflectRT);
     U.reflection.value=reflectRT.texture;U.reflectionDepth.value=reflectRT.depthTexture;
     if(!obliqueClip)renderer.clippingPlanes=[mirrorClip];
     const hideSubmerged=submergedScenery && U.tide.value>=0 && submergedScenery.visible;
     const range=terrain?.userData.reflectionRange;
     if(hideSubmerged){
       submergedScenery.visible=false;
       if(range)terrain.setDrawRange(range.start,range.count);
     }
     try {renderer.render(scene,mirrorCamera);} finally {
       if(!obliqueClip)renderer.clippingPlanes=[];
       if(hideSubmerged){
         submergedScenery.visible=true;
         if(range)terrain.setDrawRange(0,Infinity);
       }
     }
   }
   if(refraction){
     U.throughMatrix.value.multiplyMatrices(camera.projectionMatrix,camera.matrixWorldInverse);
     U.throughEye.value.copy(camera.position);U.cameraRange.value.set(camera.near,camera.far);
     renderer.getDrawingBufferSize(U.viewport.value);
     let nearest=Infinity;
     const ports=U.subPorts.value;
     for(let i=0;i<U.subPortCount.value;i++){
       nearest=Math.min(nearest,camera.position.distanceTo(mirrorLook.fromArray(ports,4*i)));
     }
     const view=U.viewport.value;
     const {closeHousing,columns:width,rows:height}=cameraTransmission(
       view.x,view.y,baseThroughWidth,baseThroughHeight,nearest);
     U.nearHousing.value=closeHousing;
     if(throughRT.width!==width||throughRT.height!==height){
       throughRT.setSize(width,height);U.transmissionSize.value.set(width,height);
     }
     renderer.setRenderTarget(throughRT);scene.background=clearThrough;
     U.transmission.value=throughRT.texture;U.transmissionDepth.value=throughRT.depthTexture;
     const viewLayers=camera.layers.mask;
     if(captureSilhouettes)camera.layers.set(waterCaptureLayer);
     // The mirror pass already updated the scene transforms. Only the view,
     // visibility and draw range changed between these two captures.
     const updateSceneMatrices=scene.matrixWorldAutoUpdate;
     scene.matrixWorldAutoUpdate=false;
     try {renderer.render(scene,camera);} finally {
       scene.matrixWorldAutoUpdate=updateSceneMatrices;
       camera.layers.mask=viewLayers;
     }
   }
   renderer.setRenderTarget(null);
   scene.fog=oldFog;scene.background=oldBackground;water.visible=true;dome.visible=true;
   if(spray)spray.points.visible=sprayVisible;
   U.planarCapture.value=refraction?2:1;
 }
 // Each submerged view has its own projection, including camera thumbnails.
 // Reuse the transmission sampler slots so the water still fits mobile GPU limits.
 const airTargets=Array.from({length:2},()=>{
   const rt=new THREE.WebGLRenderTarget(1,1);
   rt.depthTexture=new THREE.DepthTexture(1,1,THREE.UnsignedIntType);
   return rt;
 });
 const airMatrix=new THREE.Matrix4(),airRange=new THREE.Vector2();
 const airCamera=new THREE.PerspectiveCamera(),viewDir=new THREE.Vector3(),clearBefore=new THREE.Color();
 U.airCapture={value:0};
 function renderThroughAir(renderer,eye,thumbnail,draw){
   eye.getWorldDirection(viewDir);
   const halfAngle=Math.atan(Math.tan(THREE.MathUtils.degToRad(eye.fov/2))*Math.hypot(1,eye.aspect));
   if(!allowRefraction||viewDir.z<=-Math.sin(halfAngle)||eye.position.z<U.tide.value-35){draw();return;}
   const destination=renderer.getRenderTarget(),background=scene.background,fog=scene.fog;
   const alpha=renderer.getClearAlpha();renderer.getClearColor(clearBefore);
   const oldWater=water.visible,oldDome=dome.visible;
   const airRT=airTargets[Number(thumbnail)];
   const width=thumbnail?192:Math.min(256+256*U.oceanDetail.value,Math.max(256,renderer.domElement.width));
   airRT.setSize(width,Math.max(1,Math.round(width/eye.aspect)));
   airCamera.copy(eye,false);airCamera.far=Math.min(eye.far,250);airCamera.updateProjectionMatrix();airCamera.updateMatrixWorld();
   airMatrix.multiplyMatrices(airCamera.projectionMatrix,airCamera.matrixWorldInverse);
   airRange.set(airCamera.near,airCamera.far);
   try{
     water.visible=false;dome.visible=false;scene.background=null;scene.fog=null;
     renderer.setRenderTarget(airRT);renderer.setClearColor(0,0);renderer.render(scene,airCamera);
   }finally{
     renderer.setRenderTarget(destination);renderer.setClearColor(clearBefore,alpha);
     scene.background=background;scene.fog=fog;water.visible=oldWater;dome.visible=oldDome;
   }
   const oldColor=U.transmission.value,oldDepth=U.transmissionDepth.value;
   const oldMatrix=U.throughMatrix.value,oldRange=U.cameraRange.value;
   U.throughMatrix.value=airMatrix;U.cameraRange.value=airRange;
   U.transmission.value=airRT.texture;U.transmissionDepth.value=airRT.depthTexture;U.airCapture.value=1;
   try{draw();}finally{
     U.airCapture.value=0;U.throughMatrix.value=oldMatrix;U.cameraRange.value=oldRange;
     U.transmission.value=oldColor;U.transmissionDepth.value=oldDepth;
   }
 }
 function setQuality(profile,mobileWater=false){
   const vertexSlope=Boolean(profile.vertexSlope);
   const layout=waterLayout(profile,mobileWater);
   sprayEnabled=Boolean(layout.spray);
   if(!sprayEnabled)spray?.clear();
   skyOnly=Boolean(profile.skipCaptures);
   allowRefraction=!skyOnly&&profile.refraction!==false;
   if(!profile.detail){trails?.clear();sternField.clear();}
   detachCaptures();
   if(waterMeshKey!==layout.segments){
     water.geometry.dispose();
     water.geometry=oceanSurface.waterMesh(THREE,layout.segments,layout.horizon);
     waterMeshKey=layout.segments;
   }
   whitecaps.setResolution(layout.whitecaps);
   U.shortWaveRange.value.set(layout.nearRange,layout.farRange);
   simpleCapture=vertexSlope;
   simpleReflection=Boolean(profile.compactReflection);
   water.material.defines=layout.vertex?{VERTEX_SLOPE:1}:{};
   if(mobileWater)water.material.defines.MOBILE_WATER=1;
   if(skyOnly)water.material.defines.SIMPLE_SURFACE=1;
   if(allowRefraction)water.material.defines.PLANAR_REFRACTION=1;
   if(!profile.detail)Object.assign(water.material.defines,{DISABLE_STERN_FOAM:1,DISABLE_BOW_FIELD:1});
   water.material.defines.OCEAN_DETAIL=profile.detail;
   U.oceanDetail.value=profile.detail;
   water.material.needsUpdate=true;
   sky.resize(layout.skyWidth,layout.skyHeight);
   if(profile.skipCaptures){reflectRT.dispose();throughRT.dispose();return;}
   if(!allowRefraction)throughRT.dispose();
   captureScale=profile.capture;
   resizeCaptures(1);
 }
 function resizeCaptures(ratio){
   detachCaptures();
   captureRatio=ratio;
   const size=cameraCapture(-1,-1,captureScale*ratio,Number(compactCapture));
   reflectRT.setSize(size.columns,size.rows);
   U.reflectionSize.value.set(reflectRT.width,reflectRT.height);
   baseThroughWidth=size.throughColumns;baseThroughHeight=size.throughRows;
   throughRT.setSize(baseThroughWidth,baseThroughHeight);U.transmissionSize.value.set(baseThroughWidth,baseThroughHeight);
 }
 function dispose(){
   for(const target of [...airTargets,reflectRT,throughRT])target.dispose();
   water.geometry.dispose();water.material.dispose();sky.dispose();
   spray?.dispose();whitecaps.dispose();U.foamTexture.value.dispose();swimmerFoam.dispose();sternField.dispose();
 }
 return {U,dome,water,grid,readIncidentWaveFrame,updateWhalers,lightField,breakerShader,heightShader,waterline,renderThroughAir,updateShortWaves,updateWhitecaps:whitecaps.update,dispose,drawSpray:t=>sprayEnabled&&spray?.draw(t),samplePlaning:(...args)=>sprayEnabled&&spray?.sample(...args,U.oceanDetail.value),swimmerWater,sampleSurface,sampleHullWater,waterSnapshot,sampleWind,readBowGrid,readWakeGrid,update,updateSpectrum,updateHullSpectrum,updateHullFoam,updateWind,capture,setQuality,resizeCaptures,updateSky};
}

// Low maritime cloud banks in world coordinates. Soft particles scatter light
// at different depths; local extinction also fades opaque geometry inside a bank.
function harborClouds(T,scene,materials){
  const group=new T.Group();group.name='Low maritime clouds';scene.add(group);
  const canvas=document.createElement('canvas');canvas.width=canvas.height=96;
  const ctx=canvas.getContext('2d'),im=ctx.createImageData(96,96);
  for(let y=0;y<96;y++)for(let x=0;x<96;x++){
    const u=(x-47.5)/47.5,v=(y-47.5)/47.5;
    const scallop=.09*Math.sin(8*u+4*v)*Math.cos(6*v)+.035*Math.sin(19*v-13*u);
    const a=Math.max(0,1-u*u-v*v+scallop);
    const k=4*(y*96+x);im.data[k]=im.data[k+1]=im.data[k+2]=238+13*v;im.data[k+3]=135*a*a;
  }
  ctx.putImageData(im,0,0);
  const map=new T.CanvasTexture(canvas),material=new T.SpriteMaterial({map,transparent:true,opacity:.65,depthWrite:false,fog:false});
  // Forward scattering brightens the sunward face. Both the sprites and
  // in-cloud fog use the same sky exposure as the ocean and skydome.
  const light=new T.Vector3(0,0,1);
  material.onBeforeCompile=shader=>materials.bindHarborClouds(shader,light);
  const banks=[[17,-10,11,17,10,5],[-43,24,28,24,15,8],[58,38,39,26,17,10]];
  for(const [x,y,z,w,d,h] of banks)for(let j=0;j<13;j++){
    const a=j*2.4,r=Math.sqrt(j/13),sprite=new T.Sprite(material);
    sprite.position.set(x+w*r*Math.cos(a),y+d*r*Math.sin(a),z+.43*h*Math.cos(3*a));
    sprite.scale.set(1.25*w,1.55*h,1);group.add(sprite);
  }
  const fog=new T.FogExp2(0xd8e3e8,.03);
  const twilight=new T.Color(),dayColor=new T.Color(),nightColor=new T.Color();
  return (travel,eye,storm,sky)=>{
    material.opacity=.65*(storm?1:T.MathUtils.smoothstep(eye.z,6,14));
    group.visible=material.opacity>0;
    group.position.set(9*Math.sin(travel.x/85),8*Math.sin(travel.y/85),0);
    const elevation=sky.sunDir.value.z;
    const day=T.MathUtils.smoothstep(elevation,-.12,.18);
    const dusk=1-T.MathUtils.smoothstep(Math.abs(elevation),.03,.48);
    light.copy(elevation>0?sky.sunDir.value:sky.moonDir.value);
    nightColor.setRGB(.008,.015,.031).multiplyScalar(.65+.35*Math.max(0,sky.moonDir.value.z));
    twilight.setRGB(.87,.49,.28);
    dayColor.setRGB(.83,.89,.92).lerp(twilight,dusk);
    material.color.copy(nightColor).lerp(dayColor,day).multiplyScalar(storm?.38:1);
    if(storm)material.color.addScalar(.22*Math.max(0,sky.lightning.value.y));
    fog.color.copy(material.color);
    let density=0;
    for(const [x,y,z,w,d,h] of banks){
      const r=((eye.x-x-group.position.x)/w)**2+((eye.y-y-group.position.y)/d)**2+((eye.z-z)/h)**2;
      density=Math.max(density,1-r);
    }
    fog.density=.085*density*(storm?1.4:1);
    return density>0?fog:null;
  };
}
