// Modified by Rumoca for wet sand, caustics, palm shadows and rock shading.
// Pack static solids sharing a material into one draw call. Sensors retain individual boxes.
function batchScenery(T,group,attributes=[]){
 const byMaterial=new Map();
 for(const part of [...group.children]){
   if(!part.isMesh)continue;
   part.updateMatrix();
   let batch=byMaterial.get(part.material);
   if(!batch){batch={position:[],normal:[],color:[]};for(const name of attributes)batch[name]=[];byMaterial.set(part.material,batch);}
   const geom=part.geometry.index?part.geometry.toNonIndexed():part.geometry.clone();
   geom.applyMatrix4(part.matrix);
   for(const key of Object.keys(batch)){
     const attribute=geom.getAttribute(key);
     if(attribute)for(const value of attribute.array)batch[key].push(value);
   }
   geom.dispose();group.remove(part);
 }
 for(const [material,attributes] of byMaterial){
   const geo=new T.BufferGeometry();
   for(const [key,values] of Object.entries(attributes))if(values.length)geo.setAttribute(key,new T.Float32BufferAttribute(values,3));
   geo.computeBoundingSphere();group.add(new T.Mesh(geo,material));
 }
 return group;
}

const seabedTime={value:0};
// Keep one shared texture pair per substrate.
function diveSurfaces(T){
 const files=[],loader=new T.ImageLoader();let loading,disposed=false;
 function map(name,suffix,color,srgb){
   const c=document.createElement('canvas');c.width=c.height=1;
   const ctx=c.getContext('2d');ctx.fillStyle=color;ctx.fillRect(0,0,1,1);
   const texture=new T.CanvasTexture(c);
   texture.wrapS=texture.wrapT=T.MirroredRepeatWrapping;
   if(srgb)texture.colorSpace=T.SRGBColorSpace;
   files.push([texture,'assets/subsea/'+name+'-'+suffix+'.webp']);return texture;
 }
 function material(name,color,tileMeters){
   return {albedo:map(name,'albedo',color,true),relief:map(name,'surface','#80dcdb',false),tileMeters};
 }
 return {sand:material('carbonate-sand','#acaa91',.8),rubble:material('reef-rubble','#80786c',1.5),weed:material('ribbon-algae','#69814b',1),
   load(){
     if(disposed)return;
     loading??=Promise.all(files.map(async ([texture,url])=>{
       try{
         const image=await loader.loadAsync(url);
         if(!disposed){texture.dispose();texture.image=image;texture.needsUpdate=true;return texture;}
       }catch(error){console.warn('Subsea texture unavailable',url,error);}
     })).then(textures=>textures.filter(Boolean));
     return loading;
   },
   dispose(){disposed=true;for(const [texture] of files)texture.dispose();}
 };
}
// Both CFD inspectors place the game's sediment textures at the same harbor coordinates.
function wreckSeabedMaterial(T,onReady,materials,offset=new T.Vector3()){
 const maps=diveSurfaces(T);
 const illumination={sunStrength:{value:0},causticShift:{value:new T.Vector2()},
   wreckFlux:{value:null},wreckDepth:{value:null},wreckProjection:{value:new T.Matrix4()},
   waterRay:{value:new T.Vector3(0,0,-1)}};
 const material=harborTerrainMaterial(T,illumination,
   {sand:maps.sand.albedo,height:maps.sand.relief,ready:{value:0}},{value:0},maps,{mapOffset:offset,materials});
 material.vertexColors=false;material.side=T.DoubleSide;
 maps.load().then(onReady);
 return material;
}
// One world-space material spans the deep survey, datum strip and beach.
function harborTerrainMaterial(T,illumination,terrainTextures,tide,dive,{mapOffset=new T.Vector3(),lightField,materials}){
 const m=new T.MeshStandardMaterial({vertexColors:true});
 m.userData.terrainTextures=terrainTextures;
 m.onBeforeCompile=s=>{
   Object.assign(s.uniforms,illumination,lightField?.uniforms,{
     terrainOffset:{value:mapOffset},sandMap:{value:dive.sand.albedo},sandSurface:{value:dive.sand.relief},
     rubbleMap:{value:dive.rubble.albedo},rubbleSurface:{value:dive.rubble.relief},
     basinCenter:{value:new T.Vector2(harborBed.abyss.east,harborBed.abyss.north)},
     beachSand:{value:terrainTextures.sand},beachHeight:{value:terrainTextures.height},
     sandMapsReady:terrainTextures.ready,seaLevel:tide
   });
   materials.bindHarborTerrain(s,lightField);
 };
 m.customProgramCacheKey=()=>lightField?'harbor-wave-light':'harbor-terrain';
 return m;
}
// Each instance is a single rooted ribbon. Nearby shoots share a swell phase
// through their world coordinates, while their height and bearing vary.
function seabedVegetation(T,sites,shore,weed,materials){
 let seed=992;
 const rand=()=>{seed=(Math.imul(1664525,seed)+1013904223)>>>0;return seed/4294967296;};
 const group=new T.Group();group.name='Seabed vegetation';
 const vertices=[],faces=[],uv=[];
 for(let j=0;j<=8;j++){
   const u=j/8,w=.09*(.09+Math.sin(Math.PI*u)**.75)*(1+.19*Math.sin(u*16));
   vertices.push(.23*u*u,-w,u,.23*u*u,w,u);uv.push(0,u,1,u);
   if(j){const a=2*j;faces.push(a-2,a-1,a,a,a-1,a+1);}
 }
 const blade=new T.BufferGeometry();
 blade.setAttribute('position',new T.Float32BufferAttribute(vertices,3));
 blade.setAttribute('uv',new T.Float32BufferAttribute(uv,2));
 blade.setIndex(faces);blade.computeVertexNormals();
 const material=new T.MeshStandardMaterial({side:T.DoubleSide,map:weed.albedo,bumpMap:weed.relief,bumpScale:.0008,roughnessMap:weed.relief,roughness:1});
 material.onBeforeCompile=shader=>materials.bindSeagrass(shader,seabedTime);
 const pose=new T.Object3D(),tint=new T.Color(),tileSize=48;
 const basin=harborBed.abyss;
 const abyssRim=[
   [1.33,-.15],[1.19,.30],[1.14,-.37],[1.09,.47],[.96,-.67],[.83,.65],
   [.86,-.29],[.84,.26],[.64,-.68],[.56,.78],[.36,.96],[-.12,1.04],
   [-.49,.86],[-.8,.72],[-.97,.3],[-1.04,-.14],[-.92,-.57],[-.55,-.85],[-.16,-1.07],[.32,-.97]
 ];
 // The approach and passage follow the centre of the basin westwards.
 // Short tufts frame the exterior rock shoulders on either side.
 const caveShoulders=[
   [1.96,-2.74],[2.80,-2.23],[4.05,-1.64],[3.88,1.96],
   [2.75,2.52],[1.86,3.28],[.42,3.78],[-1.35,-3.67]
 ];
 for(let iy=-5;iy<5;iy++)for(let ix=-5;ix<5;ix++){
   const cx=(ix+.5)*tileSize,cy=(iy+.5)*tileSize,shoots=[];
   function patch(x,y,spread=1,heightScale=1,cave=false){
     const radius=spread*(1.1+rand()*2.4),height=heightScale*(.42+rand()*.95);
     const shade=rand(),count=7+Math.floor(rand()*9);
     for(let i=0;i<count;i++){
       const a=rand()*2*Math.PI,r=radius*Math.sqrt(rand());
       const east=x+r*Math.cos(a),north=y+.65*r*Math.sin(a);
       if(sites.some(s=>Math.abs(east-s.east)<s.halfLength+1.6&&Math.abs(north-s.north)<s.halfBeam+1.6))continue;
       let z=harborBed.height(east,north);
       const dx=east-shore.center[0],dy=north-shore.center[1];
       z=Math.max(z,shore.height(dx,dy));
       if(cave){
         if(z< -48||z> -38||Math.abs(north-basin.north)<1.4)continue;
       }else if(z> -1.4||z< -22)continue;
       shoots.push([east-cx,north-cy,z-.045,height*(.5+rand()*.75),rand()*2*Math.PI,shade*.7+rand()*.3]);
     }
   }
   for(let n=0;n<11;n++)patch((ix+rand())*tileSize,(iy+rand())*tileSize);
   for(const site of sites){
     // Loose beds along both sides make the weeds visible on wreck approaches.
     for(const side of [-1,1])for(let i=0;i<6;i++){
       const x=site.east+site.halfLength*(i/2.5-1);
       const y=site.north+side*(site.halfBeam+4+1.5*Math.sin(i*2+side));
       if(Math.floor(x/tileSize)===ix&&Math.floor(y/tileSize)===iy)patch(x,y);
     }
   }
   // These patches share the existing tile instances and leave the procedural
   // placement sequence elsewhere unchanged.
   const regularSeed=seed;
   seed=2162+ix+23*iy;
   for(const [x,y] of abyssRim){
     const east=basin.east+x*basin.eastRadius,north=basin.north+y*basin.northRadius;
     if(Math.floor(east/tileSize)===ix&&Math.floor(north/tileSize)===iy)patch(east,north,.62,1.2);
   }
   for(const [x,y] of caveShoulders){
     const east=basin.east+x,north=basin.north+y;
     if(Math.floor(east/tileSize)===ix&&Math.floor(north/tileSize)===iy)patch(east,north,.24,.59,true);
   }
   // Sow seagrass in small colonies with bare sand lanes between them.
   for(const [x,y] of [[-38,-34],[-40,-33],[-43,-32],[-48,-28],[-51,-25],[-51,-9],
     [-40,14],[-28,29],[3,37],[16,33],[34,24],[44,9],[43,-6],[32,-25],[5,-38],[7,-38]]){
     const east=shore.center[0]+x,north=shore.center[1]+y;
     if(Math.floor(east/tileSize)===ix&&Math.floor(north/tileSize)===iy){
       for(let j=0;j<4;j++)patch(east+2*rand()-1,north+2*rand()-1,.46,.43);
     }
   }
   seed=regularSeed;
   if(!shoots.length)continue;
   const mesh=new T.InstancedMesh(blade,material,shoots.length);
   for(let i=0;i<shoots.length;i++){
     const [x,y,z,h,angle,shade]=shoots[i];
     pose.position.set(x,y,z-harborBed.datum);pose.rotation.z=angle;pose.scale.set(.8+.4*h,.75+.4*h,h);
     pose.updateMatrix();mesh.setMatrixAt(i,pose.matrix);
     tint.setRGB(.56+shade*.34,.74+shade*.23,.54+shade*.28);
     mesh.setColorAt(i,tint);
   }
   mesh.computeBoundingSphere();mesh.boundingSphere.radius+=.4;
   const tile=new T.LOD();tile.position.set(cx,cy,harborBed.datum);
   tile.addLevel(mesh,0);tile.addLevel(new T.Group(),70,.08);group.add(tile);
 }
 return group;
}
function marineLife(T,scene,webgl2,schoolState,sites,shore,weed,baitfishSurface,fishBodies,isCollisionVisible,materials){
 const habitat=new T.Group(),fish=new T.Group();habitat.add(fish);scene.add(habitat);
 const pose=new T.Object3D(),swimPhase={value:0};
 let school,strokeAttribute,tailExcursion,swimmers=[],scales=[],fishLoad,overlay,shapes,beatPeriod=1.2,disposed=false;
 function loadSchool(count){
   return fishLoad??=fetch('assets/fish.json?surface=3').then(r=>r.json()).then(asset=>buildSchool(asset,count)).catch(console.error);
 }
 function updateSchool(){
   if(disposed)return;
   const shared=schoolState?.();
   fish.visible=!!shared;
   const showCollision=shared&&fishBodies&&isCollisionVisible?.();
   if(overlay&&!showCollision){overlay.dispose();overlay=undefined;}
   if(!shared)return;
   loadSchool(shared.positions.length/4);
   const authoredPhase=(shared.time*8/beatPeriod)%8;
   const count=school?school.count:swimmers.length;
   if(showCollision&&count&&!overlay){
     overlay=fishBodies.createFishCollisionOverlay(T,habitat,count);
     shapes??=scales.map(scale=>fishBodies.fishBodyShape('bait',scale));
   }
   overlay?.begin();
   for(let i=0;i<count;i++){
     const f=school?pose:swimmers[i],k=i*4,visible=shared.restock[i]<=shared.time;
     f.scale.setScalar(visible?scales[i]:0);
     f.position.fromArray(shared.positions,k);
     f.rotation.z=shared.positions[k+3];
     if(overlay&&visible)overlay.add(f.position.x,f.position.y,f.position.z,f.rotation.z,shapes[i]);
     const offset=3*i,stroke=shared.strokes,solved=stroke&&stroke[offset+1]>=0;
     const frame=solved?stroke[offset]:authoredPhase+i*3.81966011;
     const gain=solved?stroke[offset+1]/(scales[i]*tailExcursion):1;
     if(school){
       strokeAttribute.setXYZ(i,frame,gain,0);
       f.updateMatrix();school.setMatrixAt(i,f.matrix);
     }else{
       setSchoolMorph(f,frame,gain,materials);
     }
   }
   if(school){school.instanceMatrix.needsUpdate=true;strokeAttribute.needsUpdate=true;}
   overlay?.end();
 }
 function buildSchool(asset,count){
   if(disposed)return;
   beatPeriod=asset.swimProfile?.cycle??1.2;
   const geo=fishGeometry(T,asset,true);tailExcursion=geo.userData.tailExcursion;
   const mat=schoolFishMaterial(T,swimPhase,webgl2,asset.uv?baitfishSurface?.(T):undefined,true,materials);
   scales=Array.from({length:count},(_,i)=>fishBodies.baitfishScale(i));
   if(webgl2){
     strokeAttribute=new T.InstancedBufferAttribute(new Float32Array(count*3),3).setUsage(T.DynamicDrawUsage);
     geo.setAttribute('swimOffset',strokeAttribute);
     school=new T.InstancedMesh(geo,mat,count);
     school.morphTargetInfluences=new Array(geo.morphAttributes.position.length).fill(0);
     school.instanceMatrix.setUsage(T.DynamicDrawUsage);
     // Bounds cover all swim paths and the length of a fish, even between pose updates.
     school.boundingSphere=new T.Sphere(new T.Vector3(13,0,-5),36);
     school.name='Harbor fish schools';fish.add(school);
   }else{
     for(let i=0;i<count;i++)fish.add(new T.Mesh(geo,mat));
     swimmers=fish.children;
   }
   updateSchool();
 }
 let seed=992;function random(){seed=(1664525*seed+1013904223)>>>0;return seed/4294967296;}
 habitat.add(seabedVegetation(T,sites,shore,weed,materials));
 const dust=new Float32Array(1500*3);
 for(let i=0;i<dust.length;i+=3){dust[i]=random()*80;dust[i+1]=random()*80;dust[i+2]=-13.3+random()*12.6;}
 const geo=new T.BufferGeometry();geo.setAttribute('position',new T.BufferAttribute(dust,3));
 const silt=new T.PointsMaterial({size:.012,color:0xa9c5bd,transparent:true,depthWrite:false,opacity:.24});
 silt.onBeforeCompile=materials.bindMote;
 const motes=new T.Points(geo,silt);motes.frustumCulled=false;scene.add(motes);
 return {
   async prepare(count){await loadSchool(count);return habitat;},
   refreshSchool:updateSchool,
   dispose(){disposed=true;overlay?.dispose();},
   update(t){
     updateSchool();
     const drift=materials.moteDrift(t);
     motes.position.set(drift.x,drift.y,drift.z);
   }
 };
}
// Sparse palms share two indexed meshes and each has its own wind sample.
function islandPalms(T,land,terrain,center,textures,materials){
 const trees=[[-37,-7.4,6.8],[-31,-2.9,8.2],[-20,-2.2,6.4],[-13.8,-4.2,5.8],
   [-40,-14.6,5.6],[-35,-21.8,4.6],[-31.2,-22.5,7.6],[-28.9,-23.1,4.7],
   [-16,-22.3,6.4],[-8,-18,7.2],[-12,4,6.4],[-19,13,7.4],[2,18,6.1],
   [15,12,8.3],[21,6,6.7],[25,-4,7.6],[9,-13,6.3],[5,-16,8.1],[-2,-8,7.7]];
 const crowns=[
   {fronds:12,upright:2,aged:3,length:1.17,width:.86,drop:1.34,phase:1.1,tone:.36},
   {fronds:19,upright:7,aged:2,length:1.06,width:1.19,drop:.64,phase:2.5,tone:.73},
   {fronds:14,upright:4,aged:2,length:.76,width:1.04,drop:.83,phase:.5,tone:.81},
   {fronds:17,upright:3,aged:6,length:1.01,width:.71,drop:1.35,phase:3.4,tone:.21},
   {fronds:10,upright:4,aged:1,length:.91,width:1.24,drop:.74,phase:5.1,tone:.58},
 ];
 let seed=2897;
 const random=()=>{seed=(Math.imul(seed,1664525)+1013904223)>>>0;return seed/4294967296;};
 const tau=2*Math.PI,palmTime={value:0},palmWind={value:trees.map(()=>new T.Vector2())};
 const makeBatch=()=>({positions:[],colors:[],flex:[],indices:[],uv:[]});
 const trunks=makeBatch(),fronds=makeBatch();
 const trunkCapsules=[];
 // Two sections per curved trunk fit the 40-capsule flight input.
 const trunkBands=[0,.45,1];
 function vertex(batch,p,color,tree,flex,tip,shade){
   const index=batch.positions.length/3;
   batch.positions.push(p.x,p.y,p.z);batch.colors.push(color.r*shade,color.g*shade,color.b*shade);
   batch.flex.push(tree,flex,tip);return index;
 }
 function blade(base,tip,width,color,tree,span){
   const middle=base.clone().lerp(tip,.5),d=tip.clone().sub(base);
   const across=new T.Vector3(-d.y,d.x,0).normalize().multiplyScalar(width);
   const midSpan=Math.min(1,span+.12),tipSpan=Math.min(1,span+.24);
   const a=vertex(fronds,base,color,tree,1,span,.70);
   vertex(fronds,middle.clone().add(across),color,tree,1,midSpan,.80);
   vertex(fronds,middle.clone().sub(across),color,tree,1,midSpan,.96);
   middle.z+=width*.38;
   vertex(fronds,middle,color,tree,1,midSpan,1.10);
   vertex(fronds,tip,color,tree,1,tipSpan,.91);
   fronds.indices.push(a,a+1,a+3,a,a+3,a+2,a+3,a+1,a+4,a+3,a+4,a+2);
 }
 function bendPalm(shader){
   materials.bindPalm(shader,palmTime,palmWind,trees.length);
 }
 const bark=new T.Color(0xc3b3a0),oldLeaf=new T.Color(0xa6943b),newLeaf=new T.Color(0x83a841),matureLeaf=new T.Color(0x45682c);
 const up=new T.Vector3(0,0,1);
 for(const [i,[x,y,height]] of trees.entries()){
   const z=terrain(x,y)-.13;
   const outer=i>=crowns.length;
   const lean=(i===0?.40:.09+(outer?.42:.22)*random())*height;
   const az=outer?Math.atan2(y,x)+random()*1.6-.8:random()*tau;
   const dx=Math.cos(az)*lean,dy=Math.sin(az)*lean,thickness=.16+.085*random();
   const trunkRadius=u=>thickness*(1-.43*u+.46*Math.exp(-24*u)+.18*u**8);
   const trunkCenter=u=>{
     const bend=u<.45?u*.59:.2655+(u-.45)*(.7345/.55);
     return [x+dx*bend,y+dy*bend,z+height*u];
   };
   const worldTrunkCenter=u=>{
     const [east,north,up]=trunkCenter(u);
     return [center[0]+east,center[1]+north,up];
   };
   for(let band=1;band<trunkBands.length;band++){
     const a=trunkBands[band-1],b=trunkBands[band];
     trunkCapsules.push([...worldTrunkCenter(a),...worldTrunkCenter(b),trunkRadius((a+b)/2)]);
   }
   const sides=9,stride=sides+1,rings=Math.ceil(height*(outer?4:11)),first=trunks.positions.length/3;
   for(let row=0;row<=rings;row++){
     const u=row/rings,[east,north,up]=trunkCenter(u);
     const radius=trunkRadius(u)*(row%3===0?1.065:1);
     for(let edge=0;edge<=sides;edge++){
       const a=tau*edge/sides;
       vertex(trunks,new T.Vector3(east+Math.cos(a)*radius,north+Math.sin(a)*radius,up),
         bark,i,u,0,(row%3===0?.83:.97)+.08*Math.sin(a*3.+i));
       trunks.uv.push(edge/sides+i*.37,height*u*.7);
       if(row&&edge){
         const next=first+(row-1)*stride+edge,prev=next-1;
         trunks.indices.push(prev,next,prev+stride,next,next+stride,prev+stride);
       }
     }
   }
   const head=new T.Vector3(x+dx,y+dy,z+height),crown=crowns[i%crowns.length],phase=crown.phase+.25*random();
   for(let j=0;j<crown.fronds;j++){
     const upright=j<crown.upright,weathered=j>=crown.fronds-crown.aged;
     const a=phase+j*2.39996+(random()-.5)*.79;
     const forward=new T.Vector3(Math.cos(a),Math.sin(a),0),side=new T.Vector3(-forward.y,forward.x,0);
     const length=crown.length*((upright?1.12:1.8)+1.47*random())*(.9+.19*Math.cos(a-phase));
     const rise=(upright?1.01:.22)+.66*random();
     const fall=crown.drop*(upright?.05:weathered?1.65+.64*random():.69+.81*random());
     const shade=matureLeaf.clone().lerp(weathered?oldLeaf:newLeaf,
       weathered?.61+.34*random():Math.min(1,crown.tone*(.70+.46*random())));
     const point=u=>head.clone().addScaledVector(forward,length*u)
       .addScaledVector(side,.22*Math.sin(a+j)*u*u).addScaledVector(up,rise*Math.sin(Math.PI*u*.77)-fall*u**3);
     const ribs=Math.round((outer?8:15)+5*crown.width+2*random()),stemStart=fronds.positions.length/3;
     for(let step=0;step<=ribs;step++){
       const u=step/ribs,p=point(u),stem=.017*(1-u)+.002;
       vertex(fronds,p.clone().addScaledVector(side,stem),oldLeaf,i,1,u,.88);
       vertex(fronds,p.clone().addScaledVector(side,-stem),oldLeaf,i,1,u,.88);
       if(step){const n=stemStart+2*step;fronds.indices.push(n-2,n-1,n,n,n-1,n+1);}
     }
     for(let step=0;step<ribs;step++)for(const flip of [-1,1]){
       const u=.12+.84*(step+(flip===1?.34:0))/ribs,p=point(u);
       if(weathered&&random()<.12)continue;
       const spread=crown.width*(.36+.47*Math.sin(Math.PI*u))*(1-u)**.63*(.82+.34*random());
       const tip=p.clone().addScaledVector(forward,.42*spread+.10*u).addScaledVector(side,flip*spread);
       tip.z-=spread*(upright?.11:.44)+.16*u*u;
       blade(p,tip,.139*crown.width*(1-.51*u)*(.84+.32*random()),shade,i,u);
     }
   }
 }
 for(const [name,batch,doubleSide] of [
   ['Curved coconut trunks',trunks,false],['Coconut palm fronds',fronds,true]
 ]){
   const geometry=new T.BufferGeometry(),{positions,colors,indices,flex}=batch;
   geometry.setAttribute('position',new T.Float32BufferAttribute(positions,3));
   geometry.setAttribute('color',new T.Float32BufferAttribute(colors,3));
   geometry.setIndex(indices);geometry.computeVertexNormals();geometry.computeBoundingSphere();
   const material=new T.MeshStandardMaterial({vertexColors:true,roughness:doubleSide?.75:.92,
     side:doubleSide?T.DoubleSide:T.FrontSide});
   if(batch===trunks){
     geometry.setAttribute('uv',new T.Float32BufferAttribute(batch.uv,2));
     material.map=textures.palmBark;material.bumpMap=textures.palmHeight;material.bumpScale=.048;
   }
   geometry.setAttribute('palmBend',new T.Float32BufferAttribute(flex,3));
   geometry.boundingSphere.radius+=1.6;
   material.onBeforeCompile=bendPalm;
   const mesh=new T.Mesh(geometry,material);mesh.name=name;land.add(mesh);
   mesh.customDepthMaterial=new T.MeshDepthMaterial({depthPacking:T.RGBADepthPacking});
   mesh.customDepthMaterial.onBeforeCompile=bendPalm;
 }
 land.userData.palmTrunkCapsules=trunkCapsules;
 land.userData.chartTerrain.palms=trees.map(([x,y,h])=>[center[0]+x,center[1]+y,h]);
 const gust=new T.Vector2();
 let previousTime;
 return (time,sampleWind)=>{
   const gain=previousTime===undefined||time<previousTime?1:1-Math.exp(-(time-previousTime)/.24);
   palmTime.value=previousTime=time;
   trees.forEach(([x,y],i)=>{
     sampleWind(center[0]+x,center[1]+y,gust);
     palmWind.value[i].lerp(gust,gain);
   });
 };
}

function coastalRockMaps(T,land){
 const loader=new T.TextureLoader(),materials=new Set();
 land.traverse(object=>{if(object.isMesh&&object.userData.shoreRock)materials.add(object.material);});
 let disposed=false;
 const textures=['albedo','normal','roughness'].map((channel,index)=>{
   const texture=loader.load('assets/island/coastal-rock-'+channel+'.webp',value=>{
     if(disposed)value.dispose();
   },undefined,error=>console.warn('Coastal rock texture unavailable',channel,error));
   texture.wrapS=texture.wrapT=T.RepeatWrapping;
   texture.repeat.set(2,1);
   texture.flipY=false;
   if(index===0)texture.colorSpace=T.SRGBColorSpace;
   return texture;
 });
 for(const material of materials){
   [material.map,material.normalMap,material.roughnessMap]=textures;
   material.normalScale.set(.66,.66);
   material.roughness=1;
   material.metalness=0;
   material.needsUpdate=true;
 }
 return ()=>{
   disposed=true;
   for(const material of materials)material.dispose();
   textures.forEach(texture=>texture.dispose());
 };
}

// The enlarged survey overlaps the old harbor grid. Use shared vertices
// across the join, with each region's own collision triangle diagonal.
function fitIslandSurvey(T,shelf){
 const {center,columns,rows,width,height}=shelf;
 const {min,step}=harborBed;
 const east=center[0]+width/2,north=center[1]+height/2;
 const axis=end=>[-250,...Array.from({length:(end-min)/step+1},(_,i)=>min+i*step),250];
 const xs=axis(east),ys=axis(north),stride=xs.length;
 const points=[],sand=[],bed=[],colors=[];
 for(let j=0;j<ys.length;j++)for(let i=0;i<stride;i++){
   const x=xs[i],y=ys[j],k=j*stride+i;
   const z=harborBed.surfaceHeight(x,y);
   points.push(x,y,z);
   colors.push(.75,.62,.4);
   if(!i||!j)continue;
   const a=k-stride-1,b=k-stride,c=k-1;
   if(i>stride-columns-2&&i<stride-1&&j>ys.length-rows-2&&j<ys.length-1)
     sand.push(a,b,c,c,b,k);
   else bed.push(a,b,k,a,k,c);
 }
 const geo=new T.BufferGeometry();
 geo.setAttribute('position',new T.Float32BufferAttribute(points,3));
 geo.setAttribute('color',new T.Float32BufferAttribute(colors,3));
 geo.setIndex(sand.concat(bed));
 geo.userData.reflectionRange={start:0,count:sand.length};
 geo.computeVertexNormals();geo.computeBoundingSphere();geo.computeBoundingBox();
 return geo;
}

const rubbleAnchors=[2,4,5,7,9,11,15,17,21,24,28,29,32,37,39,40,42,43,44];

// Small fragments partly buried around exposed boulders and reef outcrops.
// Only the full boulders participate in hull and diver contact.
function beachRubble(T,rocks,terrain,center){
 const anchors=rubbleAnchors.map(id=>{
   const [east,north]=harborBed.boulders[id-1];
   return [east-center[0],north-center[1]];
 });
 const patches=[...anchors,[-40,-33],[-44,-31],[-50,-27],[18,-33],[26,30]];
 const ridges=[[-37,-31],[-36,-28],[-35,-25],[-34,-22],[1,-51],[5,-52],[10,-51],
    [14,-48],[16,-45],[18,-41],[15,-37],[12,-33],[10,-45],[7,-48],[3,-48]];
 const stones=new T.InstancedMesh(rocks.geometry,rocks.material,(patches.length+ridges.length)*19);
 stones.name='Beach pebbles and reef rubble';
 stones.userData.sceneryDetail=true;
 let seed=311,k=0;
 const rand=()=>{seed=(Math.imul(seed,1664525)+1013904223)>>>0;return seed/4294967296;};
 const pose=new T.Object3D(),tint=new T.Color();
 for(const point of [...patches,...ridges]){
   const [cx,cy]=point,headland=ridges.includes(point);
   const dir=rand()*Math.PI;
   for(let i=0;i<19;i++){
     const r=.42+2.2*rand()**2,angle=dir+(rand()-.5)*2.5+(i%2)*Math.PI;
     const x=cx+r*Math.cos(angle),y=cy+r*Math.sin(angle),z=terrain(x,y);
     if(z>(headland?1.4:.43)||z< -7)continue;
     const size=headland?.17+1.18*rand()**2:.038+(.24*rand()**2)*(1.2-.25*r);
     pose.position.set(x,y,z-.055*size);
     pose.rotation.set(.33*rand(),.36*rand(),angle);
     pose.scale.set(size,size*(.43+.5*rand()),size*(.22+.43*rand()));
     pose.updateMatrix();
     const v=.13+.45*rand();
     stones.setColorAt(k,tint.setRGB(v,.98*v,.93*v));
     stones.setMatrixAt(k++,pose.matrix);
   }
 }
 stones.count=k;stones.computeBoundingSphere();
 return stones;
}

// Low fractured blocks follow the surveyed granite apron. The broad
// ledges are part of the terrain, the smaller talus dresses their faces.
function graniteShore(T,land,terrain){
  const stone=new T.MeshStandardMaterial({roughness:.9});
  let seed=12349;
  const rand=()=>((seed=Math.imul(seed,1664525)+1013904223>>>0)/4294967296);
  const sets=[],tint=new T.Color(),pose=new T.Object3D();
  for(let i=0;i<4;i++){
    const g=new T.DodecahedronGeometry(1,i<2?0:1);
    const {position,uv}=g.attributes;
    for(let j=0;j<position.count;j++){
      const x=position.getX(j),y=position.getY(j),z=position.getZ(j);
      const d=1+.12*Math.sin(x*4+i+2*y)*Math.cos(6*y-z);
      position.setXYZ(j,d*x+.16*z,y*d,Math.min(.64,z*d)+x*.13-y*.07);
      uv.setXY(j,.54*(x+.51*z),y+.56*z);
    }
    g.computeVertexNormals();g.computeBoundingSphere();
    const mesh=new T.InstancedMesh(g,stone,1200);
    mesh.count=0;mesh.name='Fractured granite';mesh.userData.shoreRock=true;
    mesh.userData.sceneryDetail=true;
    mesh.receiveShadow=true;mesh.castShadow=i<2;
    sets.push(mesh);land.add(mesh);
  }
  for(let j=0;j<23000;j++){
    const x=-50+rand()*90,y=-57+rand()*92;
    if(x>25&&Math.abs(y)<13+rand()*4)continue;
    const h=terrain(x,y),cape=y< -28&&x> -38;
    if(h< -1.58||h>(cape?2.68:1.56))continue;
    if(x> -23&&x< -16&&y< -24&&y> -40)continue;
    if(x> -30&&x< -4&&y> -27&&y< -18)continue;
    const group=.5+.27*Math.sin(x*.81+.47*y)+.23*Math.cos(y*.69-.55*x);
    if(rand()>(cape?.56:.36)+.56*group)continue;
    const i=Math.floor(rand()*4),mesh=sets[i];
    if(mesh.count===mesh.instanceMatrix.count)continue;
    const r=(.25+rand()**2*(i<2?1.73:1.02))*(.61+.65*group);
    pose.position.set(x,y,h-.17*r);
    pose.scale.set(1.23*r,(.53+.46*rand())*r,(.49+.58*rand())*r);
    pose.rotation.set(rand()*.6-.3,.12+rand()*.36,-.42+.28*Math.sin(x*.39)+rand()*.72);
    pose.updateMatrix();
    const v=(.41+rand()*.51)*(h<.25?.52:1);
    mesh.setColorAt(mesh.count,tint.setRGB(v*.83,v*.91,v));
    mesh.setMatrixAt(mesh.count++,pose.matrix);
  }
  for(const mesh of sets)mesh.computeBoundingSphere();
  return ()=>{for(const mesh of sets){mesh.geometry.dispose();mesh.dispose();}};
}

function coast(T,scene,shell,instanceRocks=true,materials){
 const land=new T.Group();scene.add(land);
 const {shelf}=harborBed,asset=shell.children.find(node=>node.userData.shelf);
 const {islandPadTop}=asset.userData;
 const {center,columns,rows,width,height}=shelf;
 const geo=fitIslandSurvey(T,shelf);
 const terrain=(x,y)=>shelf.plane(center[0]+x,center[1]+y)?.height??harborBed.datum;
 land.userData.chartTerrain={center,height:terrain,shelf,rocks:[]};
 const bedPixels=new Uint8Array(4*shelf.samples.length);
 for(let i=0;i<shelf.samples.length;i++)bedPixels[4*i]=Math.round(255*(shelf.samples[i]+13.7)/18);
 const bedTexture=new T.DataTexture(bedPixels,columns+1,rows+1);
 bedTexture.minFilter=bedTexture.magFilter=T.LinearFilter;bedTexture.needsUpdate=true;
 land.userData.bed={texture:bedTexture,bounds:new T.Vector4(center[0]-width/2,center[1]-height/2,width,height)};
 const bottom=new T.Mesh(geo,new T.MeshStandardMaterial({vertexColors:true,roughness:.86}));
 bottom.name='Harbor bathymetry';land.userData.sand=bottom;land.userData.islandPadTop=islandPadTop;
 land.position.set(...center,0);bottom.position.set(-center[0],-center[1],0);land.add(bottom);
 const boulders=[];
 shell.traverse(object=>{if(object.userData.shoreRock)boulders.push(object);});
 if(boulders.length!==harborBed.boulders.length)throw new Error('Ocean boulder mesh count differs from the Modelica collision survey.');
 function rockPose(target,index){
   const [east,north,up,,a,b,c,d,e,f,g,h,i]=harborBed.boulders[index];
   target.set(a,b,c,0,d,e,f,0,g,h,i,0,0,0,0,1).invert().setPosition(east-center[0],north-center[1],up);
   land.userData.chartTerrain.rocks.push(target.clone());
   return target;
 }
 if(instanceRocks&&boulders.length){
   const rocks=new T.InstancedMesh(boulders[0].geometry,new T.MeshStandardMaterial({roughness:.93}),boulders.length);
   const pose=new T.Matrix4(),tint=new T.Color(),neutral=new T.Color(1,1,1);
   boulders.forEach((rock,i)=>{
     rocks.setColorAt(i,tint.copy(rock.material.color).lerp(neutral,.69));
     rocks.setMatrixAt(i,rockPose(pose,i));
   });
   rocks.name='Surveyed shoreline boulders';
   rocks.userData.shoreRock=true;rocks.userData.shoreCollider=true;rocks.computeBoundingSphere();
   const fragments=beachRubble(T,rocks,terrain,center);
   land.add(rocks,fragments);
   land.userData.disposeRockInstances=()=>{fragments.dispose();rocks.dispose();};
 }else for(const [i,source] of boulders.entries()){
   const material=source.material.clone();
   material.color.lerp(new T.Color(1,1,1),.69);
   const rock=new T.Mesh(source.geometry,material);
   rockPose(rock.matrix,i);
   rock.matrixAutoUpdate=false;rock.userData.shoreRock=true;rock.userData.shoreCollider=true;land.add(rock);
 }
 const disposeGranite=graniteShore(T,land,terrain);
 const disposeMaps=coastalRockMaps(T,land);
 land.userData.disposeRockMaps=()=>{disposeGranite();disposeMaps();};
 const textures=islandTextures(T);
 land.userData.terrainTextures=textures;
 land.userData.updatePalms=islandPalms(T,land,terrain,center,textures,materials);
 return land;
}
