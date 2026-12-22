// Modified by Rumoca for tiered ocean optics, foam, sky and capture lifecycle.
const bowAtlasLayout={width:80,height:64,coarse:1,foam:35};
const wakeFadeStart=.35,wakeFadeEnd=.49;
function periodicWakeWeight(distance,period){
  const f=Math.max(0,Math.min(1,(distance/period-wakeFadeStart)/(wakeFadeEnd-wakeFadeStart)));
  return 1-f*f*(3-2*f);
}
const oceanHeightGLSL=`
 // Packed high/low bytes must reach the decode without sampler precision loss.
 uniform highp sampler2D tile;uniform float blend,tide;
 uniform vec4 swell,boat; uniform vec2 swellCenter;
 // The descending face along the wind is sheltered. Crosswind swells
 // leave the short waves exposed on both faces.
 float harborGain(vec2 p){
   return .32+.68*smoothstep(.45,1.1,length((p-vec2(46.,17.))/vec2(27.,16.)));
 }
 float swellExposure(vec2 p,vec2 windDirection){
   float phase=swell.y+dot(p-swellCenter,swell.zw);
   float lee=-swell.x*cos(phase)*dot(swell.zw,windDirection);
   return harborGain(p)*(1.-.62*smoothstep(.015,.15,lee));
 }
 uniform highp sampler2D spectrumMap,incidentMap,bowMap,swimmerWater;
 uniform vec4 whalePatch,sharkPatch,whalePatchPrevious,sharkPatchPrevious;
 uniform vec2 swimmerBlend;uniform vec4 swimmerFin;uniform float swimmerHalfFloat;
 vec4 animalWave(vec2 p,vec4 region){
   if(region.z<=0.)return vec4(0.);
   vec2 q=(p-region.xy)/region.z;
   float edge=max(abs(q.x),abs(q.y));
   if(edge>=.48)return vec4(0.);
   vec4 data=texture2D(swimmerWater,vec2(.5+q.x,(.5+q.y+region.w)*.25));
   if(swimmerHalfFloat<.5)data=vec4((255.*data.r-128.)/254.,data.g,(255.*data.ba-128.)/127.);
   return (1.-smoothstep(.38,.48,edge))*data;
 }
 vec4 wildlifeWave(vec2 p){
   vec4 whale=mix(animalWave(p,whalePatchPrevious),animalWave(p,whalePatch),swimmerBlend.x);
   if(max(sharkPatch.z,sharkPatchPrevious.z)<=0.)return whale;
   float a=swimmerBlend.y;
   vec2 fin=swimmerFin.xy-(1.-a)*swimmerFin.zw;
   vec2 shift=(1.-smoothstep(.45,1.30,distance(p,fin)))*swimmerFin.zw;
   return whale+mix(animalWave(p-a*shift,sharkPatchPrevious),animalWave(p+(1.-a)*shift,sharkPatch),a);
 }
 uniform vec2 spectrumDrift;
 uniform float spectrumPeriod,spectrumBlend,wakeAvailable,bowAvailable,bowLength,hullSpectrumOnly,bowFoamSpacing,bowFoamAvailable;
 uniform vec4 bowFoamBounds;
 const vec2 bowAtlasSize=vec2(${bowAtlasLayout.width}.,${bowAtlasLayout.height}.);
 vec2 spectralUV(vec2 p){return (p-spectrumDrift)/spectrumPeriod+vec2(.5/64.);}
 float elevationSample(highp sampler2D map,vec2 uv){
   vec4 pair=texture2D(map,uv);
   vec2 weights=vec2(65280.,255.);
   return (mix(dot(pair.rg,weights),dot(pair.ba,weights),spectrumBlend)-32768.)/8192.;
 }
 // Keep a separate ambient sample for whitecaps. The full height still
 // includes hull displacement for rendering and surface probes.
 vec2 spectralElevations(vec2 p){
   if(spectrumPeriod<=0.)return vec2(0.);
   vec2 uv=spectralUV(p);
   if(wakeAvailable<.5)return vec2(elevationSample(spectrumMap,uv));
   float incident=hullSpectrumOnly>.5?0.:elevationSample(incidentMap,uv);
   float falloff=smoothstep(${wakeFadeStart},${wakeFadeEnd},length(p-boat.xy)/spectrumPeriod);
   if(falloff>=1.)return vec2(incident);
   return vec2(mix(elevationSample(spectrumMap,uv),incident,falloff),incident);
 }
 bool nearBowField(vec2 p,float radius){
   #ifdef DISABLE_BOW_FIELD
   return false;
   #else
   vec2 r=p-boat.xy;
   return bowAvailable>.5&&dot(r,r)<radius*radius;
   #endif
 }
 vec2 bowLocal(vec2 p){
   vec2 r=p-boat.xy,forward=vec2(cos(boat.z),sin(boat.z));
   return vec2(dot(r,forward),dot(r,vec2(-forward.y,forward.x)));
 }
 float bowElevation(vec2 p){
   if(!nearBowField(p,.5*bowLength))return 0.;
   return elevationSample(bowMap,(mod(bowLocal(p)*(32./bowLength),32.)+vec2(${bowAtlasLayout.coarse+.5},1.5))/bowAtlasSize);
 }
 float bowFoamCoverage(vec2 local){
   vec2 margin=min(local-bowFoamBounds.xy,bowFoamBounds.zw-local);
   float edge=smoothstep(0.,.20,min(margin.x,margin.y));
   if(edge<=0.)return 0.;
   vec2 index=(local-bowFoamBounds.xy)/bowFoamSpacing;
   vec2 foam=texture2D(bowMap,(index+vec2(${bowAtlasLayout.foam+.5},1.5))/bowAtlasSize).rg;
   return edge*mix(foam.x,foam.y,spectrumBlend);
 }
 vec2 sampledHeightsAt(vec2 p){
  vec4 data=texture2D(tile,p/64.+vec2(.5/32.));
  return spectralElevations(p)+mix(dot(data.rg,vec2(255.*256.,255.)),dot(data.ba,vec2(255.*256.,255.)),blend)*16./65535.-8.;
 }
 float backgroundHeightAt(vec2 p){return tide+harborGain(p)*(swell.x*sin(swell.y+dot(p-swellCenter,swell.zw))+sampledHeightsAt(p).x);}
 float heightAt(vec2 p){return backgroundHeightAt(p)+bowElevation(p)+wildlifeWave(p).x;}
 `;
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
 const material=new T.ShaderMaterial({transparent:true,depthWrite:false,uniforms:{...water.U,rainWind:{value:new T.Vector2()}},
 vertexShader:`attribute float tail;varying float opacity;uniform float tm,under;uniform vec2 cloudTravel,lightning,rainWind;
 ${oceanHeightGLSL}
 void main(){
   vec3 span=vec3(28.,28.,18.);
   float speed=9.+4.*position.x;
   vec3 drift=vec3(cloudTravel,-tm*speed);
   vec3 p=cameraPosition+mod(position*span+drift-cameraPosition+.5*span,span)-.5*span;
   p+=tail*vec3(-rainWind*.017,speed*.017);
   float distanceFade=1.-smoothstep(10.,14.,distance(p,cameraPosition));
   opacity=(1.-under)*distanceFade*smoothstep(0.,.12,p.z-heightAt(p.xy))*(.23+.16*position.y+.25*lightning.y);
   gl_Position=projectionMatrix*viewMatrix*vec4(p,1.);
 }`,
 fragmentShader:`varying float opacity;void main(){gl_FragColor=vec4(.67,.76,.83,opacity);}`});
 const rain=new T.LineSegments(geometry,material);rain.frustumCulled=false;rain.visible=false;rain.renderOrder=2;
 scene.add(rain);return rain;
}
// Shared sky radiance for the dome and the water reflection. World Z is up.
const skyNoiseGLSL=`float hash(vec2 p){return fract(sin(dot(p,vec2(127.1,311.7)))*43758.54);}
float noise2(vec2 p){vec2 i=floor(p),f=fract(p); f=f*f*(3.-2.*f);return mix(mix(hash(i),hash(i+vec2(1,0)),f.x),mix(hash(i+vec2(0,1)),hash(i+1.),f.x),f.y);}
float cloud(vec2 p){return noise2(p)*.53+noise2(p*2.1)*.27+noise2(p*4.3)*.13+noise2(p*8.9)*.07;}
`;
const skyGLSL=cloudsGLSL=>`
uniform vec3 sunDir;
uniform vec3 moonDir;
uniform float tm;
uniform float storm;
uniform vec2 cloudTravel,lightning;
${skyNoiseGLSL}
${cloudsGLSL}
vec4 skyRadiance(vec3 d){
 float day=smoothstep(-.12,.18,sunDir.z), dusk=1.-smoothstep(.03,.48,abs(sunDir.z));
 float h=1.-exp(-3.6*pow(max(d.z,0.),.83));
 vec3 horizon=mix(vec3(.022,.041,.077),mix(vec3(.56,.72,.86),vec3(1.,.46,.21),dusk),day);
 vec3 zenith=mix(vec3(.002,.006,.025),vec3(.038,.181,.438),day);
 vec3 c=mix(horizon,zenith,h);
 float sd=max(dot(d,sunDir),0.),md=max(dot(d,moonDir),0.);
 c+=day*vec3(1.,.82,.62)*(.36*pow(sd,18.)+.86*pow(sd,160.)+2.5*pow(sd,1400.));
 c+=vec3(.72,.81,1.)*smoothstep(.99989,.99996,md)*smoothstep(0.,.025,moonDir.z)
    *(0.65+0.35*noise2(d.xy*430.));
 c+=vec3(.6,.76,.96)*step(.9986,hash(floor(d.xy/(.7+abs(d.z))*650.)))*(1.-day)*smoothstep(.05,.3,d.z);
 vec2 field=d.xy/max(.045,d.z)*1.45+-cloudTravel*.001;
 float clouds=smoothstep(.51-.14*storm,.72-.18*storm,cloud(field))*smoothstep(.025,.22,d.z);
 vec3 vapor=mix(vec3(.028,.04,.065),mix(vec3(.87,.91,.92),vec3(1.,.71,.48),dusk),day);
 vec3 fair=mix(c,vapor,clouds*.81);
 if(storm<.001)return oceanDetail<.5?vec4(fair,1.-clouds*.81):fairWeather(d,c,vapor,day);
 // Trace a curved layer. Finite grazing paths leave a misty horizon.
 vec3 view=normalize(vec3(d.xy,max(0.,d.z)));
 float earth=160.,mu=view.z*earth;
 float entry=-mu+sqrt(mu*mu+2.*earth*.68+.68*.68);
 float exitRay=-mu+sqrt(mu*mu+2.*earth*1.52+1.52*1.52);
 float stepLen=(exitRay-entry)/12.,through=1.;
 vec3 scatter=vec3(0.);
 for(int i=0;i<12;i++){
   vec3 q=view*(entry+(float(i)+.5)*stepLen);
   float altitude=(length(q+vec3(0.,0.,earth))-earth-.68)/.84;
   vec3 coord=q*vec3(.65,.65,1.7)+-vec3(cloudTravel*.001,0.);
   float density=stormDensity(coord,altitude);
   float shade=exp(-2.6*density-1.4*stormDensity(coord+sunDir*.32,altitude+.18));
   vec3 light=mix(vec3(.036,.051,.071),vec3(.39,.43,.45)+dusk*vec3(.34,.14,.025),shade);
   float absorbed=1.-exp(-density*stepLen*6.);
   scatter+=through*absorbed*light;through*=1.-absorbed;
 }
 vec3 base=scatter+through*mix(horizon,zenith,.7*h);
 float haze=exp(-max(d.z,0.)*15.);
 base=mix(base,vec3(.22,.28,.30),haze*.79);
 float shelf=1.-through;
 float blink=lightning.y,az=atan(d.y,d.x),strike=lightning.x;
 float epoch=floor(tm/14.);
 float line=strike+.034*sin(d.z*63.+epoch)+.009*sin(d.z*174.);
 float bolt=exp(-abs(atan(sin(az-line),cos(az-line)))*500.)*smoothstep(.004,.025,d.z)*(1.-smoothstep(.18,.24,d.z));
 float arc=atan(sin(az-strike),cos(az-strike));
 base+=blink*(vec3(.72,.76,.95)*exp(-5.*arc*arc-8.*pow(d.z-.22,2.))*shelf+vec3(2.8,2.7,2.5)*bolt);
 return vec4(mix(fair,base*(.45+.55*day),storm),(1.-clouds*.81)*(1.-storm));
}
`;
// Rasterize the disturbed stern water in current-relative coordinates.
function sternFoamField(uniforms){
 const size=256,bytes=new Uint8Array(size*size*4);
 const map=new THREE.DataTexture(bytes,size,size);
 map.minFilter=map.magFilter=THREE.LinearFilter;
 const region=new THREE.Vector4();
 uniforms.sternFoamMap={value:map};uniforms.sternFoamRegion={value:region};
 const ramp=(x)=>{x=Math.min(1,Math.max(0,x));return x*x*(3-2*x);};
 function clear(){region.set(0,0,0,0);}
 function sample(...trails){
   const segments=[];
   let eastMin=Infinity,northMin=Infinity,eastMax=-Infinity,northMax=-Infinity;
   for(const trail of trails)for(let i=4;i<(trail?.length??0);i+=4){
     const j=i-4,east=trail[j],north=trail[j+1];
     const opacityA=trail[j+2],opacityB=trail[i+2];
     if(opacityA<=0||opacityB<=0||Math.max(opacityA,opacityB)<.015)continue;
     const dx=trail[i]-east,dy=trail[i+1]-north,length2=dx*dx+dy*dy;
     if(length2<.02**2)continue;
     const widthA=trail[j+3],widthB=trail[i+3],width=Math.max(widthA,widthB);
     const left=Math.min(east,trail[i])-width,right=Math.max(east,trail[i])+width;
     const bottom=Math.min(north,trail[i+1])-width,top=Math.max(north,trail[i+1])+width;
     eastMin=Math.min(eastMin,left);eastMax=Math.max(eastMax,right);
     northMin=Math.min(northMin,bottom);northMax=Math.max(northMax,top);
     segments.push({east,north,dx,dy,length2,opacityA,opacityB,widthA,widthB,left,right,bottom,top});
   }
   if(!segments.length){clear();return;}
   const width=Math.max(12,eastMax-eastMin+1),height=Math.max(12,northMax-northMin+1);
   const east=.5*(eastMin+eastMax-width),north=.5*(northMin+northMax-height);
   const stepE=width/size,stepN=height/size;
   bytes.fill(0);
   for(const {east:segmentEast,north:segmentNorth,dx,dy,length2,opacityA,opacityB,widthA,widthB,left,right,bottom,top} of segments){
     const i0=Math.max(0,Math.ceil((left-east)/stepE-.5));
     const i1=Math.min(size-1,Math.floor((right-east)/stepE-.5));
     const j0=Math.max(0,Math.ceil((bottom-north)/stepN-.5));
     const j1=Math.min(size-1,Math.floor((top-north)/stepN-.5));
     const startX=east+(i0+.5)*stepE-segmentEast,du=dx/length2,dv=dy/length2;
     const widthDelta=widthB-widthA,opacityDelta=opacityB-opacityA;
     for(let row=j0;row<=j1;row++){
       const y=north+(row+.5)*stepN-segmentNorth;
       let x=startX;
       for(let col=i0;col<=i1;col++,x+=stepE){
         const t=Math.min(1,Math.max(0,x*du+y*dv));
         const offX=x-t*dx,offY=y-t*dy,span=widthA+widthDelta*t;
         const normalized2=(offX*offX+offY*offY)/(span*span);
         if(normalized2>=.83)continue;
         const edge=1-ramp((normalized2-.06)/.77);
         const opacity=opacityA+opacityDelta*t;
         const k=4*(row*size+col),value=Math.round(255*edge*opacity);
         if(value>bytes[k])bytes[k]=value;
       }
     }
   }
   region.set(east,north,1/width,1/height);map.needsUpdate=true;
 }
 return {sample,clear,dispose:()=>map.dispose()};
}
// Each stern feeds an independent track. The water material samples both on its own displaced surface.
function sailingFoam(uniforms,field){
 const count=52,tracks=[[],[]],coverage=[new Float32Array(4*count),new Float32Array(4*count)];
 let stamp;
 function clear(){
   for(const track of tracks)track.length=0;
   stamp=undefined;
 }
 function sample(strips,time,speed,cat){
   if(!strips||time===stamp)return;
   const drift=uniforms.spectrumDrift.value,dx=drift.x,dy=drift.y;
   if(stamp!==undefined&&(time<stamp||time-stamp>.26))clear();
   stamp=time;
   for(let h=0;h<tracks.length;h++){
     const track=tracks[h],i=18*h;
     if(h===0||cat){
       const aft=strips[i+2],inboard=.42*strips[i+5],wet=aft+inboard;
       const spacing=Math.hypot(strips[i+3]-strips[i],strips[i+4]-strips[i+1]);
       const area=Math.max(0,wet)/Math.max(.1,spacing);
       // Normalize the volume of disturbed water per second to opacity.
       const speedAhead=Math.max(0,speed),flux=area*speedAhead;
       const strength=Math.min(1,flux/.11);
       const breaking=cat?strength*Math.max(0,Math.min(1,(speedAhead-4.0)/5.0)):0;
       const forward=wet>1e-9?inboard/wet:0;
       const east=strips[i]+forward*(strips[i+3]-strips[i]);
       const north=strips[i+1]+forward*(strips[i+4]-strips[i+1]);
       track.unshift([east-dx,north-dy,time,strength,breaking]);
       if(track.length>count)track.pop();
     }
     const values=coverage[h];
     for(let j=0;j<track.length;j++){
       const [east,north,born,strength,breaking]=track[j],age=Math.max(0,time-born);
       const width=(cat?.16:.20)+.16*strength+.08*age+breaking*(.28+.34*(1-Math.exp(-1.6*age)));
       const fade=Math.min(1,Math.max(0,(age-3.6)/1.4));
       values[4*j]=east;values[4*j+1]=north;
       values[4*j+2]=strength*Math.exp(-age*.43)*(1-fade*fade*(3-2*fade));
       values[4*j+3]=width;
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
const foamPatchGLSL=`
 const float foamPatchNearWidth=${foamPatchNearWidth}.;
 const float foamPatchCurvature=${foamPatchCurvature}.;
 vec2 foamPatchUV(vec2 offset){
   return .5+2.*offset/(foamPatchNearWidth+sqrt(foamPatchNearWidth*foamPatchNearWidth
     +4.*foamPatchCurvature*abs(offset)));
 }
`;
// Short, directionally spread gravity waves close the unresolved end of
// the wind-wave spectrum. Their deformation seeds foam, which then advects
// and decays in a world-space atlas independently of the breaking crest.
function whitecapField(T,U,contacts,facetNoise){
 const windFraction=.025,crestSpeed=2.4;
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
   vertexShader:'varying vec2 uvPatch;void main(){uvPatch=uv;gl_Position=vec4(position.xy,0.,1.);}',
   fragmentShader:oceanHeightGLSL+foamPatchGLSL+facetNoise+`
     uniform sampler2D windMap,history;
     uniform vec4 shortModes[12],waveWash[24];
     uniform int waveWashCount;
     ${contacts?`
     // Deposit aerated water from the measured V contact out to the
     // detachment line. History subsequently follows the surface current.
     uniform vec4 breakingFeet[2];
     float sheetFilm(vec2 world,vec4 foot,float side){
       vec2 delta=world-foot.xy,axis=vec2(cos(boat.z),sin(boat.z));
       float aft=-dot(delta,axis),across=side*dot(delta,vec2(-axis.y,axis.x));
       float width=foot.z+.22+.36*max(0.,aft);
       float edge=smoothstep(-.16,.06,across)*(1.-smoothstep(width,width+.38,across));
       return foot.w*edge*smoothstep(-.32,.16,aft)*(1.-smoothstep(.45,1.9,aft));
     }`:''}
     uniform float elapsed,hasHistory,windBlend,windPeriod,windFieldActive,referenceWind,bearing,tm;
     uniform vec2 patchCenter,previousCenter,surfaceCurrent;
     varying vec2 uvPatch;
     void main(){
       vec2 offset=uvPatch-.5;
       vec2 world=patchCenter+offset*(foamPatchNearWidth+foamPatchCurvature*abs(offset));
       vec2 downwind=vec2(cos(bearing),sin(bearing)),across=vec2(-downwind.y,downwind.x);
       vec4 air=texture2D(windMap,world/windPeriod+.5/48.);
       float wind10=mix(referenceWind,${windTextureRange}.*mix(air.r,air.g,windBlend),windFieldActive);
       float waveWind=mix(referenceWind,${windTextureRange}.*mix(air.b,air.a,windBlend),windFieldActive);
       // Schwendeman & Thomson (2015), Table 2. Use the measured growth of
       // coverage, with a lower onset within their fitted uncertainty so the
       // rare first breakers resolve on the atlas in a gentle breeze.
       float exposure=swellExposure(world,downwind);
       wind10*=exposure;
       float totalCoverage=2.81e-5*pow(max(0.,wind10-3.4),2.76);
       vec2 local=vec2(dot(world,downwind),dot(world,across));
       // Outside the displaced mesh, coarse texels resolve only a few
       // directions. Break their long interference bands into wave groups
       // travelling at half the dominant phase speed.
       float distant=smoothstep(21.,72.,length(world-patchCenter));
       vec2 transported=world-spectrumDrift;
       vec2 group=vec2(dot(transported,downwind),dot(transported,across))-vec2(.5*${crestSpeed}*tm,0.);
       vec2 packet=facetNoise(group*vec2(.055,.075));
       vec2 detail=facetNoise(group*vec2(.14,.20)+packet*.55);
       // Keep the resolved wave phase at the hull. Scatter the optical
       // short-wave tail gradually as it leaves the contact region.
       float spread=smoothstep(4.,22.,length(world-patchCenter));
       vec2 bend=spread*(.92*packet+.51*detail)+distant*(1.23*packet+.31*detail);
       vec2 crossing=facetNoise(group*vec2(.38,.32)+detail*.53);
       // Different directions cross different moving packets. A single warp
       // for all modes otherwise repeats the same interference pattern.
       vec2 crossSea=facetNoise(mat2(.18,.13,-.13,.18)*group+packet+.09*tm);
       vec3 strain=vec3(0.);
       vec2 gradient=vec2(0.);
       // Reconstruct the slope and compression from the same Modelica
       // Fourier coefficients used by the water mesh and camera port.
       float variance=0.;
       for(int i=0;i<12;i++){
         vec4 mode=shortModes[i];
         float k=max(.001,length(mode.xy)),angle=dot(local,mode.xy)+mode.w;
         vec2 direction=mode.xy/k;
         // Normalize against the modes this texel can resolve. Using the
         // full variance after filtering erased distant and medium-tier caps.
         float resolved=1.-smoothstep(1.,3.14,fwidth(angle));
         angle+=dot(mode.xy,bend)+spread*(direction.y*2.8*crossSea.x+direction.x*crossSea.y);
         // Crossing wave trains pass through the patch at different times.
         float envelope=dot(direction,vec2(detail.x,crossing.y))+packet.y;
         float steepness=resolved*k*mode.z*clamp(1.+.65*envelope,.42,1.52);
         float compression=steepness*cos(angle);
         strain+=compression*vec3(direction.x*direction.x,direction.y*direction.y,direction.x*direction.y);
         gradient-=steepness*sin(angle)*direction;
         variance+=.5*steepness*steepness;
       }
       vec2 height=sampledHeightsAt(world);
       vec2 spacing=2.*downwind;
       vec2 crest=2.*height-sampledHeightsAt(world-spacing)-sampledHeightsAt(world+spacing);
       float crestCurvature=crest.y*.25;
       // det(I - strain) is the compression of the horizontal orbital map.
       // The resolved wind sea influences the onset, with swell and hull
       // wakes excluded from the short-wave compression test.
       float jacobian=(1.-strain.x)*(1.-strain.y)-strain.z*strain.z;
       float severity=(1.-jacobian)/sqrt(max(.0001,variance))+clamp(1.1*crestCurvature,-.26,.26);
       // Gaussian upper-tail quantile. The active breaking stage occupies
       // a fraction of the measured area, the rest is drifting foam.
       float x=sqrt(-2.*log(clamp(.81*totalCoverage,1e-6,.08)));
       float onset=x-(2.515517+x*(.802853+.010328*x))/(1.+x*(1.432788+x*(.189269+.001308*x)));
       // Compression peaks near the crest. Use its upper downwind shoulder
       // for the spilling lip, including the crest itself at atlas resolution.
       // A finite sum of twelve modes has a shorter tail than a Gaussian.
       // Ease the first spills into view while keeping the calm cutoff.
       float threshold=.64*onset+.50;
       float spilling=smoothstep(threshold-.36,threshold+.25,severity);
       // A spilling crest is a ridge. Limit emission to the narrow band where
       // the along-wind slope crosses its upper shoulder, filtering to atlas resolution.
       float lipDistance=abs(gradient.x+.035+.12*gradient.y);
       float lipAA=clamp(.45*fwidth(gradient.x),.012,.085);
       float front=1.-smoothstep(.026,.088+lipAA,lipDistance);
       float source=smoothstep(3.4,5.0,wind10)*spilling*front;
       float groupEnergy=smoothstep(-.16,.49,packet.y+.51*detail.x);
       source*=mix(.36+.96*groupEnergy,.012+.66*groupEnergy,distant);
       // Semi-Lagrangian advection. Foam moves with the water and wind
       // drift while the dispersive crest moves away at phase speed.
       // Advect old bubbles with surface drift and the local orbital flow.
       // The velocity oscillates with compression and reverses in a trough.
       vec2 orbital=clamp(vec2(strain.x,strain.z),vec2(-.28),vec2(.28));
       vec2 drift=surfaceCurrent+${windFraction}*wind10*downwind+
         ${crestSpeed}*(orbital.x*downwind+orbital.y*across);
       vec2 back=foamPatchUV(world-elapsed*drift-previousCenter);
       float residual=0.,freshSource=source;
       if(hasHistory>.5&&all(greaterThan(back,vec2(0.)))&&all(lessThan(back,vec2(1.)))){
         // Follow the dominant short-wave phase for the brief active stage.
         // Decay continuously as the crest loses its compression.
         vec2 crestBack=foamPatchUV(world-elapsed*(surfaceCurrent+${crestSpeed}*downwind)-previousCenter);
         vec2 crestScale=foamPatchNearWidth+2.*foamPatchCurvature*abs(crestBack-.5);
         vec2 alongLip=across*sqrt(1.35*elapsed)/crestScale;
         float previous=0.;
         if(all(greaterThan(crestBack,vec2(0.)))&&all(lessThan(crestBack,vec2(1.)))){
           // The spill spreads sideways along the crest as it advances.
           previous=.44*texture2D(history,crestBack).r+.28*(texture2D(history,crestBack+alongLip).r
             +texture2D(history,crestBack-alongLip).r);
         }
         float response=1.-exp(-elapsed/(source>previous?.18:.42));
         freshSource=mix(previous,source,response);
         // Residual bubbles disperse preferentially downwind as the lip moves on.
         vec2 metresPerUV=foamPatchNearWidth+2.*foamPatchCurvature*abs(back-.5);
         vec2 spread=downwind*sqrt(.09*elapsed)/metresPerUV;
         float foam=.6*texture2D(history,back).g+.2*(texture2D(history,back-spread).g
           +texture2D(history,back+spread).g);
         // Callaghan et al. (2012) model the decay of foam area exponentially.
         float lifetime=mix(1.2,2.7,smoothstep(7.,15.,wind10))*(1.+.47*crossing.y);
         residual=foam*exp(-elapsed/lifetime);
       }
       residual=1.-(1.-residual)*exp(-.75*elapsed*source);
       ${contacts?`
       if(distance(world,boat.xy)<8.){
         float entrained=max(sheetFilm(world,breakingFeet[0],1.),sheetFilm(world,breakingFeet[1],-1.));
         if(bowFoamAvailable>.5)entrained=max(entrained,bowFoamCoverage(bowLocal(world)));
         residual=max(residual,.88*entrained);
       }`:''}
       // Air entrained at water entries travels with the other residual foam.
       if(waveWashCount>0){
         float deposit=0.;
         for(int i=0;i<24;i++){
           if(i>=waveWashCount)break;
           vec4 hit=waveWash[i];
           vec2 d=world-hit.xy;
           deposit=max(deposit,hit.z*(1.-smoothstep(.01,.08+.36*hit.z,dot(d,d))));
         }
         residual=1.-(1.-residual)*exp(-elapsed*9.*deposit);
       }
       // Unbiased rounding preserves the decay of thin foam in an 8-bit map.
       float rounding=fract(52.9829189*fract(dot(gl_FragCoord.xy,vec2(.06711056,.00583715)))
                            +fract(37.082039*tm));
       residual=floor(255.*residual+rounding)/255.;
       freshSource=floor(255.*freshSource+rounding)/255.;
       // Cox & Munk's measured slope variance rises with wind speed.
       float cellSize=max(fwidth(world.x),fwidth(world.y));
       float chopGain=mix(.7,1.65,smoothstep(3.5,13.,waveWind));
       float roughness=chopGain*exposure*(1.-.5*smoothstep(.85,2.4,cellSize));
       gradient=(gradient.x*downwind+gradient.y*across)*roughness*mix(1.,.48,distant);
       gl_FragColor=vec4(freshSource,residual,clamp(128./255.+.8*gradient,0.,1.));
     }
   `});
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

function atmosphere(scene,{oceanSurface,sun,hasHullWake,waterCaptureLayer,objectDrawRange,cruiserSurface,hobieSurface,bowFoamGrid,bowLength=8,islandBed,planing},makeSwimmerWater,makeSpray,cruiserBeamGLSL,cruiserHullGLSL,hullGlowLobes){
 const U={underwaterFogDensity:{value:0},underwaterFogColor:{value:new THREE.Color()},cruiserTilt:{value:new Float32Array(10)},cruiserCount:{value:0},cruiserPose:{value:new Float32Array(20)},cruiserAim:{value:new Float32Array(20)},cloudTravel:{value:new THREE.Vector2()},lightning:{value:new THREE.Vector2()},storm:{value:0},tm:{value:0},sunDir:{value:new THREE.Vector3()},moonDir:{value:new THREE.Vector3()},under:{value:1},waveAmp:{value:1},tidalPhase:{value:.5}};
 U.searchlightPivot={value:new THREE.Vector3()};
 U.subPortCount={value:0};
 U.subPorts={value:new Float32Array(40)};
 U.subForwards={value:new Float32Array(30)};
 U.nearHousing={value:0};
 U.islandBedMap={value:islandBed.texture};U.islandBedBounds={value:islandBed.bounds};
 const swimmerWater=makeSwimmerWater(THREE,U);
 U.vaporField={value:oceanSurface.cloudField(THREE)};
 const skyTarget=new THREE.WebGLRenderTarget(512,192,{type:THREE.HalfFloatType});
 skyTarget.texture.wrapS=THREE.RepeatWrapping;
 skyTarget.texture.generateMipmaps=true;
 skyTarget.texture.minFilter=THREE.LinearMipmapLinearFilter;
 U.skyMap={value:skyTarget.texture};U.oceanDetail={value:0};
 const lookup=`uniform sampler2D skyMap;uniform vec3 sunDir,moonDir;uniform float tm,storm;
 vec2 skyUV(vec3 d){
   return vec2(atan(d.y,d.x)/6.2831853+.5,(asin(clamp(d.z,-1.,1.))+.09)/1.66079633);
 }
 vec4 sampleSky(vec3 d){return textureLod(skyMap,skyUV(d),0.);}
 vec3 skyColor(vec3 d){
   vec4 sky=sampleSky(d);
   float separation=length(d-sunDir);
   float edge=max(.00005,.5*fwidth(separation));
   float disc=1.-smoothstep(.00465-edge,.00465+edge,separation);
   return sky.rgb+vec3(5.,3.6,2.1)*disc*sky.a*step(0.,d.z);
 }`;
 const skyPass=new THREE.Scene(),skyEye=new THREE.OrthographicCamera(-1,1,1,-1,0,1);
 skyPass.add(new THREE.Mesh(new THREE.PlaneGeometry(2,2),new THREE.ShaderMaterial({uniforms:U,depthTest:false,depthWrite:false,
 vertexShader:'varying vec2 p;void main(){p=uv;gl_Position=vec4(position.xy,0.,1.);}',
 fragmentShader:skyGLSL(oceanSurface.clouds).replace('vec4 skyRadiance',`
 float cloudNoise(vec3 p){
   float layer=floor(p.z),z=fract(p.z);
   vec2 offset=vec2(31.19,17.71);
   return mix(noise2(p.xy+layer*offset),noise2(p.xy+(layer+1.)*offset),z*z*(3.-2.*z));
 }
 float stormDensity(vec3 q,float h){
   float v=.54*cloudNoise(q)+.27*cloudNoise(q*2.09+9.)+.13*cloudNoise(q*4.27-13.)+.06*cloudNoise(q*8.5+21.);
   return smoothstep(.28,.70,v)*smoothstep(0.,.26,h)*(1.-smoothstep(.78,1.,h));
 }
 vec4 skyRadiance`)+'varying vec2 p;void main(){float a=(p.x-.5)*6.2831853,h=p.y*1.66079633-.09;gl_FragColor=skyRadiance(vec3(cos(a)*cos(h),sin(a)*cos(h),sin(h)));}'})));
 let lastSky=-Infinity,skyKey='';
 function updateSky(renderer,time,key){
   if(key===skyKey && time-lastSky<(U.storm.value>.3?.075:.35))return;
   lastSky=time;skyKey=key;renderer.setRenderTarget(skyTarget);renderer.render(skyPass,skyEye);renderer.setRenderTarget(null);
 }
 const dome=new THREE.Mesh(new THREE.SphereGeometry(280,40,24),new THREE.ShaderMaterial({uniforms:U,side:THREE.BackSide,depthTest:false,depthWrite:false,
 vertexShader:'varying vec3 dir;void main(){dir=position;gl_Position=projectionMatrix*modelViewMatrix*vec4(position,1.);}',
 fragmentShader:lookup+'varying vec3 dir;void main(){gl_FragColor=vec4(skyColor(normalize(dir)),1.);\n#include <tonemapping_fragment>\n#include <colorspace_fragment>\n}'}));
 dome.renderOrder=-1;scene.add(dome);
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
 const {x:fineX,y:fineY,columns:fineColumns,rows:fineRows,spacing:fineStep}=bowFoamGrid;
 const bowBytes=new Uint8Array(32*32*4);
 const {width:atlasWidth,height:atlasHeight,coarse:coarseColumn,foam:foamColumn}=bowAtlasLayout;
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
 // Read the same packed endpoints as spectralElevations, including the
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
     wakeWeight:periodicWakeWeight,focus:U.boat.value};
 }
 function readBowGrid(target){
   const blend=U.spectrumBlend.value;
   for(let i=0;i<target.length;i++)target[i]=(displayedHeight(bowBytes,i*4,blend)-32768)/8192;
 }
 function encodeSpectrum(data,frame,initialized,subtract){
   for(let i=0;i<frame.length;i++){
     const level=frame[i]-(subtract?subtract[i]:0);
     const packed=Math.round(32768+Math.max(-4,Math.min(3.99987,level))*8192);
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
   const dt=time-phaseTime,offset=Math.max(-.08,Math.min(.08,U.tm.value-time));
   const shown=U.shortModes.value;
   shown.set(modes);
   for(let i=0;i<12;i++){
     const j=4*i+3;
     if(time!==phaseTime){
       const rate=(modes[j]-previousPhase[i])/dt;
       phaseRate[i]=dt>0&&dt<.4&&Math.abs(rate)<10?rate:0;
       previousPhase[i]=modes[j];
     }
     shown[j]=modes[j]+offset*phaseRate[i];
   }
   phaseTime=time;
 }
 const updateWhalers=whalerWater(THREE,U);
 U.waveWashCount={value:0};
 U.waveWash={value:Array.from({length:24},()=>new THREE.Vector4(0,0,0,0))};
 const whitecaps=whitecapField(THREE,U,spray?.contacts,oceanSurface.facetNoise);
 U.whitecapMap=whitecaps.map;U.whitecapBounds=whitecaps.bounds;
 const lightField={glsl:foamPatchGLSL+oceanSurface.waveLight,uniforms:{
   whitecapMap:U.whitecapMap,whitecapBounds:U.whitecapBounds,swell:U.swell,swellCenter:U.swellCenter
 }};
 const field=oceanHeightGLSL+`
 vec2 surfaceSlope(vec2 p){
   float dx=(sampledHeightsAt(p+vec2(.48,0)).x-sampledHeightsAt(p-vec2(.48,0)).x)/.96;
   float dy=(sampledHeightsAt(p+vec2(0,.48)).x-sampledHeightsAt(p-vec2(0,.48)).x)/.96;
   // Factor the analytic swell's central difference into one cosine.
   vec2 swellSlope=swell.x*cos(swell.y+dot(p-swellCenter,swell.zw))*sin(.48*swell.zw)/.48;
   vec2 slope=vec2(dx,dy)+swellSlope;
   if(nearBowField(p,bowLength*(.5+1./32.))){
     float spacing=bowLength/32.;
     slope+=vec2(bowElevation(p+vec2(spacing,0))-bowElevation(p-vec2(spacing,0)),
       bowElevation(p+vec2(0,spacing))-bowElevation(p-vec2(0,spacing)))/(2.*spacing);
   }
   return slope;
 }
 #ifdef VERTEX_SLOPE
 varying vec2 resolvedSlope;
 #endif
 `;
 const waterMesh=segments=>oceanSurface.waterMesh(THREE,segments,objectDrawRange+128);
 let waterMeshKey=96;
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
 const shortWaves=foamPatchGLSL+oceanSurface.pierWater+`
 uniform float tm,bearing,referenceWind;
 uniform vec4 shortModes[12];uniform vec2 shortWaveRange;uniform vec3 meshCenter;
 ${oceanSurface.breakingSurfaceGLSL}
 float windSeaHeight(vec2 point){
   vec2 offset=abs(point-meshCenter.xy);
   float detail=1.-smoothstep(shortWaveRange.x,shortWaveRange.y,max(offset.x,offset.y));
   ${hasHullWake?'detail*=smoothstep(2.8,5.,distance(point,boat.xy));':''}
   if(referenceWind<=2.||detail<=0.)return 0.;
   vec2 along=vec2(cos(bearing),sin(bearing));
   vec2 local=vec2(dot(point,along),dot(point,vec2(-along.y,along.x)));
   float height=0.;
   for(int i=0;i<12;i++){
     vec4 mode=shortModes[i];
     height+=mode.z*cos(dot(local,mode.xy)+mode.w);
   }
   // Steepen the wind-sea crests without raising troughs. Apply the same
   // profile to the water and to the returning face of a breaking lip.
   float crest=max(0.,height);
   float lift=3.1*crest*crest;
   return detail*swellExposure(point,along)*(height+.17*lift/(.17+lift)*smoothstep(4.,12.,referenceWind));
 }
 float shortWaveHeight(vec2 point){
   return windSeaHeight(point)+breakerRise(point);
 }`;
 const water=new THREE.Mesh(waterMesh(waterMeshKey),new THREE.ShaderMaterial({uniforms:U,side:THREE.DoubleSide,
 vertexShader:oceanSurface.meshMorph+oceanSurface.sunShadow+field+shortWaves+`varying vec3 wp;varying float breakingLift;
 void main(){
 breakingLift=0.;
 wp=vec3(waterVertex(position.xy,meshCenter.xy),tide);
 vec2 offset=abs(wp.xy-meshCenter.xy);
 float detail=1.-smoothstep(420.,550.,max(offset.x,offset.y));
 #ifdef VERTEX_SLOPE
 resolvedSlope=vec2(0.);
 #endif
 if(detail>0.){
   wp.z+=detail*(backgroundHeightAt(wp.xy)-tide+bowElevation(wp.xy)+wildlifeWave(wp.xy).x);
   breakingLift=breakerRise(wp.xy);
   wp.z+=windSeaHeight(wp.xy)+breakingLift;
   wp.z=pierHeight(wp,tide,bearing,tm);
   #ifdef VERTEX_SLOPE
   resolvedSlope=surfaceSlope(wp.xy)*detail;
   #endif
 }
 #if OCEAN_DETAIL >= 2
 directSun=sunVisibility(wp);
 #else
 directSun=1.;
 #endif
 gl_Position=projectionMatrix*viewMatrix*vec4(wp,1.);}`,
 fragmentShader:lookup+skyNoiseGLSL+field+foamPatchGLSL+oceanSurface.pierWater+`
 varying float directSun,breakingLift;
 uniform vec4 foamTravel;
 uniform sampler2D windMap,foamTexture,whitecapMap,swimmerFoam; uniform vec3 whitecapBounds; uniform float windFieldActive,windBlend,referenceWind,windPeriod,rippleScale;
 uniform vec3 underwaterFogColor;uniform float underwaterFogDensity;
 uniform highp sampler2D reflection,reflectionDepth,transmission; uniform mat4 mirrorMatrix,mirrorInverse;uniform vec2 viewport,reflectionSize; uniform float under,wind,bearing;varying vec3 wp;
 uniform float planarCapture;
 ${oceanSurface.ripples}
 ${oceanSurface.foam}
 #ifndef DISABLE_STERN_FOAM
 uniform sampler2D sternFoamMap;
 uniform vec4 sternFoamRegion;
 float sternFoam(vec2 p){
   if(sternFoamRegion.z<=0.)return 0.;
   vec2 currentPosition=p-spectrumDrift;
   vec2 uv=(currentPosition-sternFoamRegion.xy)*sternFoamRegion.zw;
   if(any(lessThan(uv,vec2(0.)))||any(greaterThan(uv,vec2(1.))))return 0.;
   vec2 eddy=.16*sin(currentPosition.yx*2.6+vec2(.8,-.6)*tm);
   float coverage=texture2D(sternFoamMap,uv+eddy*sternFoamRegion.zw).r;
   if(coverage<.01)return 0.;
   vec2 q=currentPosition+eddy;
   float froth=lace(q,coverage);
   float bubbles=texture2D(swimmerFoam,q*1.46).r;
   return .055*coverage+froth*(.32+.41*bubbles);
 }
 #endif
 ${cruiserHullGLSL}
 ${cruiserBeamGLSL}
 uniform vec3 searchlightPivot;
 vec3 lampScatter(vec3 surface,float daylight){
   vec3 lit=vec3(0.);
   for(int i=0;i<cruiserCount;++i){
     vec4 pose=cruiserPose[i],aim=cruiserAim[i];vec2 delta=surface.xy-pose.xy;
     if((aim.z<.5&&aim.w<.5)||dot(delta,delta)>45.*45.)continue;
     vec3 body=cruiserLocal(surface,pose,cruiserTilt[i]);
     if(aim.w>.5&&dot(delta,delta)<120.){
       float scatter=0.;
       ${hullGlowLobes.map(({center,radius,weight})=>`{
         vec3 q=(body-vec3(${center.map(x=>x.toFixed(3)).join(',')}))/vec3(${radius.join(',')});
         scatter+=${weight}*exp(-.50*dot(q,q));
       }`).join('')}
       lit+=vec3(1.19,.56,.095)*scatter*(under>.5?.12:1.);
     }
     if(aim.z<.5||under>.5)continue;
     {
       float bearing=aim.x;
       vec3 axis=vec3(cos(bearing)*cos(aim.y),sin(bearing)*cos(aim.y),-sin(aim.y));
       vec3 lens=searchlightPivot+.097*axis,ray=body-lens;
       float dist=length(ray);
       float cone=smoothstep(.953,.996,dot(ray,axis)/max(.01,dist));
       if(cone>0.&&cruiserBlocksBeam(lens,body))cone=0.;
       lit+=vec3(1.,.91,.69)*cone/(1.+.018*dist*dist);
     }
   }
   return lit*mix(.86,.23,daylight);
 }
 uniform highp sampler2D transmissionDepth;uniform mat4 throughMatrix;uniform vec3 throughEye;uniform vec2 cameraRange;
 uniform vec2 transmissionSize;uniform float airCapture;
 uniform sampler2D islandBedMap;uniform vec4 islandBedBounds;

 const float waterIOR=1.333;
 const vec3 waterExtinction=vec3(.22,.085,.055);
 float dielectricFresnel(float cosine,float eta){
   float transmitted=1.-(1.-cosine*cosine)/(eta*eta);
   if(transmitted<=0.)return 1.;
   float t=sqrt(transmitted);
   float s=(cosine-eta*t)/(cosine+eta*t);
   float p=(eta*cosine-t)/(eta*cosine+t);
   return .5*(s*s+p*p);
 }
 // GGX distribution with height-correlated Smith visibility. The
 // unresolved slopes contribute to the lobe instead of flickering.
 float sunReflection(vec3 n,vec3 eye,float slopeVariance){
   float nl=dot(n,sunDir),nv=dot(n,eye);
   if(sunDir.z<=0.)return 0.;
   // A grazing pixel spans both visible and masked facets. Use a smooth
   // projected area and its visible fraction at both ends of the light ray.
   vec2 cosine=vec2(nl,nv);
   vec2 width=sqrt(cosine*cosine+.5*slopeVariance);
   vec2 visible=.5+.5*cosine/width;
   nl=.5*(nl+width.x);
   nv=.5*(nv+width.y);
   vec3 h=normalize(sunDir+eye);
   float nh=max(0.,dot(n,h)),vh=clamp(dot(eye,h),0.,1.);
   float f=dielectricFresnel(vh,waterIOR);
   float q=1.+(slopeVariance-1.)*nh*nh;
   float d=slopeVariance/(3.14159265*q*q);
   float v=.5/(nl*sqrt(slopeVariance+(1.-slopeVariance)*nv*nv)
                   +nv*sqrt(slopeVariance+(1.-slopeVariance)*nl*nl));
   return f*d*v*nl*visible.x*visible.y;
 }
 float viewDepth(float z){return cameraRange.x*cameraRange.y/(cameraRange.y-z*(cameraRange.y-cameraRange.x));}
 float reflectionCoverage(vec2 uv,vec3 surface,vec3 ray,float onMiss){
   float depth=texture2D(reflectionDepth,uv).r;
   if(depth>=1.)return onMiss;
   vec4 hit=mirrorInverse*vec4(2.*uv-1.,2.*depth-1.,1.);
   if(abs(hit.w)<=.00001)return onMiss;
   vec3 point=hit.xyz/hit.w;
   return smoothstep(-.015,.015,point.z-heightAt(point.xy))
     *smoothstep(-.045,-.005,dot(point-surface,ray));
 }
 vec4 reflectionTap(vec2 uv,vec3 surface,vec3 ray){
   vec4 color=textureLod(reflection,uv,0.);
   // The resolved edge can contain coverage even when its depth sample missed.
   return color.a>.001?color*reflectionCoverage(uv,surface,ray,1.):vec4(0.);
 }
 // Filter premultiplied, depth-tested reflection samples. A texel outside a
 // hull silhouette contains no hit even if a neighbouring color blends into it.
 vec4 filteredReflection(vec2 uv,vec3 surface,vec3 ray){
   vec2 pixel=uv*reflectionSize-.5,f=fract(pixel),texel=1./reflectionSize;
   vec2 lo=(floor(pixel)+.5)*texel;
   vec4 a=reflectionTap(lo,surface,ray);
   vec4 b=reflectionTap(lo+vec2(texel.x,0.),surface,ray);
   vec4 c=reflectionTap(lo+vec2(0.,texel.y),surface,ray);
   vec4 d=reflectionTap(lo+texel,surface,ray);
   return mix(mix(a,b,f.x),mix(c,d,f.x),f.y);
 }
 // Unresolved refraction spreads a submerged detail over more pixels with
 // depth and surface slope variance. Retain the mean water radiance.
 float transmissionScattering(float path,float variance){
   // A thin wash stays transparent. A rough interface spreads the image
   // of a submerged object over a growing footprint along the sight line.
   float grazing=1.-smoothstep(.12,.75,abs(normalize(throughEye-wp).z));
   float spread=variance*min(9.,path)*mix(.55,3.5,smoothstep(.5,6.,path));
   return spread+variance*(3.2+3.*grazing)*smoothstep(.12,mix(1.25,.68,grazing),path);
 }
 // Reconstruct color after the waterline test and attenuation of each texel.
 // Interpolating a hull depth with the distant seabed invents water between them.
 vec4 throughSample(vec2 uv,float surface,float rayScale,float edgeWidth,vec3 waterColor,vec2 bubbleLayer,float variance){
   float dz=viewDepth(texture2D(transmissionDepth,uv).r)-surface;
   if(dz<=-edgeWidth)return vec4(0.);
   float behind=smoothstep(-edgeWidth,edgeWidth,dz);
   float path=max(0.,dz*rayScale);
   if(path>=32.)return vec4(0.,0.,0.,behind);
   // Include the water path of this sample, even when the bend is limited.
   float opticalDepth=bubbleLayer.x*min(path,bubbleLayer.y)+transmissionScattering(path,variance);
   vec3 attenuation=exp(-waterExtinction*path-opticalDepth)*(1.-smoothstep(16.,32.,path));
   return vec4(behind*attenuation*(texture2D(transmission,uv).rgb-waterColor),behind);
 }
 vec4 filteredThrough(vec2 uv,float surface,float rayScale,float edgeWidth,vec3 waterColor,vec2 bubbleLayer,float variance){
   vec2 pixel=uv*transmissionSize-.5,f=fract(pixel),texel=1./transmissionSize;
   vec2 lo=(floor(pixel)+.5)*texel;
   vec4 a=throughSample(lo,surface,rayScale,edgeWidth,waterColor,bubbleLayer,variance);
   vec4 b=throughSample(lo+vec2(texel.x,0.),surface,rayScale,edgeWidth,waterColor,bubbleLayer,variance);
   vec4 c=throughSample(lo+vec2(0.,texel.y),surface,rayScale,edgeWidth,waterColor,bubbleLayer,variance);
   vec4 d=throughSample(lo+texel,surface,rayScale,edgeWidth,waterColor,bubbleLayer,variance);
   return mix(mix(a,b,f.x),mix(c,d,f.x),f.y);
 }
 // At long range a submerged fin can occupy only a few capture texels.
 // A quadratic B-spline averages their depth-tested contributions without
 // creating intermediate depths or bleeding a dry silhouette into the water.
 vec4 distantThrough(vec2 uv,float surface,float rayScale,float edgeWidth,vec3 waterColor,vec2 bubbleLayer,float variance,float strength){
   vec2 pixel=uv*transmissionSize-.5;
   vec2 centre=floor(pixel+.5),d=pixel-centre;
   vec2 lo=mix(max(vec2(0.),-d),.5*(.5-d)*(.5-d),strength);
   vec2 hi=mix(max(vec2(0.),d),.5*(.5+d)*(.5+d),strength);
   vec2 mid=1.-lo-hi,texel=1./transmissionSize;
   vec4 total=vec4(0.);
   for(int j=-1;j<=1;j++){
     float wy=j<0?lo.y:j>0?hi.y:mid.y;
     for(int i=-1;i<=1;i++){
       float wx=i<0?lo.x:i>0?hi.x:mid.x;
       total+=wx*wy*throughSample((centre+vec2(float(i),float(j))+.5)*texel,surface,rayScale,edgeWidth,waterColor,bubbleLayer,variance);
     }
   }
   return total;
 }
 uniform int subPortCount;
 uniform vec4 subPorts[10];
 uniform vec3 subForwards[10];
 uniform float nearHousing;
 bool subWaterExcluded(vec3 surface){
   for(int i=0;i<subPortCount;++i){
     vec3 p=surface-subPorts[i].xyz;
     float d2=dot(p,p);
     float r=subPorts[i].w,scale=r/.168;
     if(d2>1.25*scale*scale)continue;
     float axial=dot(p,subForwards[i]);
     if(axial>=0.){if(d2<r*r)return true;}
     else if(axial>=-1.08*scale && d2-axial*axial<.17*.17*scale*scale)return true;
   }
   return false;
 }
 uniform int whalerCount;
 uniform vec3 whalerCenter[5],whalerSections[12];
 uniform mat4 whalerLocal[5];
 vec3 whalerEdge(int i,float z){
   vec3 top=whalerSections[2*i],chine=whalerSections[2*i+1];
   float t=clamp((z-chine.z)/(top.z-chine.z),0.,1.);
   return vec3(mix(chine.xy,top.xy,t),top.z);
 }
 bool whalerWaterExcluded(vec3 surface){
   for(int i=0;i<whalerCount;++i){
     vec3 delta=surface-whalerCenter[i];
     if(dot(delta,delta)>11.)continue;
     vec3 p=(whalerLocal[i]*vec4(surface,1.)).xyz;
     if(p.z<.15||p.z>1.45)continue;
     vec3 aft=whalerEdge(0,p.z);
     if(p.x<aft.x+.015)continue;
     for(int j=1;j<6;j++){
       vec3 fore=whalerEdge(j,p.z);
       if(p.x<=fore.x){
         vec2 edge=mix(aft.yz,fore.yz,(p.x-aft.x)/(fore.x-aft.x));
         // A rolling wind crest can extend above the rail even when its
         // base is below it. Clip that lip with its carrier wave.
         if(abs(p.y)<edge.x-.018&&p.z<=edge.y+.38)return true;
         break;
       }
       aft=fore;
     }
   }
   return false;
 }
 uniform vec4 cameraPort;
 #ifdef ROLLING_SURFACE
 varying vec4 surf;
 varying vec2 flow;
 varying vec3 sectionNormal;
 float aeratedCrest(){
   // Follow material coordinates around the turn. Foam affects the water
   // pigment and never changes the transparency of the face below it.
   vec2 grain=texture2D(foamTexture,flow).rb-.5;
   vec2 uv=flow+.105*grain;
   float bubbles=texture2D(swimmerFoam,uv).r;
   float lace=texture2D(swimmerFoam,uv*3.+.13*grain.yx).r;
   float cells=.52*bubbles+.37*lace+.23*grain.y;
   float u=surf.x,age=surf.y;
   float spill=smoothstep(.46,.60,age);
   float jet=smoothstep(.24,.46,u)*(1.-smoothstep(.53,.69,u));
   float wash=smoothstep(.12,.39,u)*(1.-smoothstep(.64,.86,u));
   float fill=jet*(.14+.23*smoothstep(.26,.47,age)+.32*grain.x)+wash*.26*spill;
   #ifdef WIND_SEA
   float strands=texture2D(swimmerFoam,flow*vec2(.39,.76)+.18*grain).r;
   fill=fill*(.54+.92*strands)+wash*.065;
   cells+=.19*(strands-.38);
   #else
   float froth=texture2D(swimmerFoam,vec2(1.93*flow.x,2.6*(wp.z-tide)-u+age)+.19*grain.yx).r;
   cells=.69*cells+.34*froth;
   fill*=.58+.38*froth;
   #endif
   return smoothstep(.23,.66,cells+fill)*surf.w*wash;
 }
 #endif
 vec3 surfaceColor(vec3 eye,float eyeDistance,float day,inout float opacity){
   if(cameraPort.w>0.&&distance(wp,cameraPort.xyz)<cameraPort.w)discard;
   vec3 color;
   float bendLimit=1.;
   float span=pierSpan(wp.xy);
   float pierDeckZ=pierTop(wp.xy);
   if(insidePier(wp))discard;
   if(cruiserWaterExcluded(wp,eye,opacity,bendLimit)||subWaterExcluded(wp)||whalerWaterExcluded(wp))discard;
   vec4 air=texture2D(windMap,wp.xy/windPeriod+.5/48.);
   vec2 baseDir=vec2(cos(bearing),sin(bearing));
   float localSpeed=${windTextureRange}.*mix(air.r,air.g,windBlend);
   float rippleWind=mix(wind,${windTextureRange}.*mix(air.b,air.a,windBlend),windFieldActive);
   float exposure=swellExposure(wp.xy,baseDir);
   rippleWind*=exposure;
   float windChop=smoothstep(3.5,13.,rippleWind);
   // Use the actual local wind and the Modelica short-wave response at this ENU position.
   float windDelta=(mix(localSpeed,rippleWind,.35)-referenceWind)/max(3.,referenceWind);
   // Short-wave roughness is visible out into the weaker shoulders of a
   // gust. Give those shoulders more contrast without changing wind loads.
   float puff=smoothstep(.015,.18,windDelta)*windFieldActive;
   float lull=smoothstep(.035,.17,-windDelta)*windFieldActive;
   vec2 p=vec2(dot(wp.xy,baseDir),dot(wp.xy,vec2(-baseDir.y,baseDir.x)));
   float fade=1.-smoothstep(16.,110.,eyeDistance);
   #ifdef VERTEX_SLOPE
   vec2 d=resolvedSlope;
   #else
   vec2 d=surfaceSlope(wp.xy);
   #endif
   // The new face bends reflected and transmitted rays, even with foam hidden.
   #ifndef ROLLING_SURFACE
   vec3 face=vec3(wp.xy,breakingLift);
   vec3 tilt=cross(dFdx(face),dFdy(face));
   d-=clamp(tilt.xy*sign(tilt.z)/max(1e-9,abs(tilt.z)),vec2(-1.2),vec2(1.2));
   #endif
   vec4 swimmer=wildlifeWave(wp.xy);
   d+=swimmer.zw;
   vec2 displacementSlope=d;
   #if OCEAN_DETAIL > 0
   vec2 facets=windFacets(p,rippleWind)*rippleScale*fade*exposure*mix(1.,.58,lull);
   // Wind streaks ripple across the larger facets. Filter the short
   // crosswind ridges out as their spacing falls below a pixel.
   vec2 capillary=(p-vec2(.032*referenceWind*tm,0.))*vec2(15.,3.7);
   float resolved=1.-smoothstep(.32,1.3,length(fwidth(capillary)));
   vec2 wrinkles=facetNoise(capillary+3.*facets)*resolved*windChop*fade*rippleScale;
   facets+=vec2(.087,.048)*wrinkles;
   d+=(1.+2.35*windChop)*(facets.x*baseDir+facets.y*vec2(-baseDir.y,baseDir.x));
   #endif
   float breakingWind=mix(wind,localSpeed,windFieldActive);
   float roughSea=smoothstep(3.,13.,breakingWind);
   vec2 driftCoord=wp.xy-foamTravel.xy;
   // Fold the trail with the passing sea instead of sliding a single
   // four-metre foam tile along the entire surface.
   #if OCEAN_DETAIL > 0
   vec2 swirl=facetNoise(mat2(.26,.18,-.18,.26)*driftCoord+vec2(.17,-.12)*tm);
   driftCoord+=.63*swirl+.24*d;
   #endif
   vec2 driftUV=mat2(.18,-.11,.11,.18)*driftCoord;
   vec4 trace=texture2D(foamTexture,driftUV);
   float scum=trace.b;
   vec2 atlas=foamPatchUV(wp.xy-whitecapBounds.xy);
   float atlasWeight=1.-smoothstep(.36,.49,length(atlas-.5));
   vec2 whitecap=vec2(0.),seaSlope=vec2(0.);
   if(whitecapBounds.z>0.&&atlasWeight>0.){
     vec4 seaFoam=texture2D(whitecapMap,atlas);
     // Bilinear advection of 8-bit coverage can strand a few counts
     // across clear water. Suppress this floor before amplifying the lip.
     whitecap=seaFoam.rg*smoothstep(vec2(2./255.),vec2(6./255.),seaFoam.rg)*atlasWeight;
     seaSlope=atlasWeight*(seaFoam.ba-vec2(128./255.));
     d+=seaSlope*mix(1.,.32,lull)*(1.+.65*windChop);
   }
   float distant=smoothstep(24.,98.,eyeDistance);
   #if OCEAN_DETAIL > 0
   // Preserve a range of slopes as the fine wind facets drop below a pixel.
   vec2 oblique=mat2(.87,.49,-.49,.87)*(p-vec2(.64*tm,.08*tm));
   vec2 ripples=facetNoise(oblique*vec2(1.34,1.06));
   float visibleRipple=1.-smoothstep(.27,.83,length(fwidth(wp.xy)));
   // Cross the longest visible ridges before they turn into parallel
   // bands at a shallow viewing angle.
   float crossChop=mix(.40,1.,smoothstep(10.,42.,eyeDistance))*visibleRipple*windChop*rippleScale;
   d+=crossChop*(.24*ripples.x*baseDir+.23*ripples.y*vec2(-baseDir.y,baseDir.x));
   #endif
   vec3 n=normalize(vec3(-d,1.));
   #ifdef ROLLING_SURFACE
   float turn=smoothstep(.14,.40,surf.x)*(1.-smoothstep(.65,.86,surf.x));
   #ifdef WIND_SEA
   turn*=smoothstep(.04,.51,surf.w);
   #endif
   vec3 fold=normalize(sectionNormal+vec3(-.15*d,0.));
   n=normalize(mix(n,faceforward(fold,-eye,fold),turn));
   #endif
   vec3 ref=reflect(-eye,n);
   if(under>.5){
     vec3 ray=normalize(wp-cameraPosition);
     // Trace the underwater viewing ray across the water/air interface.
     vec3 skyRay=refract(ray,-n,waterIOR);
     float incidence=clamp(dot(ray,n),0.,1.);
     float transmissionGate=1.-dielectricFresnel(incidence,1./waterIOR);
     vec3 through=skyColor(normalize(skyRay+vec3(0.,0.,.0001)));
     // Look up dry geometry through Snell's window. Probe the depth on the
     // straight ray first, then reproject at that depth along the refracted ray.
     if(airCapture>.5 && transmissionGate>.001){
       vec4 surfaceClip=throughMatrix*vec4(wp,1.);
       vec2 uv=surfaceClip.xy/surfaceClip.w*.5+.5;
       float depth=texture2D(transmissionDepth,clamp(uv,0.,1.)).r;
       vec4 refractedDir=throughMatrix*vec4(skyRay,0.);
       if(refractedDir.w>.001){
         float travel=depth<.999999?clamp((viewDepth(depth)-surfaceClip.w)/refractedDir.w,0.,12.):1.;
         vec4 bent=surfaceClip+travel*refractedDir;
         uv=bent.xy/bent.w*.5+.5;
         if(all(greaterThan(uv,vec2(0.)))&&all(lessThan(uv,vec2(1.)))){
           depth=texture2D(transmissionDepth,uv).r;
           float hitDistance=(viewDepth(depth)-surfaceClip.w)/refractedDir.w;
           if(depth<.999999 && hitDistance>=0.){
             vec3 hit=wp+skyRay*hitDistance;
             float dry=smoothstep(-.012,.012,hit.z-heightAt(hit.xy));
             through=mix(through,texture2D(transmission,uv).rgb,dry);
           }
         }
       }
     }
     vec3 underside=mix(vec3(.006,.053,.083),vec3(.022,.20,.25),incidence)*(.24+.76*day);
     color=mix(underside,through,transmissionGate);
     color=mix(color,vec3(.48,.66,.67)*(.24+.76*day),.78*swimmer.y);
     vec3 attenuation=exp(-vec3(.18,.057,.032)*eyeDistance);
     color=mix(vec3(.013,.105,.145)*(.22+.78*day),color,attenuation);
   }else{
     float cosine=clamp(dot(n,eye),0.,1.);
     // The patch retains short waves through a lull. Break up coherent
     // images even when the viewer is close enough to resolve the hull.
     float chop=smoothstep(1.8,9.,rippleScale*mix(breakingWind,rippleWind,.7));
     chop=max(chop,smoothstep(.10,.34,length(seaSlope)));
     float roughness=.054+.09*smoothstep(2.,12.,rippleWind)+.08*chop;
     // At low view angles a pixel sees both crests and the slopes that
     // obscure them. Integrate the unresolved portion into the Fresnel term.
     vec3 dx=dFdx(n),dy=dFdy(n);
     float footprintSlope=min(.29,.45*sqrt(dot(dx,dx)+dot(dy,dy)));
     roughness=sqrt(roughness*roughness+footprintSlope*footprintSlope);
     float fres=dielectricFresnel(min(1.,sqrt(cosine*cosine+roughness*roughness)),waterIOR);
     float back=pow(max(0.,dot(-eye,sunDir)),3.)*smoothstep(-.45,.9,wp.z-tide);
     vec3 waterColor=mix(vec3(.001,.008,.019),vec3(.003,.037,.057)+back*vec3(.018,.163,.124),day);
     waterColor=mix(waterColor,vec3(.009,.026,.036),storm*.80);
     #if OCEAN_DETAIL > 0
     float faceLight=dot(d,sunDir.xy);
     float crestLight=smoothstep(-.16,.48,wp.z-tide-.7*faceLight);
     float throughCrest=pow(max(0.,dot(-eye,normalize(sunDir+vec3(0.,0.,-.45)))),3.);
     waterColor*=1.-.37*windChop*(1.-crestLight);
     waterColor+=vec3(.003,.126,.092)*day*(1.-storm)*crestLight*(.31+.85*throughCrest);
     #endif
     float subpixel=max(smoothstep(.11,.85,length(fwidth(wp.xy))),1.-atlasWeight);
     // Integrate over unresolved facets at grazing angles. Reflected rays
     // below the local horizon see neighbouring water instead of bright sky.
     // The delayed short-wave response broadens the reflection of the sky,
     // so a gust remains visible after its individual ripples are subpixel.
     float slopeVariance=.00512*max(0.,rippleWind)*(1.+.65*puff)*mix(1.,.21,lull);
     // Refraction spreads fine submerged detail rapidly in broken water,
     // while a thin wash across the deck has almost no optical path.
     float refractionVariance=max(0.,slopeVariance-.015)*(.4+.6*windChop)+.42*chop;
     float spread=sqrt(slopeVariance)*(.83+.43*subpixel);
     float skyVisibility=smoothstep(-spread-.035,spread+.09,ref.z);
     // A sloping patch facing away from the eye is masked by the next
     // crest. Average the horizon over the unresolved distribution of slopes.
     float masking=smoothstep(-.21,roughness*1.34,dot(n,eye));
     skyVisibility*=mix(.24,1.,masking);
     vec3 skyDirection=normalize(vec3(ref.xy,max(.0,ref.z)+.46*spread*roughSea));
     // A screen pixel reflects a cone of sky. Use the direction footprint
     // before azimuth wrapping so the sky seam cannot brighten a wind row.
     float cone=length(fwidth(skyDirection))+(.15+.55*chop)*spread;
     float skyLod=log2(max(1.,.22*float(textureSize(skyMap,0).y)*cone));
     vec3 skyRadiance=textureLod(skyMap,skyUV(skyDirection),skyLod).rgb;
     vec3 diffuseSky=sampleSky(normalize(vec3(ref.xy,.46))).rgb;
     vec3 reflectedSky=mix(.65*waterColor,mix(skyRadiance,diffuseSky,.32*roughSea),skyVisibility);
     // Only aerated patches add extinction to the water's surface layer.
     vec2 bubbleLayer=vec2(1.6*whitecap.x+.48*whitecap.y,.32/max(.22,abs(dot(eye,n))));
     vec2 islandUv=(wp.xy-islandBedBounds.xy)/islandBedBounds.zw;
     float shoreFoam=0.,shoreWeight=0.;
     if(all(greaterThan(islandUv,vec2(0.)))&&all(lessThan(islandUv,vec2(1.)))){
       vec2 grid=vec2(textureSize(islandBedMap,0));
       vec2 sampleUv=(islandUv*(grid-1.)+.5)/grid;
       float bottom=-13.7+18.*texture2D(islandBedMap,sampleUv).r;
       float depth=max(0.,wp.z-bottom);
       // Fade to the actual shaded sand through the last few centimetres.
       // The 8-bit survey has a half-step uncertainty of about 3.5 cm.
       opacity=min(opacity,smoothstep(.045,.28,depth));
       shoreWeight=1.-smoothstep(2.,6.,depth);
       // A high view looks through a much shorter column than a grazing ray.
       // Keep sand and reef contrast in the shallows even under a light breeze.
       float clarity=(1.-smoothstep(5.,12.,depth))*smoothstep(.12,.65,eye.z);
       refractionVariance*=1.-.82*clarity;
       // Approximate the two-way light path even where the seabed falls
       // outside the transmission capture.
       float downCos=sqrt(1.-(1.-sunDir.z*sunDir.z)/(waterIOR*waterIOR));
       float upCos=sqrt(1.-(1.-eye.z*eye.z)/(waterIOR*waterIOR));
       float viewPath=depth/upCos;
       vec3 bottomLight=exp(-waterExtinction*(depth/downCos+viewPath)-bubbleLayer.x*min(viewPath,bubbleLayer.y));
       vec3 sand=vec3(.35,.46,.35);
       waterColor+=day*(1.-.78*storm)*vec3(.003,.066,.054)*(1.-smoothstep(.5,11.,depth));
       waterColor=mix(waterColor,sand,day*(1.-.72*storm)*bottomLight*(1.-smoothstep(3.5,10.,depth))
         *exp(-transmissionScattering(viewPath,refractionVariance)));
       // Shallow crests break when their height is a significant fraction
       // of the local depth. Keep the foam on those crests.
       float crest=wp.z-tide;
       shoreFoam=smoothstep(.05,.29,crest)*smoothstep(.05,.22,crest-.39*depth)
          *smoothstep(.29,.68,scum)*smoothstep(.025,.14,depth);
       #if OCEAN_DETAIL > 0
       shoreFoam=max(shoreFoam,breakers(depth,crest,breakingWind,wp.xy));
       #endif
     }
     float shade=day*(1.-storm)*(1.-directSun);
     waterColor*=mix(vec3(1.),vec3(.35,.48,.59),shade);
     color=mix(waterColor,reflectedSky,fres);
     #ifndef SIMPLE_SURFACE
     if(planarCapture>.5){
     // Start the optical ray on the displaced water surface. At a hull
     // touching the water the reflection and the real hull have the same
     // projection. The sail is farther from the surface and bends more.
     vec4 clip=mirrorMatrix*vec4(wp,1.);
     vec4 rayDir=mirrorMatrix*vec4(ref,0.);
     float probeLength=clamp(.16*eyeDistance,.20,2.);
     vec4 mirrorRay=clip+rayDir*probeLength;
     vec2 probeUV=mirrorRay.xy/max(.001,mirrorRay.w)*.5+.5;
     if(mirrorRay.w>.001&&all(greaterThan(probeUV,vec2(0.)))&&all(lessThan(probeUV,vec2(1.)))){
       float probeDepth=texture2D(reflectionDepth,probeUV).r;
       if(probeDepth<1.){
         vec4 probeHit=mirrorInverse*vec4(2.*probeUV-1.,2.*probeDepth-1.,1.);
         if(abs(probeHit.w)>.00001){
           float travel=clamp(dot(probeHit.xyz/probeHit.w-wp,ref),0.,100.);
           // Fade the depth correction at the capture's silhouette. The
           // initial probe then meets the same ray at either side of an edge.
           float coverage=textureLod(reflection,probeUV,0.).a;
           mirrorRay=clip+rayDir*mix(probeLength,travel,smoothstep(.15,.99,coverage));
         }
       }
     }
     vec2 uv=mirrorRay.xy/max(.001,mirrorRay.w)*.5+.5;
     vec2 mirrorMargin=min(uv,1.-uv);
     float mirrorVisible=step(.001,mirrorRay.w)*smoothstep(0.,.018,min(mirrorMargin.x,mirrorMargin.y));
     // Broaden reflected detail where the pixel spans several short ripples.
     float mirrorBlur=2.8*chop+smoothstep(6.,20.,eyeDistance)*(.65+1.4*roughSea*subpixel)*mix(1.,.22,lull);
     vec2 mirrorUV=clamp(uv,.001,.999);
     vec4 objects=texture2D(reflection,mirrorUV,mirrorBlur);
     // Color and depth must come from the same texel before interpolation.
     // Use the mip chain for minification, where a single depth cannot
     // describe the silhouette coverage across the pixel.
     vec2 reflectionFootprint=max(abs(dFdx(uv)),abs(dFdy(uv)))*reflectionSize;
     float filtered=1.-smoothstep(1.,2.5,max(reflectionFootprint.x,reflectionFootprint.y)*exp2(mirrorBlur));
     if(filtered>.001&&objects.a>.001){
       #ifdef PLANAR_REFRACTION
       if(planarCapture>1.5)objects=mix(objects,filteredReflection(mirrorUV,wp,ref),filtered);
       else
       #endif
       objects*=mix(1.,reflectionCoverage(mirrorUV,wp,ref,1.),filtered);
     }
     objects*=mirrorVisible*(1.-.90*chop);
     vec3 reflected=reflectedSky*(1.-objects.a)+objects.rgb;
     color=mix(waterColor,reflected,fres);
     #ifdef PLANAR_REFRACTION
     if(planarCapture>1.5){
     vec3 levelNormal=vec3(0.,0.,1.);
     // Compare both depths in the camera that captured the seabed.
     vec4 captureClip=throughMatrix*vec4(wp,1.);
     vec2 screen=captureClip.xy/max(.001,captureClip.w)*.5+.5;
     vec3 levelRay=refract(-eye,levelNormal,1./waterIOR);
     float surfaceDepth=captureClip.w;
     float rayScale=length(throughEye-wp)/max(.01,surfaceDepth);
     float straightDepth=viewDepth(texture2D(transmissionDepth,clamp(screen,.001,.999)).r);
     float opticalPath=clamp((straightDepth-surfaceDepth)*rayScale,0.,5.);
     #if OCEAN_DETAIL >= 2
     // The undistorted depth capture includes rocks and pilings that the
     // surveyed sand grid misses. Reject foreground and open-water samples.
     float wetEdge=shoreWeight*step(surfaceDepth,straightDepth)*(1.-smoothstep(.03,.58,opticalPath));
     float surge=smoothstep(-.16,.24,wp.z-tide);
     shoreFoam=max(shoreFoam,lace(wp.xy+.12*tm*baseDir,wetEdge*(.08+.27*surge)));
     #endif
     // At a narrow guard or skid a neighbouring depth texel can belong to the
     // seabed, moving a near-surface object's refracted silhouette several metres.
     // Bound the bend by the short water path where a ray crosses a Piccard.
     float housingCoverage=0.;
     for(int i=0;i<subPortCount;++i){
       float scale=subPorts[i].w/.168;
       vec3 towardBody=subPorts[i].xyz-.51*scale*subForwards[i]-wp;
       float along=dot(towardBody,-eye);
       float rad2=max(0.,dot(towardBody,towardBody)-along*along);
       float weight=(1.-smoothstep(.60*scale*scale,scale*scale,rad2))*smoothstep(-.95*scale,-.70*scale,along);
       opticalPath=mix(opticalPath,min(opticalPath,max(.04*scale,along+.25*scale)),weight);
       housingCoverage=max(housingCoverage,weight);
     }
     // A deep sample spans many short ripples. Their unresolved slopes reduce
     // contrast in throughSample instead of dragging the same texel into ribbons.
     vec2 pathSlope=mix(d,displacementSlope,.8*smoothstep(.75,5.,opticalPath));
     vec3 bentRay=refract(-eye,normalize(vec3(-pathSlope,1.)),1./waterIOR);
     vec4 bend=throughMatrix*vec4(.60*bendLimit*(bentRay-levelRay),0.);
     vec4 refractedClip=captureClip+opticalPath*bend;
     vec2 refrUV=clamp(refractedClip.xy/max(.001,refractedClip.w)*.5+.5,.001,.999);
     // The straight ray can see the seabed while a refracted ray hits the
     // near hull. Reproject at that shorter path to avoid dragging a second
     // silhouette out into open water with the full seabed displacement.
     float hitDepth=viewDepth(texture2D(transmissionDepth,refrUV).r);
     float hitPath=clamp((hitDepth-surfaceDepth)*rayScale,0.,opticalPath);
     refractedClip=captureClip+hitPath*bend;
     refrUV=clamp(refractedClip.xy/max(.001,refractedClip.w)*.5+.5,.001,.999);
     float edgeWidth=max(.008,.5*fwidth(surfaceDepth));
     #ifdef MOBILE_WATER
     vec4 transmitted=filteredThrough(refrUV,surfaceDepth,rayScale,edgeWidth,waterColor,bubbleLayer,refractionVariance);
     #else
     vec2 samplePixel=refrUV*transmissionSize;
     float footprint=max(length(dFdx(samplePixel)),length(dFdy(samplePixel)));
     float centrePath=max(0.,(viewDepth(texture2D(transmissionDepth,refrUV).r)-surfaceDepth)*rayScale);
     float blur=clamp(smoothstep(14.,38.,eyeDistance)*smoothstep(.6,3.,centrePath)
                      +.35*smoothstep(.75,2.,footprint),0.,1.);
     // Soften magnified texels around the housing without increasing the
     // resolution of the full-scene transmission capture.
     blur=max(blur,chop*smoothstep(.03,.48,centrePath));
     blur=max(blur,.8*housingCoverage*(1.-smoothstep(.7,1.2,footprint)));
     vec4 transmitted=blur>.025
       ?distantThrough(refrUV,surfaceDepth,rayScale,edgeWidth,waterColor,bubbleLayer,refractionVariance,blur)
       :filteredThrough(refrUV,surfaceDepth,rayScale,edgeWidth,waterColor,bubbleLayer,refractionVariance);
     #endif
     // A bent ray can land on the dry hull. Refill uncovered samples using
     // the straight ray, preserving the water path of each underlying texel.
     if(transmitted.a<.995){
       vec4 straight=filteredThrough(screen,surfaceDepth,rayScale,edgeWidth,waterColor,bubbleLayer,refractionVariance);
       transmitted.rgb+=straight.rgb*max(0.,straight.a-transmitted.a)/max(.001,straight.a);
     }
     vec2 frameMargin=min(screen,1.-screen);
     float visible=smoothstep(0.,.025,min(frameMargin.x,frameMargin.y))*step(.001,surfaceDepth);
     color=mix(waterColor+visible*transmitted.rgb,reflected,fres);
     }
     #endif
     }
     #endif
     // Rough patches scatter more light away from the view. Keep direct sun
     // glitter and foam above the darker surface so gusts are legible at sea level.
     color*=mix(vec3(1.),vec3(.62,.70,.75),puff*mix(.60,1.,day));
     #if OCEAN_DETAIL > 0
     // A steep face reflects the dark trough. Ripples tipped toward
     // the sky catch light even when the underlying face is in shadow.
     float glancing=1.-smoothstep(.035,.26,abs(dot(n,eye)-.12));
     color+=day*windChop*glancing*skyVisibility*vec3(.048,.062,.076);
     #endif
     float glintWidth=mix(.00012,.002,subpixel)+slopeVariance*(.006+.038*chop+.42*subpixel+.48*distant)
        +.25*footprintSlope*footprintSlope;
     float specular=sunReflection(n,eye,glintWidth);
     if(specular>.00015)color+=vec3(1.65,1.53,1.36)*directSun*sampleSky(sunDir).a*specular;
     color+=vec3(.62,.7,1.)*smoothstep(0.,.025,moonDir.z)*pow(max(dot(ref,moonDir),0.),260.);
     // Fresh foam travels with the crest. Older foam travels with the surface
     // drift and stretches downwind into streaks separated by clear water.
     float detail=1.-smoothstep(.08,.55,length(fwidth(wp.xy)));
     // Across the crest, use the windward slope of the breaking wave. Along
     // it, the same pieces of froth travel with the lip as it rolls forward.
     float slope=dot(seaSlope,baseDir);
     vec2 delta=wp.xy-foamTravel.zw;
     vec2 lip=vec2(dot(delta,baseDir),dot(delta,vec2(-baseDir.y,baseDir.x)));
     vec2 lipUV=vec2(.19*lip.y+.06*sin(.57*lip.y+.22*lip.x),.48+.70*clamp(slope,-.28,.28));
     float core=texture2D(foamTexture,lipUV).g;
     float density=1.-exp(-6.0*whitecap.x);
     float fresh=density*mix(.52,.22+.60*core,detail);
     float film=1.-exp(-(1.82+1.48*windChop)*whitecap.y);
     float residue=film*(.06+.74*trace.r);
     #if OCEAN_DETAIL > 0
     // History supplies coverage on a coarser grid. Resolve the thin spilling
     // edge at crest speed and carry its broken trails with the slower drift.
     if(density>.006){
       vec2 lipGrain=texture2D(foamTexture,lip*vec2(.24,.15)).rb;
       vec2 curl=facetNoise(lip*vec2(.82,.56)+.32*lipGrain);
       vec2 crestUV=lip*vec2(1.29,.41)+.26*curl+.13*lipGrain+.065*seaSlope;
       float crestLace=texture2D(swimmerFoam,crestUV).r;
       float line=abs(slope+.028+.068*(crestLace-.5)+.055*(lipGrain.x-.5));
       float shoulder=1.-smoothstep(.007,.114+.04*subpixel,line);
       float ridge=smoothstep(.19,.65,crestLace+.16*core+.19*density+.18*lipGrain.r);
       fresh=density*mix(.50,(.05+ridge)*(.10+.96*shoulder),detail);
     }
     if(film>.006){
       vec2 drift=driftCoord+.13*trace.rb+.40*seaSlope;
       vec2 q=vec2(.72*dot(drift,baseDir),1.6*dot(drift,vec2(-baseDir.y,baseDir.x)));
       float threads=texture2D(swimmerFoam,mat2(.28,.17,-.17,.28)*q).r;
       float bubbles=texture2D(swimmerFoam,mat2(.46,-.81,.81,.46)*q+.035*tm).r;
       float network=smoothstep(.24,.61,.45*threads+.55*bubbles+.17*film+.12*trace.r);
       residue=film*(.015+.98*network);
     }
     #endif
     float foam=1.-(1.-fresh)*(1.-.80*residue);
     if(${hobieSurface&&planing?'false':'bowFoamAvailable>.5'}&&nearBowField(wp.xy,4.)){
       vec2 local=bowLocal(wp.xy);
       // Modelica supplies breaking coverage, not opaque white pigment.
       // Advect bubbles with the water so the arms don't move like a decal.
       vec2 drift=wp.xy-spectrumDrift;
       vec2 shear=texture2D(swimmerFoam,drift*.47+vec2(.025,-.018)*tm).rg-.5;
       float coverage=bowFoamCoverage(local+shear*vec2(.085,.12));
       if(coverage>0.){
         vec2 q=drift+.12*shear;
         float lace=texture2D(swimmerFoam,q*1.34).r;
         float bubbles=texture2D(swimmerFoam,mat2(2.7,-1.8,1.8,2.7)*q+.06*tm).r;
         float aeration=coverage*(.42+.58*coverage);
         float clusters=smoothstep(.34,.74,.54*lace+.46*bubbles+.23*shear.x+.12*aeration);
         float film=aeration*(.052+.53*clusters);
         foam=max(foam,film*${hobieSurface?'.52':'1.'});
       }
     }
     if(swimmer.y>0.){
       vec2 drift=wp.xy-.10*tm*baseDir;
       float threads=texture2D(swimmerFoam,drift*.64).r;
       float flecks=texture2D(swimmerFoam,vec2(.80*drift.x+.60*drift.y,-.60*drift.x+.80*drift.y)*.37+.27).r;
       float wakeCover=smoothstep(.05,.79,min(1.,swimmer.y));
       float froth=smoothstep(.20,.68,.73*threads+.27*flecks+.16*wakeCover);
       foam=max(foam,wakeCover*(.11+.89*froth));
     }
     foam=max(foam,shoreFoam*mix(1.,.55,smoothstep(.05,.32,swell.x)));

     #ifdef ROLLING_SURFACE
     float hollow=smoothstep(.50,.62,surf.x)*(1.-smoothstep(.71,.83,surf.x));
     hollow*=smoothstep(.32,.42,surf.y)*(1.-smoothstep(.49,.60,surf.y));
     color*=1.-.42*hollow;
     #ifdef WIND_SEA
     foam=max(foam*(1.-.45*turn),aeratedCrest());
     #else
     float cover=smoothstep(.06,.24,surf.x)*(1.-smoothstep(.78,.96,surf.x));
     foam=max(foam*(1.-cover),aeratedCrest());
     #endif
     #endif
     if(span<=0.&&wp.z>pierDeckZ&&planarCapture<1.5)
       opacity*=mix(.28,1.,max(clamp(foam,0.,1.),smoothstep(0.,.32,wp.z-pierDeckZ)));
     if(planarCapture<1.5&&span<1.2)
       opacity*=1.-fenderTransmission(wp,eye)*(1.-fres)*(1.-clamp(foam,0.,1.));
     float foamLight=day*(1.-.51*storm);
     vec3 litFoam=mix(vec3(.86,.62,.46),vec3(.88,.93,.94),smoothstep(0.,.36,sunDir.z));
     vec3 foamColor=mix(vec3(.06,.10,.14),litFoam,foamLight);
     foamColor*=mix(vec3(1.),vec3(.39,.51,.66),shade)*(.75+.32*max(0.,dot(n,sunDir)));
     color=mix(color,foamColor,min(1.,foam*(.86+.18*roughSea)));
     #ifndef DISABLE_STERN_FOAM
     float stern=sternFoam(wp.xy);
     color=mix(color,foamColor*(.84+.16*max(0.,dot(n,sunDir))),stern);
     #endif
     float haze=1.-exp(-(.0021+.004*storm)*max(0.,eyeDistance-22.))*(1.-smoothstep(180.,540.,eyeDistance));
     color=mix(color,skyColor(normalize(vec3(-eye.xy,.01))),haze);
   }
   if(cruiserCount>0)color+=lampScatter(wp,day)*(.70+.30*smoothstep(-.14,.14,dot(d,baseDir)));
   return color;
 }
 void main(){
   #ifdef ROLLING_SURFACE
   if(surf.w<.005||under>.5)discard;
   #endif
   vec3 offset=cameraPosition-wp;
   float eyeDistance=length(offset);
   vec3 eye=offset/max(.001,eyeDistance);
   float day=smoothstep(-.12,.22,sunDir.z);
   float opacity=1.;
   vec3 color=eyeDistance<=540.?surfaceColor(eye,eyeDistance,day,opacity):
     under>.5?vec3(.013,.105,.145)*(.22+.78*day):skyColor(normalize(vec3(-eye.xy,.01)));
   if(under>.5){
     color*=exp(-vec3(.12,.096,.075)*max(0.,tide-cameraPosition.z));
     // Match the fog on nearby meshes where they intersect the water surface.
     float opticalDepth=underwaterFogDensity/gl_FragCoord.w;
     float zenith=max(0.,-eye.z);
     // Water-to-eye attenuation is already applied to transmitted sky above.
     // Toward the horizon, retain the same visibility as submerged geometry.
     float skyWindow=smoothstep(.50,.82,zenith);
     float visibility=mix(exp(-opticalDepth*opticalDepth),1.,skyWindow);
     // Daylight scattered down from the surface makes the upper water column
     // brighter even just outside the refracted window. It fades with depth.
     vec3 downwelling=vec3(.018,.110,.145)*day*(1.-.40*storm)*
       exp(-.064*max(0.,tide-cameraPosition.z))*zenith*zenith;
     color=mix(underwaterFogColor+downwelling,color+downwelling,visibility);
   }
   gl_FragColor=vec4(color,opacity);
   #include <tonemapping_fragment>
   #include <colorspace_fragment>
 }`}));
 // Draw after the bed, still writing depth before transparent spray and wash.
 water.renderOrder=1;
 water.material.blending=THREE.CustomBlending;
 water.material.blendSrcAlpha=THREE.OneFactor;
 oceanSurface.receiveSun(THREE,water,sun);
 scene.add(water);

 const sternField=sternFoamField(U),bowSprayArea=new Float64Array(4);
 const trails=cruiserSurface?null:sailingFoam(U,sternField);
 const shoulders=[new Float32Array(44*4),new Float32Array(44*4)];
 function sampleCruiserFoam(trail){
   // Offset the aerated shoulders normal to the recorded transom path.
   // Each pair of water-frame samples is 0.1 s apart. Keep the local
   // departure speed and direction through turns and throttle changes.
   for(const arm of shoulders)arm.fill(0);
   for(let i=0;i+7<(trail?.length??0);i+=4){
     if(trail[i+2]<=0||trail[i+6]<=0)continue;
     const dx=trail[i]-trail[i+4],dy=trail[i+1]-trail[i+5],ds=Math.hypot(dx,dy);
     if(ds<.3||ds>3)continue;
     const age=.025*i,speed=ds*10,breaking=Math.min(1,(speed-3)/6);
     const span=1.85+age*Math.min(3.5,.22*speed);
     const width=.82+.49*age+.32*breaking;
     const strength=breaking*trail[i+2]*Math.exp(-age*.33);
     for(let side=0;side<2;side++){
       const scale=(1-2*side)*span/ds;
       shoulders[side].set([trail[i]-dy*scale,trail[i+1]+dx*scale,strength,width],i);
     }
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
     const area=bowSprayArea;
     const heading=Math.atan2(strips[16]-strips[1],strips[15]-strips[0]);
     const c=Math.cos(heading),s=Math.sin(heading);
     for(let h=0;h<2;h++)for(let i=0;i<2;i++){
       const k=h*18+12+3*i,index=2*h+i;
       const dx=strips[k]-strips[k-3],dy=strips[k+1]-strips[k-2];
       const spacing=Math.max(.1,Math.hypot(dx,dy));
       const wet=Math.max(0,strips[k+2]);
       // Meter the water intercepted by the two forward sections. Place
       // each source outside its hull instead of launching across the deck.
       const width=(h===0?1:-1)*(i===0?.16:.095);
       const x=strips[k]-s*width,y=strips[k+1]+c*width;
       spray.positions[index].set(x,y,0);
       area[index]=wet/spacing;
     }
     for(let h=0;h<2;h++)area[2*h]=Math.max(0,area[2*h]-area[2*h+1]);
     spray.sample(time,area,Math.max(0,speed),heading);
   }
 }
 const encodeHeight=h=>Math.round(65535*Math.max(0,Math.min(1,(h+8)/16)));
 let firstTile=true;
 function readIncidentWaveFrame(){
   return {tile:firstTile?null:tile,blend:U.blend.value,swell:U.swell.value,center:U.swellCenter.value,
     shortModes:U.shortModes.value,bearing:U.bearing.value,wind:U.referenceWind.value,
     spectrum:spectrumTexture,incident:incidentTexture,period:U.spectrumPeriod.value,drift:U.spectrumDrift.value,
     spectrumBlend:U.spectrumBlend.value,wakeAvailable:U.wakeAvailable.value,hullSpectrumOnly:U.hullSpectrumOnly.value,
     boat:U.boat.value,sternFoam:U.sternFoamMap.value,sternRegion:U.sternFoamRegion.value,
     bow:bowTexture,bowLength,bowAvailable:U.bowAvailable.value};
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
 // Bilinear, periodic sampling at the texel centres used by backgroundHeightAt.
 function sampleSurface(east,north,optical=false){
   function sample(data,n,x,y,blend){
     const ix=Math.floor(x),iy=Math.floor(y),fx=x-ix,fy=y-iy;
     let value=0;
     for(let j=0;j<2;j++)for(let i=0;i<2;i++){
       const k=4*(((iy+j)&(n-1))*n+((ix+i)&(n-1)));
       value+=(i?fx:1-fx)*(j?fy:1-fy)*displayedHeight(data,k,blend);
     }
     return value;
   }
   const swell=U.swell.value,center=U.swellCenter.value,period=U.spectrumPeriod.value;
   let h=U.tide.value+swell.x*Math.sin(swell.y+(east-center.x)*swell.z+(north-center.y)*swell.w);
   if(!firstTile)h+=sample(pixels,32,east/2,north/2,U.blend.value)*16/65535-8;
   if(period>0){
     const drift=U.spectrumDrift.value;
     const x=64*(east-drift.x)/period,y=64*(north-drift.y)/period,blend=U.spectrumBlend.value;
     const data=U.wakeAvailable.value?incidentBytes:spectrumBytes;
     let packed=U.hullSpectrumOnly.value?32768:sample(data,64,x,y,blend);
     if(optical&&U.wakeAvailable.value){
       const boat=U.boat.value,r=Math.hypot(east-boat.x,north-boat.y);
       const weight=periodicWakeWeight(r,period);
       if(weight>0)packed+=(sample(spectrumBytes,64,x,y,blend)-packed)*weight;
       if(U.bowAvailable.value&&r<bowLength/2){
         const c=Math.cos(boat.z),s=Math.sin(boat.z),dx=east-boat.x,dy=north-boat.y;
         const u=dx*c+dy*s,v=-dx*s+dy*c;
         h+=(sample(bowBytes,32,32*u/bowLength,32*v/bowLength,blend)-32768)/8192;
       }
     }
     h+=(packed-32768)/8192;
   }
   const f=Math.max(0,Math.min(1,(Math.hypot((east-46)/27,(north-17)/16)-.45)/.65));
   h=U.tide.value+(.32+.68*f*f*(3-2*f))*(h-U.tide.value);
   if(optical)h+=swimmerWater.elevation(east,north);
   return h;
 }
 // Match the displaced mesh at a hull probe. Keep this out of bulk samples
 // for sonar, wildlife and the background sea.
 function sampleHullWater(east,north){
   const h=sampleSurface(east,north,true),wind=U.referenceWind.value;
   if(wind<=2)return h;
   const smooth=x=>x<=0?0:x>=1?1:x*x*(3-2*x);
   const range=U.shortWaveRange.value,offset=Math.max(Math.abs(east-water.position.x),Math.abs(north-water.position.y));
   let detail=1-smooth((offset-range.x)/Math.max(.001,range.y-range.x));
   if(hasHullWake)detail*=smooth((Math.hypot(east-U.boat.value.x,north-U.boat.value.y)-2.8)/2.2);
   if(detail<=0)return h;
   const c=Math.cos(U.bearing.value),s=Math.sin(U.bearing.value),a=c*east+s*north,b=c*north-s*east;
   const swell=U.swell.value,center=U.swellCenter.value;
   const phase=swell.y+(east-center.x)*swell.z+(north-center.y)*swell.w;
   const lee=-swell.x*Math.cos(phase)*(swell.z*c+swell.w*s);
   const modes=U.shortModes.value;
   let chop=0;
   for(let i=0;i<modes.length;i+=4)chop+=modes[i+2]*Math.cos(a*modes[i]+b*modes[i+1]+modes[i+3]);
   const lift=3.1*Math.max(0,chop)**2;
   return h+detail*(1-.62*smooth((lee-.015)/.135))*(chop+.17*lift/(.17+lift)*smooth((wind-4)/8));
 }
 // Copy the presented physical wave cells for a Modelica observation in another worker.
 function waterSnapshot(east,north){
   const {x:amplitude,y:phase,z:kEast,w:kNorth}=U.swell.value;
   const center=U.swellCenter.value,drift=U.spectrumDrift.value,period=U.spectrumPeriod.value;
   const origins=new Float64Array(4),spacing=new Float64Array(2),tiles=new Float64Array(32);
   function copyTile(index,data,size,cellWidth,driftX,driftY,blend,scale,offset){
     const ix=Math.floor((east-driftX)/cellWidth)-1,iy=Math.floor((north-driftY)/cellWidth)-1;
     origins[index*2]=driftX+ix*cellWidth;
     origins[index*2+1]=driftY+iy*cellWidth;
     spacing[index]=cellWidth;
     for(let y=0;y<4;y++)for(let x=0;x<4;x++){
       const k=4*(((iy+y)&(size-1))*size+((ix+x)&(size-1)));
       tiles[index*16+y*4+x]=displayedHeight(data,k,blend)*scale+offset;
     }
   }
   if(!firstTile)copyTile(0,pixels,32,2,0,0,U.blend.value,16/65535,-8);
   if(period>0&&!U.hullSpectrumOnly.value)copyTile(1,U.wakeAvailable.value?incidentBytes:spectrumBytes,
     64,period/64,drift.x,drift.y,U.spectrumBlend.value,1/8192,-4);
   return {tide:U.tide.value,swell:[amplitude,phase-center.x*kEast-center.y*kNorth,kEast,kNorth],origins,spacing,tiles};
 }
 U.meshCenter={value:water.position};
 const mirrorCamera=new THREE.PerspectiveCamera(),reflectRT=new THREE.WebGLRenderTarget(512,320),throughRT=new THREE.WebGLRenderTarget(512,320);
 // Mip-filter thin silhouettes as ripple distortion minifies the reflected image.
 reflectRT.depthTexture=new THREE.DepthTexture(512,320,THREE.UnsignedIntType);
 U.reflectionDepth={value:null};U.mirrorInverse={value:new THREE.Matrix4()};
 U.reflectionSize={value:new THREE.Vector2(512,320)};
 reflectRT.texture.generateMipmaps=true;
 reflectRT.texture.minFilter=THREE.LinearMipmapLinearFilter;
 throughRT.depthTexture=new THREE.DepthTexture(512,320,THREE.UnsignedIntType);
 U.throughMatrix={value:new THREE.Matrix4()};U.throughEye={value:new THREE.Vector3()};
 U.transmissionDepth={value:null};U.cameraRange={value:new THREE.Vector2()};
 U.transmissionSize={value:new THREE.Vector2(512,320)};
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
 let baseThroughWidth=320,baseThroughHeight=200;
 function clipReflectionAtSurface(){
   // Replace the reflected camera's near plane. Geometry is clipped in the
   // rasterizer, so the reflection uses the regular material programs.
   if(mirrorClip.distanceToPoint(mirrorCamera.position)>=0)return false;
   const matrix=mirrorCamera.projectionMatrix,projection=matrix.elements;
   viewPlane.copy(mirrorClip).applyMatrix4(mirrorCamera.matrixWorldInverse);
   clip.set(viewPlane.normal.x,viewPlane.normal.y,viewPlane.normal.z,viewPlane.constant);
   corner.set(Math.sign(clip.x),Math.sign(clip.y),1,1).applyMatrix4(mirrorCamera.projectionMatrixInverse);
   const distance=clip.dot(corner);
   if(distance<=1e-6)return false;
   clip.multiplyScalar(2/distance);
   projection[2]=clip.x;projection[6]=clip.y;projection[10]=clip.z+1;projection[14]=clip.w;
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
     const twiceHeight=2*surfaceZ;
     mirrorCamera.position.z=twiceHeight-camera.position.z;mirrorLook.z=twiceHeight-mirrorLook.z;
     mirrorCamera.up.setFromMatrixColumn(camera.matrixWorld,1);mirrorCamera.up.z*=-1;mirrorCamera.lookAt(mirrorLook);mirrorCamera.updateMatrixWorld();
     // A crest between two hulls can be higher than their waterlines. Keep
     // their lowest local surface in the capture. The depth sample in the
     // water shader clips each hit to its wave at the actual hit position.
     const bx=water.position.x,by=water.position.y,r=3;
     const floor=Math.min(surfaceZ,sampleSurface(bx-r,by,true),sampleSurface(bx+r,by,true),
       sampleSurface(bx,by-r,true),sampleSurface(bx,by+r,true));
     mirrorClip.constant=-floor+.035;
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
     let closeHousing=false;
     const ports=U.subPorts.value;
     for(let i=0;i<U.subPortCount.value;i++){
       if(Math.hypot(camera.position.x-ports[4*i],camera.position.y-ports[4*i+1],
         camera.position.z-ports[4*i+2])<16){closeHousing=true;break;}
     }
     U.nearHousing.value=Number(closeHousing);
     const view=U.viewport.value,nearScale=Math.min(1,768/Math.max(1,view.x,view.y));
     const width=closeHousing?Math.max(baseThroughWidth,Math.round(nearScale*view.x)):baseThroughWidth;
     const height=closeHousing?Math.max(baseThroughHeight,Math.round(nearScale*view.y)):baseThroughHeight;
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
   sprayEnabled=profile.spray??profile.detail>=2;
   if(!sprayEnabled)spray?.clear();
   skyOnly=Boolean(profile.skipCaptures);
   allowRefraction=!skyOnly&&profile.refraction!==false;
   if(!profile.detail){trails?.clear();sternField.clear();}
   detachCaptures();
   const compactMobile=mobileWater&&profile.compactOnMobile;
   const lowMobileHobie=mobileWater&&hobieSurface&&vertexSlope;
   const meshKey=lowMobileHobie?48:compactMobile?96:profile.mesh;
   if(waterMeshKey!==meshKey){
     water.geometry.dispose();
     water.geometry=waterMesh(meshKey);
     waterMeshKey=meshKey;
   }
   // Match the optical foam map to the small drawing buffer on a Low touch-device Hobie.
   const foamResolution=mobileWater?Math.min(profile.foam,profile.compactOnMobile?320:512):profile.foam;
   whitecaps.setResolution(lowMobileHobie?192:foamResolution);
   if(vertexSlope||compactMobile)U.shortWaveRange.value.set(4,10);
   else U.shortWaveRange.value.set(9,21);
   simpleCapture=vertexSlope;
   simpleReflection=Boolean(profile.compactReflection);
   water.material.defines=vertexSlope||compactMobile?{VERTEX_SLOPE:1}:{};
   if(mobileWater)water.material.defines.MOBILE_WATER=1;
   if(skyOnly)water.material.defines.SIMPLE_SURFACE=1;
   if(allowRefraction)water.material.defines.PLANAR_REFRACTION=1;
   if(!profile.detail)Object.assign(water.material.defines,{DISABLE_STERN_FOAM:1,DISABLE_BOW_FIELD:1});
   water.material.defines.OCEAN_DETAIL=profile.detail;
   U.oceanDetail.value=profile.detail;
   water.material.needsUpdate=true;
   skyTarget.setSize(Math.round(768*profile.sky),Math.round(192*profile.sky));lastSky=-Infinity;
   if(profile.skipCaptures){reflectRT.dispose();throughRT.dispose();return;}
   if(!allowRefraction)throughRT.dispose();
   captureScale=profile.capture;
   resizeCaptures(1);
 }
 function resizeCaptures(ratio){
   detachCaptures();
   captureRatio=ratio;
   const detail=compactCapture?.75:1;
   const scale=captureScale*ratio*detail;
   const width=Math.max(1,Math.round(512*scale)),height=Math.max(1,Math.round(320*scale));
   reflectRT.setSize(width,height);
   U.reflectionSize.value.set(reflectRT.width,reflectRT.height);
   baseThroughWidth=Math.max(320*detail,width);baseThroughHeight=Math.max(200*detail,height);
   throughRT.setSize(baseThroughWidth,baseThroughHeight);U.transmissionSize.value.set(baseThroughWidth,baseThroughHeight);
 }
 function dispose(){
   for(const target of [...airTargets,reflectRT,throughRT,skyTarget])target.dispose();
   for(const mesh of [water,dome,skyPass.children[0]]){mesh.geometry.dispose();mesh.material.dispose();}
   U.vaporField.value.dispose();spray?.dispose();whitecaps.dispose();U.foamTexture.value.dispose();swimmerFoam.dispose();sternField.dispose();
 }
 return {U,dome,water,readIncidentWaveFrame,updateWhalers,lightField,shortWaves,foamPatchGLSL,breakerShader:oceanSurface.sunShadow+field+shortWaves,heightShader:oceanHeightGLSL+shortWaves,renderThroughAir,updateShortWaves,updateWhitecaps:whitecaps.update,dispose,drawSpray:t=>sprayEnabled&&spray?.draw(t),samplePlaning:(...args)=>sprayEnabled&&spray?.sample(...args,U.oceanDetail.value),swimmerWater,sampleSurface,sampleHullWater,waterSnapshot,sampleWind,readBowGrid,readWakeGrid,update,updateSpectrum,updateHullSpectrum,updateHullFoam,updateWind,capture,setQuality,resizeCaptures,updateSky};
}

// Low maritime cloud banks in world coordinates. Soft particles scatter light
// at different depths; local extinction also fades opaque geometry inside a bank.
function harborClouds(T,scene){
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
  const light={value:new T.Vector3(0,0,1)};
  material.onBeforeCompile=shader=>{
    shader.uniforms.cloudLight=light;
    shader.fragmentShader='uniform vec3 cloudLight;\n'+shader.fragmentShader.replace('#include <map_fragment>',`
      #include <map_fragment>
      vec2 q=vMapUv*2.-1.;
      vec3 n=normalize(vec3(q,sqrt(max(.02,1.-dot(q,q)))));
      diffuseColor.rgb*=.70+.30*max(0.,dot(n,mat3(viewMatrix)*cloudLight));
    `);
  };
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
    light.value.copy(elevation>0?sky.sunDir.value:sky.moonDir.value);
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
