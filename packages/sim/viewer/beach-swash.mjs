// A single wave packet drives both the overturning lip and its trailing sheet.
const packetGLSL=`
  uniform float shoreWind;
  float shoreAmplitude(){
    return length(vec2(swell.x,shoreWind));
  }
  vec4 shorePacket(vec2 p,vec2 inward){
    float phase=swell.y+dot(p-swellCenter,swell.zw);
    float lobe=sin(dot(p,vec2(.57,.43))+.43*tm);
    float shoal=sin(dot(p,vec2(1.06,-.68))-.27*tm+.64*lobe);
    float ragged=sin(dot(p,vec2(2.53,1.87))+.61*tm+shoal);
    // Longer sets change which part of a breaker runs farthest up the sand.
    float group=sin(dot(p,vec2(.19,-.26))+.34*tm+.68*lobe);
    float strength=smoothstep(-.72,.67,.48*group+.34*lobe+.51*shoal+.19*ragged);
    float progress=atan(cos(phase),sin(phase))+.21*lobe+.17*shoal+.045*ragged;
    vec2 dir=swell.zw/max(.001,length(swell.zw));
    float onshore=dot(vec2(cos(bearing),sin(bearing)),inward);
    float exposure=mix(dot(dir,inward),onshore,shoreWind/max(.001,shoreWind+swell.x));
    return vec4(progress,strength,ragged,smoothstep(-.42,.78,exposure));
  }`;

// Shared by the free surface, the curling tip, rock wash and the camera port.
export const breakingSurfaceGLSL=packetGLSL+`
  uniform sampler2D whitecapMap,shoreLine;
  uniform vec3 whitecapBounds;
  uniform vec4 surfControl;
  vec2 lipOrigin(vec2 surface,vec2 crest,float lip,float frame){
    float airborne=smoothstep(.25,.36,frame)*(1.-smoothstep(.49,.59,frame));
    return mix(surface,crest,lip*airborne);
  }
  float shoreRun(float progress,float beat){
    float spent=smoothstep(.57,.86,(progress+1.2)*.375);
    return mix(.96,1.96,beat)*progress*(1.-.49*spent);
  }
  float breakerSize(vec4 packet){
    return clamp(.105+.64*shoreAmplitude(),.105,.68)*mix(.35,1.,packet.w)*mix(.48,1.16,packet.y);
  }
  float shoreRise(vec2 point){
    vec2 delta=point-surfControl.xy;
    float radius=length(delta);
    if(surfControl.z==0.||radius>80.||radius<1.)return 0.;
    float angle=atan(delta.y,delta.x)/6.2831853;
    vec4 coast=textureLod(shoreLine,vec2(angle+.5/float(textureSize(shoreLine,0).x),.5),0.);
    vec2 inward=normalize(coast.zw);
    float distanceIn=dot(delta-coast.xy,inward);
    if(abs(distanceIn)>6.)return 0.;
    vec4 packet=shorePacket(surfControl.xy+coast.xy,inward);
    float age=packet.x;
    float beat=smoothstep(.04,.32,shoreAmplitude());
    float size=breakerSize(packet);
    float phase=smoothstep(-1.76,-.6,age)*(1.-smoothstep(.32,1.36,age));
    float ahead=distanceIn-shoreRun(age,beat);
    // A broad rising back, a short falling face, then a shallow trough.
    float pitch=smoothstep(-.58,-.16,age)*(1.-smoothstep(.26,.68,age));
    float width=.34+1.52*size;
    float face=(ahead+.42*size*pitch)/width;
    float ridge=1.-smoothstep(0.,face<0.?1.94:mix(.82,.34,pitch),abs(face));
    float hollow=1.-smoothstep(0.,1.18,abs(face-mix(1.12,.75,pitch)));
    return size*phase*(.85*ridge-.24*hollow);
  }
  float breakerRise(vec2 point){
    float beach=shoreRise(point);
    if(surfControl.w==0.||whitecapBounds.z<=0.||referenceWind<=3.4)return beach;
    float range=length(point-meshCenter.xy);
    if(range>=24.)return beach;
    vec2 wind=vec2(cos(bearing),sin(bearing));
    vec2 p=point-whitecapBounds.xy;
    // Advect the ridge onto its downwind shoulder. Draw the trough
    // immediately in front of it from the same active crest history.
    float activity=textureLod(whitecapMap,foamPatchUV(p-.09*wind),0.).r;
    float behind=textureLod(whitecapMap,foamPatchUV(p-.56*wind),0.).r;
    float ridge=smoothstep(.014,.24,activity)-.36*smoothstep(.014,.24,behind);
    float rise=mix(.055,.175,smoothstep(3.4,13.,referenceWind));
    return beach+rise*ridge*(1.-smoothstep(10.,24.,range));
  }
`;

// Trace the same survey triangles up to the high water contour. Precompute
// each transect on a tide change so the GPU only moves the water and foam.
export function fitSwash(mesh,line,terrain,tide,steps){
  const {position,shore}=mesh.attributes,[cx,cy]=terrain.center;
  for(let i=0;i<=line.length;i++){
    const [x,y]=line[i%line.length],dx=cx-x,dy=cy-y,r=Math.hypot(dx,dy);
    const at=d=>terrain.height((d/r-1)*dx,(d/r-1)*dy);
    let lo=0,hi=r;
    for(let j=0;j<12;j++){
      const mid=(lo+hi)*.5;
      if(at(mid)<tide+.93)lo=mid;else hi=mid;
    }
    for(let j=0;j<=steps;j++){
      const k=i*(steps+1)+j,d=hi*j/steps;
      position.setXYZ(k,x+dx*d/r,y+dy*d/r,at(d));
      shore.setXYZW(k,x,y,d,hi);
    }
  }
  position.needsUpdate=shore.needsUpdate=true;
}

export const washVertex=`
  attribute vec4 shore;
  uniform vec2 beachCenter;
  varying vec4 sheet,travel;
  varying vec2 uvFoam;
  varying vec3 sheetPoint;
  void main(){
    vec2 p=shore.xy,dir=normalize(beachCenter-p);
    vec4 packet=shorePacket(p,dir);
    // Drain the previous sheet while the next crest steepens offshore.
    float age=mod(packet.x,6.2831853);
    float beat=smoothstep(.015,.44,shoreAmplitude());
    float power=(.63+.37*packet.w)*(.55+.45*packet.y);
    float climb=(.25+.60*beat)*power;
    float depth=clamp(2.5*shoreAmplitude(),.19,3.);
    float range=shore.w*(depth+climb)/(depth+.93);
    // Shoreward motion slows under gravity, then reverses into backwash.
    float t=clamp((age-.22)/2.15,0.,1.);
    float back=smoothstep(2.37,5.87,age);
    float front=range*(t*(2.-t)-.92*back);
    float edge=mix(front-shore.z,(climb-(1.-front/range)*(depth+climb)+tide-position.z)*3.7,.46);
    float fade=smoothstep(.23,.68,age)*(1.-smoothstep(4.84,6.25,age));
    float base=heightAt(position.xy)+shortWaveHeight(position.xy);
    float lip=1.-smoothstep(0.,.47,abs(edge-.16));
    // A low rolling bore spreads out into a thin film at maximum reach.
    float bore=(1.-smoothstep(.4,2.37,age))*power;
    float film=.01+fade*(.024+.036*bore+lip*(.041+.14*bore)*(1.-back));
    film*=smoothstep(-.18,.12,edge);
    vec3 q=vec3(position.xy,max(position.z,base)+.006+film);
    sheetPoint=q;
    sheet=vec4(edge,fade,back,power);
    float highMark=mix(range-shore.z,(climb+tide-position.z)*3.7,.46);
    travel=vec4(shore.z,position.z-base,highMark,shore.w-shore.z);
    // Transport bubbles on a smoother flow than the local run-up distance.
    // Changes in slope between adjacent transects must not stretch the texture.
    float advance=(1.08+1.9*beat)*(t*(2.-t)-.88*back);
    uvFoam=q.xy-dir*advance+vec2(-.06,.087)*tm;
    gl_Position=projectionMatrix*viewMatrix*vec4(q,1.);
  }`;

export const washFragment=`
  uniform sampler2D foamTexture,swimmerFoam,skyMap;
  uniform float under,storm;
  uniform vec3 sunDir;
  uniform vec2 beachCenter;
  varying vec4 sheet,travel;
  varying vec2 uvFoam;
  varying vec3 sheetPoint;
  void main(){
    float fade=sheet.y*smoothstep(.0,.62,travel.x)*smoothstep(.0,.24,travel.w);
    if(fade<.002||travel.z<-.38)discard;
    // Broad, slowly evolving patches split the sheet into fingers. The fine
    // foam is sampled in two directions to avoid a mirrored lattice.
    vec2 broad=mat2(.102,.074,-.074,.102)*uvFoam;
    vec2 grain=texture2D(foamTexture,broad,3.).rb;
    float coverage=texture2D(swimmerFoam,broad+.33*grain,3.).r;
    // Stretch the receding foam into drainage streaks across the beach.
    vec2 uv=uvFoam+.18*grain;
    vec2 inward=normalize(beachCenter-sheetPoint.xy);
    uv-=inward*travel.x*.47*sheet.z;
    uv+=vec2(-inward.y,inward.x)*.25*sheet.z*(coverage-.3);
    float cells=texture2D(swimmerFoam,mat2(.36,-.23,.23,.36)*uv).r;
    float lace=texture2D(swimmerFoam,mat2(.57,.96,-.96,.57)*uv+.23*sheet.z).r;
    float bubbles=.61*cells+.39*lace;
    float d=sheet.x+.63*(coverage-.3)+.19*(cells-.38);
    float width=.10+.31*coverage+.21*sheet.w;
    float cap=1.-smoothstep(.02,width,abs(d-.09));
    float rim=1.-smoothstep(.012,.085,abs(d-.045));
    float white=smoothstep(.24,.61,bubbles+.20*cap+.26*rim+.34*(coverage-.33)-.14*sheet.z-.05*min(d,2.));
    float wet=smoothstep(-.05,.04,d);
    float sand=smoothstep(-.27,.09,travel.y);
    // A thin dark film remains on the newly exposed strip as the edge retreats.
    float damp=sheet.z*sand*smoothstep(-.09,.21,travel.z+.32*(coverage-.3));
    float film=mix(.26*damp,mix(.03,.34,sand),wet);
    float froth=wet*white*(.48+.51*cap)*(.68+.32*sheet.w)*(1.-.63*sheet.z);
    float day=smoothstep(-.12,.22,sunDir.z)*(1.-.48*storm);
    vec3 water=mix(vec3(.061,.19,.20),vec3(.16,.245,.26),sand);
    // The exposed film catches a narrow strip of the live sky and sun.
    vec3 eye=normalize(cameraPosition-sheetPoint);
    vec3 n=normalize(vec3(.10*inward+.05*(grain-.5),1.));
    vec3 r=reflect(-eye,n);
    float gloss=pow(1.-clamp(dot(eye,n),0.,1.),4.)*sand;
    vec2 skyUV=vec2(.5+atan(r.y,r.x)/6.2831853,(asin(clamp(r.z,0.,1.))+.09)/1.66079633);
    water=mix(water,textureLod(skyMap,skyUV,3.).rgb,.64*gloss);
    water+=vec3(2.,1.7,1.28)*pow(max(0.,dot(r,sunDir)),230.)*sand;
    float cover=film*(1.-froth)+froth;
    vec3 color=mix(water,vec3(.93,.96,.97)*(.76+.43*bubbles),froth/max(.001,cover));
    gl_FragColor=vec4(color*(.09+.91*day),fade*(1.-under)*cover);
    #include <tonemapping_fragment>
    #include <colorspace_fragment>
  }`;
