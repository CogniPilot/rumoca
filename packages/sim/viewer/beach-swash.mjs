// A single wave packet drives both the overturning lip and its trailing sheet.
export const packetGLSL=`
  vec4 shorePacket(vec2 p,vec2 inward){
    float phase=swell.y+dot(p-swellCenter,swell.zw);
    float lobe=sin(dot(p,vec2(.57,.43))+.43*tm);
    float shoal=sin(dot(p,vec2(1.06,-.68))-.27*tm+.64*lobe);
    float ragged=sin(dot(p,vec2(2.53,1.87))+.61*tm+shoal);
    // Longer sets change which part of a breaker runs farthest up the sand.
    float group=sin(dot(p,vec2(.19,-.26))+.34*tm+.68*lobe);
    float strength=smoothstep(-.72,.67,.48*group+.34*lobe+.51*shoal+.19*ragged);
    float progress=atan(cos(phase),sin(phase))+.16*lobe+.095*shoal+.024*ragged;
    vec2 dir=swell.zw/max(.001,length(swell.zw));
    return vec4(progress,strength,ragged,smoothstep(-.42,.78,dot(dir,inward)));
  }`;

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

export const washVertex=packetGLSL+`
  attribute vec4 shore;
  uniform vec2 beachCenter;
  varying vec4 sheet,travel;
  varying vec2 uvFoam;
  void main(){
    vec2 p=shore.xy,dir=normalize(beachCenter-p);
    vec4 packet=shorePacket(p,dir);
    // Unwrap through the trough. The foam from the previous wave is
    // already gone when the rising face of the next one appears.
    float age=mod(packet.x+1.35,6.2831853)-1.35;
    float beat=smoothstep(.015,.44,swell.x);
    float power=(.63+.37*packet.w)*(.55+.45*packet.y);
    float climb=(.25+.60*beat)*power;
    float depth=clamp(2.5*swell.x,.19,3.);
    float range=shore.w*(depth+climb)/(depth+.93);
    // Shoreward motion slows under gravity, then reverses into backwash.
    float t=clamp((age-.12)/2.23,0.,1.);
    float back=smoothstep(2.35,4.65,age);
    float front=range*(t*(2.-t)-.92*back);
    float edge=mix(front-shore.z,(climb-(1.-front/range)*(depth+climb)+tide-position.z)*3.7,.46);
    float fade=smoothstep(.23,.66,age)*(1.-smoothstep(3.36,4.78,age));
    float base=heightAt(position.xy)+shortWaveHeight(position.xy);
    float lip=1.-smoothstep(0.,.47,abs(edge-.16));
    float film=.018+fade*(.027+.073*lip*(1.-back));
    vec3 q=vec3(position.xy,max(position.z,base)+film);
    sheet=vec4(edge,fade,back,power);
    float highMark=mix(range-shore.z,(climb+tide-position.z)*3.7,.46);
    travel=vec4(shore.z,position.z-base,highMark,shore.w-shore.z);
    // Transport bubbles on a smoother flow than the local run-up distance.
    // Changes in slope between adjacent transects must not stretch the texture.
    float advance=(.82+1.65*beat)*(t*(2.-t)-.74*back);
    uvFoam=q.xy-dir*advance+vec2(-.06,.087)*tm;
    gl_Position=projectionMatrix*viewMatrix*vec4(q,1.);
  }`;

export const washFragment=`
  uniform sampler2D foamTexture,swimmerFoam;
  uniform float under,storm;
  uniform vec3 sunDir;
  varying vec4 sheet,travel;
  varying vec2 uvFoam;
  void main(){
    float fade=sheet.y*smoothstep(.0,.62,travel.x)*smoothstep(.0,.24,travel.w);
    if(fade<.002||travel.z<-.38)discard;
    // Broad, slowly evolving patches split the sheet into fingers. The fine
    // foam is sampled in two directions to avoid a mirrored lattice.
    vec2 broad=mat2(.102,.074,-.074,.102)*uvFoam;
    vec2 grain=texture2D(foamTexture,broad,3.).rb;
    float coverage=texture2D(swimmerFoam,broad+.33*grain,3.).r;
    vec2 uv=uvFoam+.13*grain;
    float cells=texture2D(swimmerFoam,mat2(.36,-.23,.23,.36)*uv).r;
    float lace=texture2D(swimmerFoam,mat2(.57,.96,-.96,.57)*uv+.23*sheet.z).r;
    float bubbles=.61*cells+.39*lace;
    float d=sheet.x+.63*(coverage-.3)+.19*(cells-.38);
    float width=.14+.25*coverage+.17*sheet.w;
    float cap=1.-smoothstep(.02,width,abs(d-.09));
    float white=smoothstep(.24,.61,bubbles+.17*cap+.31*(coverage-.33)-.11*sheet.z-.05*min(d,2.));
    float wet=smoothstep(-.05,.04,d);
    float sand=smoothstep(-.27,.09,travel.y);
    // A thin dark film remains on the newly exposed strip as the edge retreats.
    float damp=sheet.z*sand*smoothstep(-.09,.21,travel.z+.32*(coverage-.3));
    float film=mix(.17*damp,mix(.02,.32,sand),wet);
    float froth=wet*white*(.39+.56*cap)*(.58+.42*sheet.w)*(1.-.44*sheet.z);
    float day=smoothstep(-.12,.22,sunDir.z)*(1.-.48*storm);
    vec3 water=mix(vec3(.061,.19,.20),vec3(.16,.245,.26),sand);
    float cover=film*(1.-froth)+froth;
    vec3 color=mix(water,vec3(.93,.96,.97)*(.76+.43*bubbles),froth/max(.001,cover));
    gl_FragColor=vec4(color*(.09+.91*day),fade*(1.-under)*cover);
    #include <tonemapping_fragment>
    #include <colorspace_fragment>
  }`;
