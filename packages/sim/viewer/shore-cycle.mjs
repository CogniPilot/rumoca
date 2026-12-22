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

export const shoreCycleGLSL=packetGLSL+`
  // The normal spans the measured distance between breaking and still
  // water. Convert shallow-water celerity sqrt(g*h) to swell phase units.
  float boreDuration(float span){
    float depth=clamp(2.5*shoreAmplitude(),.19,3.);
    return clamp(span*sqrt(length(swell.zw)/depth),.78,2.26);
  }
  float shoreRun(float phase,float span){
    float t=phase/boreDuration(span);
    return span*t*(1.24-.24*clamp(t,0.,1.));
  }
  float breakerSize(vec4 packet){
    return clamp(.105+.64*shoreAmplitude(),.105,.68)*mix(.35,1.,packet.w)*mix(.48,1.16,packet.y);
  }
`;
