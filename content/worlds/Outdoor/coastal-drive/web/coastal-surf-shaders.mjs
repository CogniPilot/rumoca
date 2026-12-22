import {shoreCycleGLSL} from './shore-cycle.mjs';

export const skyColorGLSL = `
vec3 coastalSky(vec3 d) {
  const vec3 sun = vec3(.789, .294, .531);
  float up = smoothstep(-.045, .65, d.y);
  float along = max(0., dot(d, sun));
  vec3 horizon = mix(vec3(.38,.36,.54), vec3(.95,.52,.30), pow(along, 6.));
  vec3 sky = mix(horizon, vec3(.078,.16,.36), up);
  return sky + vec3(1.,.66,.36) * (.19 * pow(along, 55.) + 4. * pow(along, 4500.));
}`;

export const coastGLSL = `
uniform sampler2D shoreline;
uniform vec2 shoreRange;
uniform float beachSlope;
uniform float tide;
float coastEast(float north) {
  int last = textureSize(shoreline,0).x-1;
  float u = clamp((north-shoreRange.x)/shoreRange.y,0.,float(last));
  int i = min(int(u),last-1);
  return mix(texelFetch(shoreline,ivec2(i,0),0).r,
    texelFetch(shoreline,ivec2(i+1,0),0).r,u-float(i));
}
float shoreWaterline(float north) {
  return coastEast(north) - tide / beachSlope;
}
float beachDepth(vec2 p) {
  return (p.x - shoreWaterline(p.y)) * beachSlope;
}`;

const cycle = coastGLSL + `
uniform float tm;
const vec4 swell = vec4(.74, 0., -.32, .027);
const float bearing = 3.141593;
const vec2 swellCenter = vec2(0.);
` + shoreCycleGLSL.replace('float phase=swell.y+', 'float phase=-tm*.91+') + `
const float span = 8.8;
vec2 pointAt(float north, float offshore) {
  return vec2(shoreWaterline(north) + offshore, north);
}
vec4 coastalPacket(float north) {
  // Work in shoreline coordinates so the fronts bend with the beach.
  return shorePacket(vec2(span, north), vec2(-1.,0.));
}
float displacement(vec2 p) {
  float d = p.x - shoreWaterline(p.y);
  float phase = d * .32 - .027 * p.y + .91 * tm;
  float crest = sin(phase + .34*sin(p.y*.058));
  float size = mix(.10,.27,smoothstep(0.,28.,d));
  float chop = .043*sin(p.x*.98 + p.y*.27 + tm*1.6);
  return (size*crest + chop) * smoothstep(-1.,4.,d);
}
vec3 worldPoint(vec2 p, float up) { return vec3(p.x, up, -p.y); }
`;

const grain = `
float hash21(vec2 p) {
  vec3 q = fract(p.xyx * .1031);
  q += dot(q,q.yzx+33.33);
  return fract((q.x+q.y)*q.z);
}
float waterNoise(vec2 p) {
  vec2 i = floor(p), f = fract(p);
  f = f*f*(3.-2.*f);
  return mix(mix(hash21(i),hash21(i+vec2(1.,0.)),f.x),
    mix(hash21(i+vec2(0.,1.)),hash21(i+1.),f.x),f.y);
}
float foam(vec2 p) {
  return .50*waterNoise(p*.66) + .32*waterNoise(p*2.9) + .18*waterNoise(p*7.3);
}
vec3 haze(vec3 c, float range) {
  return mix(c,vec3(.51,.44,.51),1.-exp(-range*.0015));
}
`;

export const waterVertex = cycle + `
uniform vec2 northRange;
uniform vec2 crossRange;
varying vec3 surface;
varying vec2 coastPoint;
void main() {
  float north = mix(northRange.x,northRange.y,position.x);
  float offshore = mix(crossRange.x,crossRange.y,position.y);
  coastPoint = pointAt(north,offshore);
  surface = worldPoint(coastPoint, tide+displacement(coastPoint));
  gl_Position = projectionMatrix * viewMatrix * vec4(surface,1.);
}`;

export const waterFragment = cycle + skyColorGLSL + grain + `
varying vec3 surface;
varying vec2 coastPoint;
void main() {
  float depth = beachDepth(coastPoint);
  if (depth < -.06) discard;
  float range = distance(cameraPosition,surface);
  vec3 eye = normalize(cameraPosition-surface);
  float e = .17;
  float x = displacement(coastPoint+vec2(e,0.))-displacement(coastPoint-vec2(e,0.));
  float n = displacement(coastPoint+vec2(0.,e))-displacement(coastPoint-vec2(0.,e));
  float ripples = (1.-smoothstep(24.,130.,range)) * smoothstep(.07,.35,depth);
  vec3 normal = normalize(vec3(-x/(2.*e)+ripples*.066*sin(coastPoint.y*6.7+coastPoint.x*4.3+tm*3.),
    1.,n/(2.*e)+ripples*.047*cos(coastPoint.y*9.3-coastPoint.x*5.1+tm*2.)));
  vec3 ray = reflect(-eye,normal);
  float fresnel = .028 + .76*pow(1.-max(0.,dot(normal,eye)),4.2);
  float bed = exp(-.84*max(0.,depth));
  vec3 water = mix(vec3(.025,.18,.235),vec3(.24,.43,.33),bed);
  water = mix(water,coastalSky(ray),fresnel);

  vec4 packet = coastalPacket(coastPoint.y);
  float front = span-shoreRun(packet.x,span);
  float d = coastPoint.x-shoreWaterline(coastPoint.y)-front;
  float age = smoothstep(-.5,.3,packet.x)*(1.-smoothstep(1.2,2.4,packet.x));
  float lace = foam(coastPoint+vec2(tm*.30,0.));
  float fringe = age * (1.-smoothstep(.06,1.22,abs(d+.31*lace))) * smoothstep(.28,.74,lace);
  water = mix(water,vec3(.76,.86,.86),.91*fringe);
  gl_FragColor = vec4(haze(water,range),1.);
  #include <tonemapping_fragment>
  #include <colorspace_fragment>
}`;

export const surfVertex = cycle + `
uniform vec2 northRange;
uniform sampler2D breakerMotion;
varying vec3 surface, sectionNormal;
varying vec2 flow;
varying vec3 foamState;
void main() {
  float north = mix(northRange.x,northRange.y,position.x);
  vec4 packet = coastalPacket(north);
  float age = packet.x;
  float frame = clamp((age+1.20)*.375,0.,1.);
  frame += .062*(smoothstep(.12,.29,frame)-2.*smoothstep(.29,.62,frame)+smoothstep(.62,.88,frame));
  float front = span-shoreRun(age,span);
  float strength = mix(.60,1.,packet.y);
  float weight = smoothstep(.02,.20,frame)*(1.-smoothstep(.69,.87,frame));
  float u = position.y;
  float sheet = position.z;
  if(sheet > .5) {
    float elapsed = mod(age,6.2831853);
    float boreTime = boreDuration(span);
    float run = clamp((elapsed-boreTime)/1.54,0.,1.);
    float back = smoothstep(boreTime+1.35,6.12,elapsed);
    float runup = mix(2.4,5.4,strength);
    front = span-shoreRun(min(elapsed,boreTime),span)-runup*run*(2.-run)+(span+runup)*back;
    float offshore = mix(span+4.,-6.,u);
    vec2 p = pointAt(north,offshore);
    float edge = offshore-front;
    float film = .008+.035*(1.-smoothstep(.02,.64,abs(edge)))*(1.-back);
    surface = worldPoint(p,max(tide+displacement(p),tide-beachDepth(p))+.024+film);
    sectionNormal = vec3(0.,1.,0.);
    flow = p+vec2(.74*front,-.06*tm);
    foamState = vec3(edge,smoothstep(.45,.9,elapsed)*(1.-smoothstep(5.48,6.26,elapsed)),back);
  } else {
    vec2 texel = 1./vec2(textureSize(breakerMotion,0));
    vec4 pose = texture2D(breakerMotion,mix(.5*texel,1.-.5*texel,vec2(u,frame)));
    float scale = breakerSize(packet)*1.50;
    vec2 launch = pointAt(north,front);
    vec2 p = pointAt(north,front-pose.x*scale);
    float seam = smoothstep(.06,.28,u)*(1.-smoothstep(.77,.97,u));
    float lip = pose.y*scale*weight*strength;
    float bed = tide-beachDepth(p);
    float base = mix(displacement(p),displacement(launch),seam);
    surface = worldPoint(p,max(bed-.16,tide+base+lip-.105*(1.-seam)));
    sectionNormal = normalize(vec3(pose.w,max(.14,pose.z),.19*packet.z));
    flow = vec2(north+packet.z*.22,u*4.6-age*.64);
    foamState = vec3(u,weight,smoothstep(.32,.51,frame));
  }
  gl_Position = projectionMatrix * viewMatrix * vec4(surface,1.);
}`;

export const surfFragment = grain + skyColorGLSL + `
varying vec3 surface, sectionNormal;
varying vec2 flow;
varying vec3 foamState;
uniform bool swash;
void main() {
  float range = distance(cameraPosition,surface);
  float bubbles = foam(flow);
  float dusk = .63 + .37*clamp(dot(sectionNormal,vec3(.70,.71,.0)),0.,1.);
  float alpha;
  vec3 color;
  if(swash) {
    float edge = foamState.x+.85*(bubbles-.51);
    float cover = smoothstep(-.20,.14,edge);
    float lace = 1.-smoothstep(.12,1.7,abs(edge));
    float froth = lace*smoothstep(.28,.66,bubbles+.30*lace);
    alpha = cover*foamState.y*(.15+.77*froth)*(1.-.46*foamState.z);
    color = mix(vec3(.19,.28,.27),vec3(.78,.89,.89),froth);
  } else {
    float u = foamState.x;
    float rim = smoothstep(.26,.46,u)*(1.-smoothstep(.52,.79,u));
    float white = smoothstep(.26,.68,bubbles+.40*rim+.14*foamState.z);
    vec3 eye = normalize(cameraPosition-surface);
    vec3 normal = faceforward(sectionNormal,-eye,sectionNormal);
    vec3 reflected = coastalSky(reflect(-eye,normal));
    vec3 green = mix(vec3(.035,.28,.27),reflected,.22);
    color = mix(green,vec3(.66,.84,.83)*dusk,white*rim);
    alpha = smoothstep(.08,.29,u)*(1.-smoothstep(.76,.98,u))
      * smoothstep(.10,.36,foamState.y) * (1.-smoothstep(115.,188.,range));
  }
  if (alpha < .012) discard;
  gl_FragColor = vec4(haze(color,range),alpha);
  #include <tonemapping_fragment>
  #include <colorspace_fragment>
}`;

export const sprayVertex = cycle + `
varying float alpha;
void main() {
  float north = position.x;
  vec4 packet = coastalPacket(north);
  float age = packet.x;
  float life = fract(position.y + age*.85);
  float flight = life*(1.95-2.*life);
  float d = span-shoreRun(age,span)-life*(1.2+1.4*position.z);
  vec2 at = pointAt(north+position.z*.45,d);
  vec3 p = worldPoint(at,tide+displacement(at)+.28+flight);
  float range = distance(cameraPosition,p);
  alpha = smoothstep(.17,.40,age)*(1.-smoothstep(.78,1.2,age))*
    smoothstep(0.,.17,life)*(1.-smoothstep(.56,.90,life))*
    (1.-smoothstep(32.,80.,range));
  gl_Position = projectionMatrix*viewMatrix*vec4(p,1.);
  gl_PointSize = clamp(49./gl_Position.w,1.,6.);
}`;

export const sprayFragment = `
varying float alpha;
void main() {
  float drop = 1.-smoothstep(.12,.50,length(gl_PointCoord-.5));
  gl_FragColor = vec4(.87,.92,.92,.49*alpha*drop);
  #include <tonemapping_fragment>
  #include <colorspace_fragment>
}`;
