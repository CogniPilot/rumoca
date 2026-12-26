// Shared sky radiance for the dome and the water reflection. World Z is up.
export const skyNoiseGLSL=`float hash(vec2 p){return fract(sin(dot(p,vec2(127.1,311.7)))*43758.54);}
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
 float ambient=mix(.13,1.,max(day,length(moonDir)));
 vec3 c=ambient*mix(horizon,zenith,h);
 float sd=max(dot(d,sunDir),0.),md=max(dot(d,moonDir),0.);
 c+=day*vec3(1.,.82,.62)*(.36*pow(sd,18.)+.86*pow(sd,160.)+2.5*pow(sd,1400.));
 c+=vec3(.72,.81,1.)*smoothstep(.99989,.99996,md)*smoothstep(0.,.025,moonDir.z)
    *(0.65+0.35*noise2(d.xy*430.));
 c+=vec3(.6,.76,.96)*step(.9986,hash(floor(d.xy/(.7+abs(d.z))*650.)))*(1.-day)*smoothstep(.05,.3,d.z);
 vec2 field=d.xy/max(.045,d.z)*1.45+-cloudTravel*.001;
 float clouds=smoothstep(.51-.14*storm,.72-.18*storm,cloud(field))*smoothstep(.025,.22,d.z);
 vec3 vapor=ambient*mix(vec3(.028,.04,.065),mix(vec3(.87,.91,.92),vec3(1.,.71,.48),dusk),day);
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
 return vec4(mix(fair,base*ambient*(.45+.55*day),storm),(1.-clouds*.81)*(1.-storm));
}
`;

export const skyLookupGLSL=`uniform sampler2D skyMap;uniform vec3 sunDir,moonDir;uniform float tm,storm;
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

export function createOceanSky(T, scene, U, {clouds, cloudField, radius=280, yUp=false}) {
 U.vaporField={value:cloudField(T)};
 const skyTarget=new T.WebGLRenderTarget(512,192,{type:T.HalfFloatType});
 skyTarget.texture.wrapS=T.RepeatWrapping;
 skyTarget.texture.generateMipmaps=true;
 skyTarget.texture.minFilter=T.LinearMipmapLinearFilter;
 U.skyMap={value:skyTarget.texture};U.oceanDetail={value:0};
 const skyPass=new T.Scene(),skyEye=new T.OrthographicCamera(-1,1,1,-1,0,1);
 skyPass.add(new T.Mesh(new T.PlaneGeometry(2,2),new T.ShaderMaterial({uniforms:U,depthTest:false,depthWrite:false,
 vertexShader:'varying vec2 p;void main(){p=uv;gl_Position=vec4(position.xy,0.,1.);}',
 fragmentShader:skyGLSL(clouds).replace('vec4 skyRadiance',`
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
   if(key===skyKey && time>=lastSky && time-lastSky<(U.storm.value>.3?.075:.35))return;
   lastSky=time;skyKey=key;
   const target=renderer.getRenderTarget();
   renderer.setRenderTarget(skyTarget);
   try {renderer.render(skyPass,skyEye);}
   finally {renderer.setRenderTarget(target);}
 }
 const dome=new T.Mesh(new T.SphereGeometry(radius,40,24),new T.ShaderMaterial({uniforms:U,side:T.BackSide,depthTest:false,depthWrite:false,
 vertexShader:'varying vec3 dir;void main(){dir=position;gl_Position=projectionMatrix*modelViewMatrix*vec4(position,1.);}',
 fragmentShader:skyLookupGLSL+'varying vec3 dir;void main(){gl_FragColor=vec4(skyColor(normalize(dir)),1.);\n#include <tonemapping_fragment>\n#include <colorspace_fragment>\n}'}));
 if(yUp)dome.rotation.x=-Math.PI/2;
 dome.renderOrder=-1;scene.add(dome);
 return {dome, updateSky,
   resize(width,height){skyTarget.setSize(width,height);lastSky=-Infinity;},
   dispose(){
     dome.removeFromParent();
     skyTarget.dispose();
     for(const mesh of [dome,skyPass.children[0]]){mesh.geometry.dispose();mesh.material.dispose();}
     U.vaporField.value.dispose();
   },
 };
}
