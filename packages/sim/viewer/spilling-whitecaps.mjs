// Follow the active (red) channel of the wind sea atlas at its crest speed.
// Residual bubbles and hull wakes in green must never spawn another wave.
const vertex=`
  uniform sampler2D whitecapMap,breakerMotion,islandBedMap;
  uniform vec4 islandBedBounds,foamTravel;
  uniform vec3 whitecapBounds;
  uniform vec2 lattice;
  varying vec3 point,sectionNormal;
  varying vec4 surf;
  varying vec2 flow;
  float breakingAt(vec2 p){
    return texture2D(whitecapMap,foamPatchUV(p-whitecapBounds.xy)).r;
  }
  void main(){
    gl_Position=vec4(2.,2.,2.,1.);
    surf=vec4(0.);
    flow=vec2(0.);
    point=vec3(0.);
    sectionNormal=vec3(0.,0.,1.);
    vec2 wind=vec2(cos(bearing),sin(bearing));
    mat2 axes=mat2(wind,vec2(-wind.y,wind.x));
    vec2 drift=foamTravel.zw;
    // Adjacent strips share their two end sections. Each cross-section
    // follows a ridge of the wind sea instead of a separate moving patch.
    vec2 spacing=vec2(1.8,2.56);
    float id=float(gl_InstanceID);
    vec2 offset=vec2(mod(id,lattice.x),floor(id/lattice.x))-.5*(lattice-1.);
    vec2 cell=floor(((cameraPosition.xy-drift)*axes)/spacing)+offset;
    vec2 center=drift+axes*((cell+.5)*spacing);
    float radius=.48*lattice.x*spacing.x;
    if(distance(cameraPosition,vec3(center,tide))>radius+2.||whitecapBounds.z<=0.)return;
    float u=position.x,v=position.y;
    #ifdef DROPS
    gl_PointSize=1.;
    float phase=tm*2.6+position.x+dot(mod(cell,37.),vec2(.71,.43));
    float age=fract(phase);
    v=fract(v+.38197*floor(phase));
    u=.405+.087*position.z;
    #endif
    float along=(cell.y+v)*spacing.y;
    vec2 p=center+axes[1]*((v-.5)*spacing.y);
    float fade=1.-smoothstep(.58,1.,distance(cameraPosition,vec3(p,tide))/radius);
    // Five taps find the line of maximum breaking. Taper at the midpoint
    // between strips to keep neighboring folds from doubling the same lip.
    float a=breakingAt(p-.80*wind),b=breakingAt(p-.40*wind),c=breakingAt(p);
    float d=breakingAt(p+.40*wind),e=breakingAt(p+.80*wind);
    float source=max(c,max(max(a,b),max(d,e)));
    float shift=.40*(2.*(e-a)+d-b)/max(.001,a+b+c+d+e);
    p+=wind*shift;
    vec4 sea=texture2D(whitecapMap,foamPatchUV(p-whitecapBounds.xy));
    float slope=dot(sea.ba-vec2(128./255.),wind);
    vec2 bedUV=(p-islandBedBounds.xy)/islandBedBounds.zw;
    float depth=tide+13.7-18.*texture2D(islandBedMap,bedUV).r;
    float power=smoothstep(.012,.174,source)*smoothstep(.6,2.4,depth);
    power*=smoothstep(2.65,4.3,distance(p,boat.xy))*(1.-smoothstep(.45,.83,abs(shift)));
    // A steepening front folds over as the fast foam overtakes its peak.
    // The spent lip falls back onto its slower bubble trail.
    float spent=smoothstep(.04,.24,sea.g)*(1.-smoothstep(.04,.32,sea.r));
    float frame=clamp(.31+.15*smoothstep(.035,.35,source)-.58*slope+.27*spent,.12,.88);
    float weight=fade*power;
    vec2 texel=1./vec2(textureSize(breakerMotion,0));
    vec4 pose=texture2D(breakerMotion,mix(.5*texel,1.-.5*texel,vec2(u,frame)));
    float breeze=smoothstep(4.,13.,referenceWind);
    float size=mix(.071,.18,breeze)*weight;
    float ripple=sin(8.*along+3.*tm+2.*sin(3.2*along-1.4*tm));
    float breakup=sin(4.5*along+1.3*tm+2.3*ripple);
    size*=1.+.14*breakup;
    vec2 q=p+wind*size*(pose.x-.24+.095*ripple);
    float rise=size*pose.y*(1.+.16*ripple);
    #ifdef DROPS
    // Short ballistic flights off the downwind shoulder of a breaking crest.
    float timeOfFlight=age*.32;
    float speed=(.79+1.55*position.z*position.z)*(.35+.65*breeze);
    q+=wind*timeOfFlight*(.25+.9*position.z);
    rise+=timeOfFlight*(speed-4.905*timeOfFlight);
    weight*=smoothstep(.05,.22,source)*breeze*smoothstep(.19,.40,frame)
      *(1.-smoothstep(.60,.83,frame))*smoothstep(0.,.09,age)*(1.-smoothstep(.45,.99,age));
    if(weight<.02)return;
    #else
    // A wind-driven lip spills down the face before the beach profile
    // would form a hollow. Carry the underside forward into the surface.
    float drape=smoothstep(.47,.76,u);
    rise*=1.-.90*drape;
    q+=wind*size*.72*drape;
    #endif
    point=vec3(q,heightAt(q)+shortWaveHeight(q)+rise+.003);
    sectionNormal=vec3(-wind*pose.w,pose.z);
    surf=vec4(u,frame,pose.y,weight);
    flow=vec2(along*.86+.13*cell.x,u*1.6-.58*frame-.19*tm);
    gl_Position=projectionMatrix*viewMatrix*vec4(point,1.);
    #ifdef DROPS
    // Dense, slower spray stays in the aerated lip. The highest drops
    // thin out into smaller flecks downwind.
    gl_PointSize=clamp(mix(69.,11.,position.z)/max(.4,gl_Position.w),1.,14.);
    #endif
  }`;

export function spillingWhitecaps(T,ocean,uniforms,fragment,grid,drops){
  const lattice=new T.Vector2();
  function batch(geometry,spray){
    const material=new T.ShaderMaterial({uniforms:{...uniforms,lattice:{value:lattice}},
      vertexShader:ocean.heightShader+ocean.foamPatchGLSL+vertex,fragmentShader:fragment,
      defines:spray?{DROPS:1}:{WIND_SEA:1},
      side:T.DoubleSide,transparent:true,depthWrite:false,forceSinglePass:true});
    const mesh=spray?new T.Points(geometry,material):new T.Mesh(geometry,material);
    mesh.name=spray?'Whitecap spray':'Spilling whitecaps';
    mesh.frustumCulled=false;
    mesh.visible=false;
    ocean.water.add(mesh);
    return mesh;
  }
  const mesh=batch(grid,false),spray=batch(drops,true);
  spray.renderOrder=1;
  function update(eye,detail,sprayEnabled){
    mesh.visible=detail>=2&&uniforms.referenceWind.value>3.4&&Math.abs(eye.z-uniforms.tide.value)<16;
    spray.visible=mesh.visible&&sprayEnabled&&detail===3&&uniforms.referenceWind.value>6;
    if(!mesh.visible)return;
    if(detail===3)lattice.set(17,11);else lattice.set(13,9);
    grid.instanceCount=drops.instanceCount=lattice.x*lattice.y;
  }
  function dispose(){
    for(const item of [mesh,spray]){
      item.removeFromParent();item.material.dispose();item.geometry.dispose();
    }
  }
  return {update,dispose};
}
