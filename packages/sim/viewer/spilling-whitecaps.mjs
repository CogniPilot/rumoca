// Follow the active (red) channel of the wind sea atlas at its crest speed.
// Residual bubbles and hull wakes in green must never spawn another wave.
const vertex=`
  uniform sampler2D breakerMotion,islandBedMap;
  uniform vec4 islandBedBounds,foamTravel;
  uniform vec2 lattice;
  varying vec3 point,sectionNormal;
  varying vec4 surf;
  varying vec2 flow;
  // Integrate across a short arc of the crest. A maximum of isolated
  // texels creates a plateau with walls wherever a tap leaves the spill.
  float breakingAt(vec2 p,vec2 tangent){
    vec2 uv=foamPatchUV(p-whitecapBounds.xy);
    vec2 metres=foamPatchNearWidth+2.*foamPatchCurvature*abs(uv-.5);
    vec2 stepUV=.44*tangent/metres;
    return .50*textureLod(whitecapMap,uv,1.).r
      +.25*(textureLod(whitecapMap,uv-stepUV,1.).r+textureLod(whitecapMap,uv+stepUV,1.).r);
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
    // Track the centroid in overlapping windows. Weight the ends
    // lightly so an approaching neighbour cannot pull the ridge sideways.
    float a=.28*breakingAt(p-.80*wind,axes[1]),b=.79*breakingAt(p-.40*wind,axes[1]);
    float c=breakingAt(p,axes[1]);
    float d=.79*breakingAt(p+.40*wind,axes[1]),e=.28*breakingAt(p+.80*wind,axes[1]);
    float energy=a+b+c+d+e;
    float source=energy/1.72;
    float shift=.52*(2.*(e-a)+d-b)/(.018+energy);
    p+=wind*shift;
    vec4 sea=texture2D(whitecapMap,foamPatchUV(p-whitecapBounds.xy));
    float slope=dot(sea.ba-vec2(128./255.),wind);
    vec2 bedUV=(p-islandBedBounds.xy)/islandBedBounds.zw;
    float depth=tide+13.7-18.*texture2D(islandBedMap,bedUV).r;
    float power=1.32*source/(.089+source)*smoothstep(.65,2.65,depth);
    power*=smoothstep(2.65,4.3,distance(p,boat.xy))*(1.-smoothstep(.23,.81,abs(shift)));
    // A steepening front folds over as the fast foam overtakes its peak.
    // The spent lip falls back onto its slower bubble trail.
    float spent=smoothstep(.04,.24,sea.g)*(1.-smoothstep(.04,.32,sea.r));
    float frame=clamp(.28+.20*power-.25*slope+.21*spent,.15,.79);
    float weight=fade*power;
    vec2 texel=1./vec2(textureSize(breakerMotion,0));
    vec4 pose=texture2D(breakerMotion,mix(.5*texel,1.-.5*texel,vec2(u,frame)));
    float breeze=smoothstep(4.,13.,referenceWind);
    float size=mix(.055,.184,breeze)*weight;
    float ripple=sin(8.*along+3.*tm+2.*sin(3.2*along-1.4*tm));
    float breakup=sin(4.5*along+1.3*tm+2.3*ripple);
    // The shoulders lose height before they lose width. Carry a
    // shorter spilling tongue along the crest as the stronger part curls.
    float breadth=mix(.085,.19,breeze)*sqrt(weight);
    float pitch=.16*breakup+.12*ripple;
    vec2 q=p+wind*breadth*(pose.x-.24+pitch);
    float rise=size*pose.y*(1.+pitch+.074*sin(17.*along+1.8*ripple-4.*tm));
    #ifdef DROPS
    // Short ballistic flights off the downwind shoulder of a breaking crest.
    float timeOfFlight=age*.32;
    float speed=(.79+1.55*position.z*position.z)*(.35+.65*breeze);
    q+=wind*timeOfFlight*(.25+.9*position.z);
    rise+=timeOfFlight*(speed-4.905*timeOfFlight);
    weight*=smoothstep(.05,.22,source)*breeze*smoothstep(.19,.40,frame)
      *(1.-smoothstep(.60,.83,frame))*smoothstep(0.,.09,age)*(1.-smoothstep(.45,.99,age));
    if(weight<.02)return;
    #endif
    float jet=smoothstep(.18,.38,u)*(1.-smoothstep(.55,.82,u));
    vec2 launch=lipOrigin(q,p+.09*wind,jet*smoothstep(0.,.25,weight),frame);
    float lift=breakerRise(launch);
    point=vec3(q,heightAt(launch)+windSeaHeight(launch)+lift+rise);
    sectionNormal=vec3(-wind*pose.w*size*(1.+pitch),pose.z*breadth);
    surf=vec4(u,frame,pose.y,smoothstep(.02,.86,weight));
    flow=vec2(along*.86+.13*cell.x,u*1.6-.58*frame-.19*tm);
    #ifdef DROPS
    if(pierSpan(point.xy)<=0.&&point.z>=soffit&&point.z<=pierDeckZ)surf.w=0.;
    gl_Position=projectionMatrix*viewMatrix*vec4(point,1.);
    // Dense, slower spray stays in the aerated lip. The highest drops
    // thin out into smaller flecks downwind.
    gl_PointSize=clamp(mix(69.,11.,position.z)/max(.4,gl_Position.w),1.,14.);
    #else
    joinWater(point,lift,u,weight);
    #endif
  }`;

export function spillingWhitecaps(T,ocean,uniforms,makeMaterial,grid,drops){
  const lattice=new T.Vector2();
  function batch(geometry,spray){
    const material=makeMaterial(vertex,spray,{lattice:{value:lattice}});
    const mesh=spray?new T.Points(geometry,material):new T.Mesh(geometry,material);
    mesh.name=spray?'Whitecap spray':'Spilling whitecaps';
    mesh.frustumCulled=false;
    mesh.visible=false;
    ocean.water.add(mesh);
    return mesh;
  }
  const mesh=batch(grid,false),spray=batch(drops,true);
  mesh.renderOrder=ocean.water.renderOrder+1;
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
