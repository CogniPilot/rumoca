import {DoubleSide,ShaderMaterial,UniformsLib,UniformsUtils} from './vendor/three.module.mjs';

const vertexShader=`
  varying vec2 paneUv;
  varying vec3 paneView;
  varying vec3 paneWorld;
  #include <fog_pars_vertex>
  void main() {
    vec4 mvPosition=modelViewMatrix*vec4(position,1.);
    paneUv=uv;
    paneView=mvPosition.xyz;
    paneWorld=(modelMatrix*vec4(position,1.)).xyz;
    gl_Position=projectionMatrix*mvPosition;
    #include <fog_vertex>
  }
`;

const fragmentShader=`
  uniform sampler2D roomMap;
  varying vec2 paneUv;
  varying vec3 paneView;
  varying vec3 paneWorld;
  #include <fog_pars_fragment>
  void main() {
    vec2 du=dFdx(paneUv),dv=dFdy(paneUv);
    vec3 dx=dFdx(paneView),dy=dFdy(paneView);
    float orientation=sign(du.x*dv.y-du.y*dv.x);
    vec3 right=orientation*(dx*dv.y-dy*du.y);
    vec3 up=orientation*(dy*du.x-dx*dv.x);
    float width=max(length(right),1e-7),height=max(length(up),1e-7);
    vec3 u=right/width,v=up/height;
    vec3 look=normalize(paneView);
    vec3 paneNormal=cross(u,v);
    float normal=max(0.025,abs(dot(look,paneNormal/max(length(paneNormal),1e-7))));
    float scale=(width+height)*.5;
    vec2 slope=vec2(dot(look,u)*scale/width,dot(look,v)*scale/height)/normal;
    vec2 entry=clamp(paneUv,0.001,0.999);
    vec2 exitSide=mix(vec2(0.),vec2(1.),step(vec2(0.),slope));
    vec2 travel=abs(exitSide-entry)/max(abs(slope),vec2(1e-6));
    float depth=min(.84,min(travel.x,travel.y));
    vec2 hit=entry+depth*slope;
    // The pack supplies a perspective view down each room. Reproject the hit
    // on the virtual walls, floor, ceiling or back into that view.
    vec2 sampleUv=.5+(hit-.5)/(1.+.85*depth);
    vec3 room=texture2D(roomMap,sampleUv).rgb;
    float determinant=du.x*dv.y-du.y*dv.x;
    vec3 wx=dFdx(paneWorld),wy=dFdy(paneWorld);
    vec3 paneOrigin=paneWorld-orientation*((wx*dv.y-wy*du.y)*entry.x+(wy*du.x-wx*dv.x)*entry.y)
      /max(abs(determinant),1e-12);
    vec3 unit=floor(2.*paneOrigin+vec3(.37,.17,.43));
    float occupancy=fract(sin(dot(unit,vec3(12.9898,78.233,37.719)))*43758.5453);
    float reflection=.04+.52*pow(1.-normal,4.);
    vec3 sky=mix(vec3(.16,.22,.31),vec3(.33,.44,.60),clamp(.45-.65*look.y,0.,1.));
    gl_FragColor=vec4(mix(room*mix(.24,1.,smoothstep(.08,.46,occupancy)),sky,reflection),1.);
    #include <tonemapping_fragment>
    #include <colorspace_fragment>
    #include <fog_fragment>
  }
`;

export function cityInteriors(root){
  const materials=new Map(),roomBuildings=new Set();
  root.traverse(mesh=>{
    if(!mesh.isMesh || !mesh.geometry.attributes.uv || !/^City room \d+$/.test(mesh.material.name))return;
    const source=mesh.material;
    if(!source.map)return;
    if(!materials.has(source)){
      const uniforms=UniformsUtils.clone(UniformsLib.fog);
      uniforms.roomMap={value:source.map};
      materials.set(source,new ShaderMaterial({
        name:source.name,uniforms,vertexShader,fragmentShader,side:DoubleSide,fog:true
      }));
    }
    mesh.material=materials.get(source);
    mesh.castShadow=false;
    roomBuildings.add(mesh.parent);
  });
  root.traverse(mesh=>{
    if(!mesh.isMesh || mesh.material.name!=='City window glass' || !roomBuildings.has(mesh.parent))return;
    const source=mesh.material;
    if(!materials.has(source)){
      materials.set(source,source.clone());
      Object.assign(materials.get(source),{transparent:true,opacity:.14,depthWrite:false});
    }
    mesh.material=materials.get(source);
  });
}
