import {oceanSurface} from '../../ocean-surface.mjs';
import {cloudLookup} from './airfield-clouds.mjs';
import * as T from '../../vendor/three.module.mjs';

function river(uniforms) {
  return new T.ShaderMaterial({
    uniforms,side:T.DoubleSide,
    vertexShader:`
      #include <common>
      #include <logdepthbuf_pars_vertex>
      varying vec3 p;
      void main(){
        p=(modelMatrix*vec4(position,1.)).xyz;
        gl_Position=projectionMatrix*viewMatrix*vec4(p,1.);
        #include <logdepthbuf_vertex>
      }`,
    fragmentShader:`
      #include <common>
      #include <logdepthbuf_pars_fragment>
      ${oceanSurface.skyLookupGLSL}
      ${oceanSurface.skyNoiseGLSL}
      ${cloudLookup}
      uniform vec3 mist;
      varying vec3 p;
      void main(){
        #include <logdepthbuf_fragment>
        vec3 incident=normalize(p-cameraPosition);
        float dist=distance(p,cameraPosition);
        vec2 q=p.xz*vec2(.51,1.7);
        // Integrate away ripples narrower than the pixel footprint at grazing angles.
        float pixel=max(length(dFdx(q)),length(dFdy(q)));
        float detail=(1.-smoothstep(.15,1.1,pixel))*(1.-smoothstep(60.,450.,dist));
        vec2 chop=(vec2(noise2(q+tm*.42),noise2(q*2.2-tm*.77))-.5)*detail;
        vec2 swell=p.xz*.027;
        chop+=(vec2(noise2(swell+tm*.08),noise2(swell.yx-tm*.11))-.5)*.13*(1.-smoothstep(350.,1700.,dist));
        vec3 n=normalize(vec3(chop.x*.09,1.,chop.y*.15));
        vec3 r=reflect(incident,n);
        vec3 d=normalize(vec3(r.x,-r.z,abs(r.y)));
        vec4 vapor=banks(d);
        vec3 sky=vapor.rgb+(1.-vapor.a)*sampleSky(d).rgb;
        float fade=smoothstep(-.09,.3,sunDir.z);
        vec3 water=vec3(.021,.052,.064)*(.03+fade);
        float fresnel=.115+.85*pow(max(0.,1.-abs(dot(incident,n))),4.);
        vec3 c=mix(water,sky,fresnel)+fade*vec3(1.,.87,.69)*pow(max(dot(d,sunDir),0.),mix(210.,900.,detail))*(.42+1.38*detail)*(1.-vapor.a);
        gl_FragColor=vec4(mix(c,mist,smoothstep(1200.,12500.,dist)),1.);
        #include <tonemapping_fragment>
        #include <colorspace_fragment>
      }`,
  });
}

// Keep aggregate and tar repairs in metre coordinates across terrain cells.
const pavement=`
  vec2 p=surfacePos.xz;
  float pixel=max(length(dFdx(p)),length(dFdy(p)));
  vec3 grainCell=fract(floor(p.xyx*89.)*vec3(.1031,.1030,.0973));
  grainCell+=dot(grainCell,grainCell.yzx+33.33);
  float grain=fract((grainCell.x+grainCell.y)*grainCell.z)-.5;
  float wear=cloud(p*.12)-.5;
  vec2 bend=vec2(noise2(.84*p),noise2(.73*p+23.))-.5;
  float aggregate=noise2(p*33.)-.5;
  // Sparse, branching repairs. Integrate seal width over the pixel.
  vec2 q=p+.24*bend+.043*(noise2(p*4.7)-.5);
  float fracture=noise2(q*.31)-.48;
  float fork=noise2(q*.81+17.)-.50;
  float width=.0018+.003*noise2(p*2.7);
  float aa=max(.0005,fwidth(fracture)*.55);
  float seam=1.-smoothstep(max(0.,width-aa),width+aa,abs(fracture));
  float branch=(1.-smoothstep(.001,.006+fwidth(fork),abs(fork)))*(1.-smoothstep(.0,.10,abs(fracture)));
  float split=max(seam,.64*branch)*min(1.,width/aa)*smoothstep(.36,.62,noise2(p*.12+9.));
  float speckle=grain*.50+aggregate*.28;
  diffuseColor.rgb*=.81+wear*.28+speckle*(1.-smoothstep(.014,.085,pixel))-.48*split;
`;
const grass=`
  vec2 p=surfacePos.xz;
  float dry=cloud(p*.25)-.5;
  float pixel=max(length(dFdx(p)),length(dFdy(p)));
  float textureDetail=(noise2(p*5.2)-.5)*(1.-smoothstep(.04,.2,pixel));
  dry*=1.-smoothstep(.8,4.,pixel);
  diffuseColor.rgb*=mix(vec3(.58,.69,.57),vec3(.92,.98,.95),smoothstep(180.,1400.,length(vViewPosition)));
  diffuseColor.rgb*=1.+dry*.47+textureDetail*.24;
`;
const crown=`
  vec2 p=surfacePos.xz+surfacePos.y*vec2(.72,.49);
  float leaves=cloud(p*1.8);
  float patchValue=noise2(p*.087);
  diffuseColor.rgb*=.43+leaves*1.22;
  diffuseColor.rgb*=mix(vec3(.71,.85,.96),vec3(1.42,1.12,.82),patchValue);
  if(leaves<.24 && abs(dot(normalize(vViewPosition),normal))<.49)discard;
`;

export function airfieldGround(scene,uniforms,signal,shadow){
  const water=river(uniforms);
  signal.addEventListener('abort',()=>water.dispose(),{once:true});
  const treated=new WeakSet();
  function apply(root) {
    root.traverse(mesh=>{
      if(mesh.isLight || (mesh.isMesh && /terrain|asphalt|paint|water|wall|roof|hangar/i.test(mesh.name)))mesh.layers.enable(9);
      if(!mesh.isMesh)return;
      const material=mesh.material;
      if(/canopy|tree-|roof-|wall-|trunk-|glass-/i.test(mesh.name+' '+material.name))mesh.userData.sceneryDetail=true;
      const ground=/terrain|asphalt|paint/i.test(mesh.name);
      if(mesh.name==='Lafayette_water'){
        // Retain the exported PBR material for geometry-based renderers.
        material.side=water.side;
        material.customProgramCacheKey=()=>'airfield-river';
        material.onBeforeCompile=shader=>{
          Object.assign(shader.uniforms,water.uniforms);
          shader.vertexShader=water.vertexShader;
          shader.fragmentShader=water.fragmentShader;
        };
        mesh.renderOrder=1;
        return;
      }
      if(treated.has(material))return;
      const asphalt=/asphalt/i.test(material.name);
      const field=/terrain/i.test(mesh.name);
      if(!ground && !/broadleaf|^tree-/i.test(material.name))return;
      treated.add(material);
      material.customProgramCacheKey=()=>asphalt?'runway':field?'field':ground?'airfield':'broadleaf';
      material.onBeforeCompile=shader=>{
        shader.vertexShader='varying vec3 surfacePos;\n'+shader.vertexShader.replace('#include <project_vertex>',`
          #include <project_vertex>
          surfacePos=(modelMatrix*vec4(transformed,1.)).xyz;
        `);
        shader.fragmentShader='varying vec3 surfacePos;\n'+oceanSurface.skyNoiseGLSL+
          shader.fragmentShader.replace('#include <normal_fragment_maps>',
            '#include <normal_fragment_maps>\n'+(asphalt?pavement:field?grass:ground?'':crown));
        if(ground)shadow?.bind(shader);
      };
      material.needsUpdate=true;
    });
  }
  apply(scene);
  return apply;
}
