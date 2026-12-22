export function deckReflection(finish,skyMap){
  finish.customProgramCacheKey=()=>finish.type+(skyMap()?'-cruiser-sky':'-cruiser');
  finish.onBeforeCompile=shader=>{
    const sky=skyMap();
    if(!sky)return;
    shader.uniforms.deckSky=sky;
    shader.fragmentShader='uniform sampler2D deckSky;\n'+shader.fragmentShader.replace('#include <opaque_fragment>',`
      vec3 ray=normalize(vViewPosition);
      vec3 r=inverseTransformDirection(reflect(-ray,normal),viewMatrix);
      float fresnel=pow(1.-clamp(dot(ray,normal),0.,1.),5.);
      vec2 coord=vec2(.5+atan(r.y,r.x)/6.2831853,(asin(clamp(r.z,0.,1.))+.09)/1.66079633);
      vec3 skyLight=textureLod(deckSky,coord,3.).rgb;
      vec3 incident=mix(skyLight*vec3(.08,.24,.34),skyLight,smoothstep(-.14,.11,r.z));
      vec3 steel=mix(incident,vec3(dot(incident,vec3(.2126,.7152,.0722))),.62);
      outgoingLight+=incident*(.028+.28*fresnel)+steel*metalnessFactor*.68;
      #include <opaque_fragment>`);
  };
}

// Each swatch covers a fixed area in the local coordinates of the CAD part.
// Relief is in metres. The neutral tiles keep the hull and seat pigments separate.
const finishes=new Map([
  ['Gelcoat',              ['gelcoat',.64,.00038,.21,0,0xfafaf6]],
  ['Deck liner',           ['gelcoat',.64,.00040,.32,0,0xf2f3ee]],
  ['Cockpit sole',         ['tread',.17,.0013,.81,0,0xd2d6d3]],
  ['Seat upholstery',      ['vinyl',.24,.0016,.56,0,0xead4ae]],
  ['Seat seams',           ['vinyl',.18,.0012,.68,0,0x987250]],
  ['T-top canvas',         ['canvas',.25,.0018,.89,0,0x27394a]],
  ['Helm panel',           ['canvas',.14,.0005,.53,0,0x25333a]],
  ['Stainless steel',      ['steel',.32,.00018,.19,.84,0xc4ced3]],
  ['Propeller and hardware',['steel',.32,.00025,.24,.72,0xb7c3c7]],
  ['Outboard cowling',     ['gelcoat',.52,.00025,.24,.09,0x101c26]],
  ['Lower unit',           ['gelcoat',.52,.00025,.29,.17,0x1e2730]]
]);

function projectFinish(T,geometry,size){
  const {position,normal}=geometry.attributes;
  const uv=new T.BufferAttribute(new Float32Array(2*position.count),2);
  for(let i=0;i<position.count;i++){
    const x=Math.abs(normal.getX(i)),y=Math.abs(normal.getY(i)),z=Math.abs(normal.getZ(i));
    const a=x>y&&x>z?position.getY(i):position.getX(i);
    const b=z>=x&&z>=y?position.getY(i):position.getZ(i);
    uv.setXY(i,a/size,b/size);
  }
  geometry.setAttribute('uv',uv);
}

// Apply once before the loader shares geometry and materials across launch clones.
export async function finishWhaler(T,root,loader=new T.TextureLoader()){
  const tiles=new Map(),materialTiles=new Map();
  root.traverse(part=>{
    if(!part.isMesh)return;
    const m=part.material,finish=finishes.get(m.name);
    if(!finish)return;
    const [name,size,relief,roughness,metalness,color]=finish;
    if(!tiles.has(name)){
      const url=new URL('./assets/marine-'+name+'.webp',import.meta.url);
      tiles.set(name,loader.loadAsync(url.href).then(tile=>{
        tile.wrapS=tile.wrapT=T.RepeatWrapping;
        tile.anisotropy=4;
        return tile;
      },cause=>{throw new Error('Unable to load the Whaler '+name+' finish',{cause});}));
    }
    projectFinish(T,part.geometry,size);
    materialTiles.set(m,tiles.get(name));
    m.bumpScale=relief;
    m.roughness=roughness;
    m.metalness=metalness;
    m.color.set(color);
    part.receiveShadow=true;
    part.castShadow=true;
  });
  await Promise.all(Array.from(materialTiles,async ([material,tile])=>{
    material.map=material.bumpMap=material.roughnessMap=await tile;
  }));
}

export function reflectWhaler(boat,sky){
  boat.traverse(part=>{
    if(!part.isMesh||!part.userData.sharedVehicleAsset)return;
    const m=part.material;
    if(m.roughness>.4)return;
    deckReflection(m,()=>sky);
    m.needsUpdate=true;
  });
}
