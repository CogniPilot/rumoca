import {loadThree,threeMaterials,useThree} from './frames.mjs';

// WebGL callbacks read this live binding on initial startup or a later renderer switch.
if (useThree) await loadThree();
export {threeMaterials};

const sharedPrograms = new WeakMap();
const projectedAppearance = new WeakMap();
const detailDefines={pavement:'LAB_SURFACE_PAVEMENT',grass:'LAB_SURFACE_GRASS',crown:'LAB_SURFACE_CROWN'};

// Three maintains its standard glTF vertex inputs, textures and UV transforms.
// Register a complete fragment stage, including any model-provided decals.
function bindProgram(material) {
  const {uniforms,coating,detail,shadow}=sharedPrograms.get(material)??{};
  const {wovenFabric,print}=material.userData.surfaceAppearance??{};
  const defines={...material.defines};
  for(const key of Object.keys(defines))if(key.startsWith('LAB_SURFACE_'))delete defines[key];
  if(!uniforms)defines.LAB_SURFACE_OCEAN=1;
  if(uniforms?.lampData)defines.LAB_SURFACE_BEAMS=1;
  if(coating)defines.LAB_SURFACE_COATING=1;
  if(detail)defines[detailDefines[detail]]=1;
  if(shadow)defines.LAB_SURFACE_AIRFRAME=1;
  if(wovenFabric)defines.LAB_SURFACE_WOVEN=1;
  if(print)defines.USE_UV=defines.LAB_SURFACE_PRINT=1;
  material.defines=defines;
  material.toneMapped=false;
  material.onBeforeCompile=shader=>{
    shader.fragmentShader=threeMaterials.SurfaceFragmentStage;
    if(uniforms)Object.assign(shader.uniforms,uniforms);
    if(print){
      shader.uniforms.surfacePrint={value:print.map};
      shader.uniforms.surfacePrintUv={value:print.uv};
    }
    shadow?.bind(shader);
  };
  const key='rumoca-surface-'+Object.keys(defines).sort().join('-');
  material.customProgramCacheKey=()=>key;
  material.needsUpdate=true;
}

export function bindSurfaceProgram(material,settings) {
  sharedPrograms.set(material,settings);
  bindProgram(material);
}

// A race-number canvas may change while the scene is on another renderer.
// Reuse its projected texture and keep the committed appearance untouched.
export function projectSurfaceAppearance(source,material,texture) {
  const appearance=source.userData?.surfaceAppearance;
  const previous=projectedAppearance.get(material);
  if(!appearance){
    if(!previous)return;
    projectedAppearance.delete(material);
    material.userData=source.userData;
  } else {
    const {print}=appearance;
    const map=print && texture(print.map);
    if(previous?.appearance===appearance && previous.map===map){
      material.userData=previous.userData;
      return;
    }
    const projected={...appearance,print:print && {...print,map}};
    material.userData={...source.userData,surfaceAppearance:projected};
    projectedAppearance.set(material,{appearance,map,userData:material.userData});
  }
  if(sharedPrograms.has(material))bindProgram(material);
}

export function applySurfaceAppearance(material, declaration, textures) {
  const {wovenFabric = false, print} = declaration;
  const appearance = {
    wovenFabric,
    print: print && {map: textures[print.texture], uv: print.uv},
  };
  if (print && !appearance.print.map) throw new Error('Missing surface print texture ' + print.texture);
  if (print && (!Array.isArray(print.uv) || print.uv.length !== 4 ||
      !print.uv.every(Number.isFinite) || print.uv[2] <= 0 || print.uv[3] <= 0)) {
    throw new Error('Surface print requires a UV origin and positive width and height');
  }
  material.userData.surfaceAppearance = appearance;
  if(typeof material.onBeforeCompile==='function')bindProgram(material);
}
