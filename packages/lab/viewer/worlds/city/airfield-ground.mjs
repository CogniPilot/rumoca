import {sceneKit as T} from '../../frames.mjs';
import {surfaceRoles} from '../../generated/scene-projections.mjs';
import {bindSurfaceProgram,threeMaterials} from '../../surface-appearance.mjs';

export function airfieldGround(scene,uniforms,signal,shadow){
  const light={sourceENU:uniforms.sunDir,viewTime:uniforms.tm,opticalRange:uniforms.opticalRange,
    waterLevel:{value:0},hasWater:{value:false}};
  const treated=new WeakSet();
  function apply(root) {
    root.traverse(mesh=>{
      if(mesh.isLight)mesh.layers.enable(9);
      if(!mesh.isMesh || signal.aborted)return;
      const material=mesh.material;
      const roles=surfaceRoles(mesh,material);
      if(roles.visible)mesh.layers.enable(9);
      if(roles.distant)mesh.userData.sceneryDetail=true;
      if(!T.WebGLRenderer)return;
      if(roles.water){
        // Retain the exported PBR material for geometry-based renderers.
        material.side=T.DoubleSide;
        material.customProgramCacheKey=()=>'airfield-river';
        material.onBeforeCompile=shader=>{
          Object.assign(shader.uniforms,uniforms);
          shader.vertexShader=threeMaterials.RiverVertexStage;
          shader.fragmentShader=threeMaterials.RiverFragmentStage;
        };
        mesh.renderOrder=1;
        return;
      }
      if(treated.has(material) || !roles.coated)return;
      treated.add(material);
      bindSurfaceProgram(material,{uniforms:light,detail:roles.detail,shadow:roles.ground ? shadow : undefined});
    });
  }
  apply(scene);
  return apply;
}
