import {threeMaterials} from './surface-appearance.mjs';

// A camera-facing quad per active directional lamp. The scene depth test
// hides glare behind nearby objects. Project in angular units at the lens.
export function lampGlare(T,scene,lamps,solarSine,signal){
  const material=new T.ShaderMaterial({
    transparent:true,depthWrite:false,toneMapped:false,blending:T.AdditiveBlending,
    uniforms:{lampData:{value:lamps.data},sun:solarSine},
    vertexShader:threeMaterials.LampGlareVertexStage,
    fragmentShader:threeMaterials.LampGlareFragmentStage,
  });
  const panel=new T.InstancedMesh(new T.PlaneGeometry(1,1),material,4);
  panel.name='Directed lamp glare';
  panel.frustumCulled=false;
  panel.visible=false;
  panel.renderOrder=99;
  scene.add(panel);
  signal.addEventListener('abort',()=>{
    panel.removeFromParent();
    panel.dispose();
    panel.geometry.dispose();
    material.dispose();
  },{once:true});
  return enabled=>{
    panel.count=lamps.count;
    panel.visible=enabled && panel.count>0;
  };
}
