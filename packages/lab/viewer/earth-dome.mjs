import {threeMaterials} from './surface-appearance.mjs';
import {mountAstronomy} from './earth-astronomy.mjs';
import {cloudField} from './earth-clouds.mjs';
import {reflectionCapture} from './generated/scene-projections.mjs';

// A low resolution reflection samples the same moving volume from the
// eye, including the height of the camera when flying above the cloud deck.
function reflection(T,uniforms) {
  const {width,height}=reflectionCapture(0,0,0,0);
  const map=new T.WebGLRenderTarget(width,height,{type:T.HalfFloatType,depthBuffer:false});
  map.texture.wrapS=T.RepeatWrapping;
  uniforms.skyMap={value:map.texture};
  const pass=new T.Scene(), lens=new T.OrthographicCamera(-1,1,1,-1,0,1);
  const eye=new T.Vector3();
  const quad=new T.Mesh(new T.PlaneGeometry(2,2),new T.ShaderMaterial({
    uniforms:{...uniforms,eye:{value:eye},detail:{value:0}},
    depthTest:false,depthWrite:false,toneMapped:false,
    vertexShader:threeMaterials.SkyReflectionVertexStage,fragmentShader:threeMaterials.SkyReflectionFragmentStage,
  }));
  pass.add(quad);
  let last,oldKey;
  return {
    update(renderer,time,key,camera) {
      const unchanged=last!==undefined && key===oldKey;
      if(reflectionCapture(time,last??time,uniforms.rain.value,Number(unchanged)).reuse)return;
      eye.set(camera.position.x,-camera.position.z,Math.max(0,camera.position.y)).multiplyScalar(.001);
      const target=renderer.getRenderTarget();
      renderer.setRenderTarget(map);
      try {renderer.render(pass,lens);}
      finally {renderer.setRenderTarget(target);}
      last=time;
      oldKey=key;
    },
    dispose() {
      map.dispose();
      quad.geometry.dispose();
      quad.material.dispose();
    }
  };
}

export function skyDome(T,scene,uniforms,signal,reflect) {
  const astronomy=mountAstronomy(T,uniforms);
  uniforms.vaporField={value:cloudField(T)};
  const dome=new T.Mesh(new T.SphereGeometry(16000,40,24),new T.ShaderMaterial({
    uniforms,side:T.BackSide,depthTest:false,depthWrite:false,toneMapped:false,
    vertexShader:threeMaterials.SkyDomeVertexStage,fragmentShader:threeMaterials.SkyDomeFragmentStage,
  }));
  const water=reflect ? reflection(T,uniforms) : null;
  dome.rotation.x=-Math.PI/2;
  dome.layers.enable(9);
  dome.renderOrder=-1;
  scene.add(dome);
  signal.addEventListener('abort',()=>{
    astronomy.dispose();
    water?.dispose();
    dome.removeFromParent();
    dome.geometry.dispose();
    dome.material.dispose();
    uniforms.vaporField.value.dispose();
  },{once:true});
  return {dome,astronomy,water};
}
