import {sceneKit as T} from '../../frames.mjs';
import {vehicleShadowRoles} from '../../vehicle-shadows.mjs';

// Render the moving airframe and gear from the sun, then project their mask
// onto the surveyed ground. The same capture covers runway paint and grass.
export function airframeShadow(scene,renderer,visual,aircraft,signal){
  if(!T.WebGLRenderer)return;
  const mask=new T.WebGLRenderTarget(768,768,{depthBuffer:false});
  const ink=new T.MeshBasicMaterial({color:0xffffff,side:T.DoubleSide});
  const lens=new T.OrthographicCamera(-11,11,11,-11,1,80);
  lens.layers.set(8);
  const casters=[];
  for(const root of [visual.body,...visual.links]){
    root?.traverse(mesh=>{
      if(!mesh.isMesh || !vehicleShadowRoles(mesh,true).cast)return;
      mesh.layers.enable(8);
      casters.push(mesh);
    });
  }
  const projection=new T.Matrix4();
  const airHeight={value:0};
  const black=new T.Color(0);
  const direction=new T.Vector3();
  signal.addEventListener('abort',()=>{
    for(const mesh of casters)mesh.layers.disable(8);
    mask.dispose();
    ink.dispose();
  },{once:true});
  function bind(shader){
    shader.uniforms.airMask={value:mask.texture};
    shader.uniforms.airProjection={value:projection};
    shader.uniforms.airHeight=airHeight;
  }
  let last=-Infinity;
  const heading=new T.Quaternion();
  function draw(sun,height){
    airHeight.value=height;
    if(sun.z<=0)return;
    const now=performance.now();
    if(now-last<66 && heading.angleTo(aircraft.quaternion)<.03 &&
       direction.distanceToSquared({x:sun.x,y:sun.z,z:-sun.y})<.0001){
      lens.position.copy(aircraft.position).addScaledVector(direction,36);
      lens.updateMatrixWorld();
      projection.multiplyMatrices(lens.projectionMatrix,lens.matrixWorldInverse);
      return;
    }
    last=now;
    heading.copy(aircraft.quaternion);
    direction.set(sun.x,sun.z,-sun.y);
    lens.position.copy(aircraft.position).addScaledVector(direction,36);
    lens.lookAt(aircraft.position);
    lens.updateMatrixWorld();
    projection.multiplyMatrices(lens.projectionMatrix,lens.matrixWorldInverse);
    const target=renderer.getRenderTarget(),background=scene.background,material=scene.overrideMaterial;
    scene.background=black;
    scene.overrideMaterial=ink;
    renderer.setRenderTarget(mask);
    try{renderer.render(scene,lens);}
    finally{
      renderer.setRenderTarget(target);
      scene.background=background;
      scene.overrideMaterial=material;
    }
  }
  return {bind,draw};
}
