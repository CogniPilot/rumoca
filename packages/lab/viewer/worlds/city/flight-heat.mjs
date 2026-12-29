import {sceneKit as T} from '../../frames.mjs';
import {threeMaterials} from '../../surface-appearance.mjs';
import {labRuntime} from '../../modelica-gltf.mjs';

function webglHeat(T, body, signal, state, jetCapture) {
  const corner = new T.Vector2(), extent = new T.Vector2(), screen = new T.Vector2();
  const center = new T.Vector3();
  const uniforms = {...state,backdrop:{value:null},corner:{value:corner},extent:{value:extent}};
  const mesh = new T.Mesh(new T.BoxGeometry(), new T.ShaderMaterial({
    uniforms,fragmentShader:threeMaterials.JetFragmentStage,vertexShader:threeMaterials.JetVertexStage,
    transparent:true,depthWrite:false,toneMapped:false,
  }));
  mesh.name='Jet refraction volume';
  mesh.renderOrder=12;
  mesh.frustumCulled=true;
  body.add(mesh);
  mesh.onBeforeRender=(renderer,scene,camera)=>{
    renderer.getDrawingBufferSize(screen);
    mesh.getWorldPosition(center).project(camera);
    const [w,h,left,bottom]=jetCapture(screen.x,screen.y,center.x,center.y);
    if(w!==extent.x || h!==extent.y){
      uniforms.backdrop.value?.dispose();
      extent.set(w,h);
      const texture = new T.FramebufferTexture(w,h);
      texture.minFilter=texture.magFilter=T.LinearFilter;
      uniforms.backdrop.value=texture;
    }
    corner.set(left,bottom);
    renderer.copyFramebufferToTexture(corner,uniforms.backdrop.value);
  };
  signal.addEventListener('abort',()=>{
    mesh.removeFromParent();
    uniforms.backdrop.value?.dispose();
    mesh.geometry?.dispose();
    mesh.material?.dispose();
  },{once:true});
}

export function mountJetHeat(body,signal) {
  const center = new T.Vector3(), eye = new T.Vector3();
  const uniforms = {eye:{value:eye},power:{value:0},clock:{value:0}};
  const mesh = new T.Object3D();
  mesh.name='Jet refraction';
  mesh.visible=false;
  body.add(mesh);
  mesh.userData.jetHeat=uniforms;
  let project=T.native?.jetView;
  if(T.native)mesh.userData.webGLView=(gl,node,scope)=>webglHeat(gl,node,scope,uniforms,T.native.jetCapture);
  else labRuntime().then(({jetView,jetCapture})=>{
    if(signal.aborted)return;
    project=jetView;
    webglHeat(T,mesh,signal,uniforms,jetCapture);
  }).catch(error=>{if(!signal.aborted)console.error('Jet refraction',error);});
  signal.addEventListener('abort',()=>mesh.removeFromParent(),{once:true});
  const reduced=matchMedia('(prefers-reduced-motion: reduce)');
  const saved=new T.Quaternion();
  return (camera,time,intensity)=>{
    if(!project)return;
    const [visible,power,length,diameter,x,y,z,shake,pitch,yaw]=project(
      body.getWorldPosition(center).toArray(),camera.position.toArray(),time,intensity??0,reduced.matches);
    mesh.visible=Boolean(visible);
    if(mesh.visible){
      mesh.scale.set(length,diameter,diameter);
      mesh.position.set(x,y,z);
      mesh.worldToLocal(eye.copy(camera.position));
      uniforms.power.value=power;
      uniforms.clock.value=time;
    }
    if(!shake)return;
    saved.copy(camera.quaternion);
    camera.rotateX(pitch);
    camera.rotateY(yaw);
    return ()=>camera.quaternion.copy(saved);
  };
}
