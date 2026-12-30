import {graphicsProfile} from './gui-actions.mjs';
import {atmosphereOrder,cloudPassLayout,volumeVariate} from './generated/scene-projections.mjs';
import {sceneKit,useThree} from './frames.mjs';
import {threeMaterials} from './surface-appearance.mjs';
import {shelterFloats,writeShelters} from './modelica-sky.mjs';

const defaultDepth=useThree ? await import('./opaque-depth.mjs') : null;

export function cloudLayer(scene, renderer, uniforms, signal, T=sceneKit, depth=defaultDepth) {
  const buffer=new T.WebGLRenderTarget(1,1,{type:T.HalfFloatType,depthBuffer:false});
  const shadow=new T.WebGLRenderTarget(1,1,{type:T.HalfFloatType,depthBuffer:false});
  uniforms.bankShadow={value:shadow.texture};
  uniforms.shadowCenter={value:new T.Vector2()};
  const projection=new T.Matrix4(), inverse=new T.Matrix4();
  uniforms.skyBanks={value:buffer.texture};
  uniforms.bankProjection={value:projection};
  uniforms.bankInverse={value:inverse};
  uniforms.eye = {value:new T.Vector3()};
  uniforms.detail = {value:1};
  uniforms.rain = {value:0};
  uniforms.precipitation = {value:new T.Vector3()};
  uniforms.precipitationWind = {value:new T.Vector2()};
  uniforms.shelters = {value:new Float32Array(shelterFloats)};
  uniforms.shelterCount = {value:0};
  uniforms.coverage = {value:.45};
  const pass = new T.Scene(), lens = new T.OrthographicCamera(-1,1,1,-1,0,1);
  const quad = new T.Mesh(new T.PlaneGeometry(2,2),new T.ShaderMaterial({
    uniforms, depthTest:false, depthWrite:false,
    vertexShader:threeMaterials.CloudIntegrateVertexStage,fragmentShader:threeMaterials.CloudIntegrateFragmentStage,
  }));
  pass.add(quad);
  const cast=new T.Scene();
  const capture=new T.Mesh(quad.geometry,new T.ShaderMaterial({
    uniforms,depthTest:false,depthWrite:false,
    vertexShader:threeMaterials.CloudCaptureVertexStage,fragmentShader:threeMaterials.CloudCaptureFragmentStage,
  }));
  cast.add(capture);
  uniforms.solidDepth={value:null};
  uniforms.clipToSolid={value:false};
  const layer = new T.Mesh(new T.SphereGeometry(15500,48,24),new T.ShaderMaterial({
    uniforms,
    side:T.BackSide, transparent:true, depthWrite:false,
    vertexShader:threeMaterials.CloudLayerVertexStage,fragmentShader:threeMaterials.CloudLayerFragmentStage,
  }));
  const releaseDepth=depth.bindOpaqueDepth(scene,layer,T);
  layer.renderOrder=atmosphereOrder().clouds;
  layer.layers.enable(9);
  scene.add(layer);
  signal.addEventListener('abort',()=>{
    releaseDepth();
    layer.removeFromParent();
    buffer.dispose();
    shadow.dispose();
    capture.material.dispose();
    for(const mesh of [quad,layer]){mesh.geometry.dispose();mesh.material.dispose();}
  },{once:true});
  const size=new T.Vector2(), rotation=new T.Matrix4();
  return (camera,quality,storm,weather,shelters)=>{
    const {low:coverage,rain=0,snow=0,hail=0,east=0,north=0}=weather;
    uniforms.precipitation.value.set(rain,snow,hail);
    uniforms.precipitationWind.value.set(east,north);
    uniforms.shelterCount.value=writeShelters(uniforms.shelters.value,camera,weather,shelters);
    layer.position.copy(camera.position);
    layer.visible=coverage>0||uniforms.layers.value.y>0||rain>0||snow>0||hail>0;
    uniforms.coverage.value=coverage;
    const detail=cloudQuality(quality);
    uniforms.detail.value=detail;
    uniforms.rain.value=storm;
    uniforms.eye.value.set(camera.position.x,-camera.position.z,camera.position.y).multiplyScalar(.001);
    if(!layer.visible)return;
    rotation.extractRotation(camera.matrixWorld).transpose();
    projection.multiplyMatrices(camera.projectionMatrix,rotation);
    inverse.copy(projection).invert();
    renderer.getDrawingBufferSize(size);
    const aspect=camera.aspect || size.x/size.y || 1;
    const tile=cloudPassLayout(detail,aspect,size.x,camera.position.x,-camera.position.z);
    buffer.setSize(tile.width,tile.height);
    const original=renderer.getRenderTarget();
    shadow.setSize(tile.columns,tile.rows);
    uniforms.shadowCenter.value.set(tile.centerEast,tile.centerNorth);
    try {
      renderer.setRenderTarget(shadow);
      renderer.render(cast,lens);
      renderer.setRenderTarget(buffer);
      renderer.render(pass,lens);
    } finally {renderer.setRenderTarget(original);}
  };
}

// The renderers sample the same periodic, single-channel moisture volume.
export function cloudVolume() {
  const bytes=new Uint8Array(64**3);
  let seed=0;
  for(let i=0;i<bytes.length;i++){
    const {nextSeed,octet}=volumeVariate(seed,Number(i===0));
    seed=nextSeed;
    bytes[i]=octet;
  }
  return {data:bytes,width:64,height:64,depth:64};
}

export const cloudQuality = quality => graphicsProfile(quality).clouds;

export function cloudField(T){
  const {data,width,height,depth}=cloudVolume();
  const texture=new T.Data3DTexture(data,width,height,depth);
  texture.format=T.RedFormat;
  texture.wrapS=texture.wrapT=texture.wrapR=T.RepeatWrapping;
  texture.minFilter=texture.magFilter=T.LinearFilter;
  texture.needsUpdate=true;
  return texture;
}
