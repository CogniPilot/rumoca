import {sceneKit} from './frames.mjs';
import {threeMaterials} from './surface-appearance.mjs';

function geometryFor(T,bytes) {
  const records=new DataView(bytes.buffer, bytes.byteOffset, bytes.byteLength);
  const positions=[],tint=[],lamps=[];
  const color=new T.Color();
  for(let i=0;i<bytes.length;i+=20) {
    positions.push(records.getFloat32(i,true),records.getFloat32(i+4,true),records.getFloat32(i+8,true));
    color.setHex(records.getUint32(i+12)>>>8).toArray(tint,tint.length);
    lamps.push(records.getInt8(i+16)/127,records.getInt8(i+17)/127,records.getUint16(i+18,true)/1000,
      records.getInt8(i+15));
  }
  const geometry=new T.BufferGeometry();
  geometry.setAttribute('position',new T.Float32BufferAttribute(positions,3));
  geometry.setAttribute('tint',new T.Float32BufferAttribute(tint,3));
  geometry.setAttribute('lamp',new T.Float32BufferAttribute(lamps,4));
  return geometry;
}

function projectLights(T,host,signal,bytes,uniforms) {
  const geometry=geometryFor(T,bytes);
  const material=new T.ShaderMaterial({vertexShader:threeMaterials.AirfieldVertexStage,fragmentShader:threeMaterials.AirfieldFragmentStage,uniforms,
    transparent:true,blending:T.AdditiveBlending,depthTest:true,depthWrite:false,toneMapped:false});
  const points=new T.Points(geometry,material);
  points.name='Runway, approach and city lights';
  host.add(points);
  signal.addEventListener('abort',()=>{
    points.removeFromParent();
    geometry.dispose();
    material.dispose();
  },{once:true});
}

export function airfieldLights(scene,site,signal,redraw,kit=sceneKit) {
  if (!site?.groundLights) return;
  const uniforms={seconds:{value:0},sunHeight:{value:1},visibility:{value:24000},pixels:{value:1}};
  async function install() {
    const url=new URL('./ground-lights/'+site.groundLights+'.bin',import.meta.url);
    const response=await fetch(url,{signal});
    if(!response.ok) throw Error('Cannot load '+url.pathname);
    const bytes=new Uint8Array(await response.arrayBuffer());
    if(signal.aborted)return;
    if(bytes.length%20)throw Error('Invalid ground lamp data in '+url.pathname);
    scene.userData.groundLights=bytes;
    scene.userData.groundSurvey=site.groundLights;
    redraw?.();
    return bytes;
  }
  const ready=install().catch(error=>{if(!signal.aborted) console.warn(error.message);});
  // A renderer can be selected before or after the catalog's light records arrive.
  function webGLView(three,host,scope) {
    ready.then(bytes=>{
      if(!bytes || signal.aborted || scope.aborted)return;
      projectLights(three,host,scope,bytes,uniforms);
      redraw?.();
    });
  }
  if(kit.WebGLRenderer) webGLView(kit,scene,signal);
  else scene.userData.webGLView=webGLView;
  signal.addEventListener('abort',()=>{
    delete scene.userData.groundLights;
    delete scene.userData.groundSurvey;
    delete scene.userData.lightScale;
    if(scene.userData.webGLView===webGLView)delete scene.userData.webGLView;
  },{once:true});
  return {
    update(seconds,frame,pixels) {
      uniforms.seconds.value=seconds;
      uniforms.sunHeight.value=frame.sun.z;
      uniforms.visibility.value=frame.visibility??24000;
      scene.userData.lightScale=uniforms.pixels.value=pixels;
    }
  };
}
