import * as T from './vendor/three.module.mjs';
import {enuToScene, opticalCameraQuaternion, sceneToEnu} from './frames.mjs';
import {sensorArchive} from './sensor-archive.mjs';

function mountFrame(body, calibration) {
  const {width, height, fovDegrees, near, far, offset, forward} = calibration;
  const eye = new T.PerspectiveCamera(fovDegrees, width/height, near, far);
  const point = new T.Vector3(), rotation = new T.Quaternion();
  const position = enuToScene(...offset), direction = enuToScene(...forward).normalize();
  function place() {
    body.getWorldQuaternion(rotation);
    eye.position.copy(body.getWorldPosition(point)).add(point.copy(position).applyQuaternion(rotation));
    eye.up.set(0,1,0).applyQuaternion(rotation);
    eye.lookAt(point.copy(direction).applyQuaternion(rotation).add(eye.position));
    eye.updateMatrixWorld();
  }
  return {eye, place};
}

function createReadback(renderer, eye, calibration) {
  const {width,height,near,far} = calibration;
  const rgb = new T.WebGLRenderTarget(width,height,{depthTexture:new T.DepthTexture(width,height)});
  rgb.texture.colorSpace = T.SRGBColorSpace;
  const depth = new T.WebGLRenderTarget(width,height,{depthBuffer:false});
  const material = new T.ShaderMaterial({
    uniforms:{depthImage:{value:rgb.depthTexture}, nearPlane:{value:near}, farPlane:{value:far}},
    vertexShader:'varying vec2 coord; void main(){coord=uv;gl_Position=vec4(position.xy,0.,1.);}',
    fragmentShader:`
      varying vec2 coord;
      uniform sampler2D depthImage;
      uniform float nearPlane, farPlane;
      void main() {
        float clipDepth=texture2D(depthImage,coord).r;
        float metres=nearPlane*farPlane/(farPlane-(farPlane-nearPlane)*clipDepth);
        float mm=clipDepth>=1. ? 0. : floor(1000.*metres+.5);
        gl_FragColor=vec4(mod(mm,256.)/255.,floor(mm/256.)/255.,0.,1.);
      }`,
    depthTest:false, depthWrite:false, toneMapped:false,
  });
  const plane = new T.Mesh(new T.PlaneGeometry(2,2),material);
  plane.frustumCulled = false;
  const pass = new T.Scene();
  pass.add(plane);
  const screen = new T.Camera();
  const canvas = document.createElement('canvas');
  Object.assign(canvas,{width,height});
  const ctx = canvas.getContext('2d');
  const image = ctx.createImageData(width,height);
  const pixels = new Uint8Array(width*height*4);

  function read(scene) {
    const previous = renderer.getRenderTarget();
    try {
      renderer.setRenderTarget(rgb);
      renderer.render(scene,eye);
      renderer.readRenderTargetPixels(rgb,0,0,width,height,pixels);
      for (let y=0;y<height;y++) {
        const row = pixels.subarray(4*width*y,4*width*(y+1));
        image.data.set(row,4*width*(height-1-y));
      }
      ctx.putImageData(image,0,0);
      renderer.setRenderTarget(depth);
      renderer.render(pass,screen);
      renderer.readRenderTargetPixels(depth,0,0,width,height,pixels);
    } finally {
      renderer.setRenderTarget(previous);
    }
    const metres = new Uint8Array(width*height*2);
    for (let y=0;y<height;y++) for (let x=0;x<width;x++) {
      const src=4*((height-1-y)*width+x), dest=2*(y*width+x);
      metres[dest]=pixels[src];
      metres[dest+1]=pixels[src+1];
    }
    return {depth:metres, png:new Promise(resolve=>canvas.toBlob(resolve,'image/png'))};
  }
  function dispose() {
    rgb.dispose();
    depth.dispose();
    plane.geometry.dispose();
    material.dispose();
  }
  return {read,dispose};
}

function writeRecording(records, calibration, {world, coordinates, origin, appearanceSeed}) {
  const {width,height,fovDegrees,near,far,rate} = calibration;
  const f = height/(2*Math.tan(T.MathUtils.degToRad(fovDegrees/2)));
  const intrinsics = {
    width,height,fx:f,fy:f,cx:(width-1)/2,cy:(height-1)/2,near,far,requestedRateHz:rate,
    pixelOrder:'row-major top-left',depth:'uint16 little endian, millimetres along the optical axis, zero means no return',
    poses:'camera-to-world quaternion in scalar-first order. Optical axes are right, down, forward.',
    world:coordinates,
    origin,
    appearanceSeed,
  };
  const csv = ['frame,time_s,east_m,north_m,up_m,qw,qx,qy,qz'];
  const files = [['calibration.json',JSON.stringify(intrinsics,null,2)+'\n']];
  for (const [index,record] of records.entries()) {
    const id=String(index).padStart(6,'0');
    csv.push([id,record.time.toFixed(6),...record.pose].join(','));
    files.push(['rgb/'+id+'.png',record.png],['depth/'+id+'.u16',record.depth]);
  }
  files.push(['ground-truth.csv',csv.join('\n')+'\n']);
  const url=URL.createObjectURL(sensorArchive(files));
  const link=document.createElement('a');
  link.href=url;
  link.download=world+'-run.tar';
  link.click();
  setTimeout(()=>URL.revokeObjectURL(url),1000);
}

export function mountDriveRecording(renderer, scene, body, calibration, mapFrame, signal) {
  const panel=document.createElement('details');
  panel.className='scene-camera';
  const summary=document.createElement('summary');
  summary.textContent='SLAM recording';
  const controls=document.createElement('div');
  controls.className='scene-camera-controls';
  const button=document.createElement('button');
  const status=document.createElement('output');
  status.textContent='RGB, depth, and camera ground truth';
  button.type='button';
  button.textContent='Record run';
  controls.append(status,button);
  panel.append(summary,controls);
  let sensor, records, pending, next, bytes=0;
  const {eye,place}=mountFrame(body,calibration);

  function start() {
    records=[];
    bytes=0;
    next=-Infinity;
    sensor=createReadback(renderer,eye,calibration);
    button.textContent='Stop and download';
  }
  async function stop() {
    const save=records;
    button.disabled=true;
    await pending;
    records=undefined;
    sensor.dispose();
    sensor=undefined;
    try {
      if (save.length) writeRecording(save,calibration,mapFrame);
      status.textContent=save.length ? save.length+' frames saved' : 'No frames recorded';
    } finally {
      button.disabled=false;
      button.textContent='Record run';
    }
  }
  button.addEventListener('click', () => records ? void stop() : start(),{signal});
  signal.addEventListener('abort',()=>sensor?.dispose(),{once:true});

  return {panel, capture(time) {
    if (!records || pending || button.disabled || time+1e-6<next) return;
    next=time+1/calibration.rate;
    place();
    const pose=[...sceneToEnu(eye.position),...opticalCameraQuaternion(eye.quaternion)];
    const {png,depth}=sensor.read(scene);
    pending=png.then(blob=>{
      if (!blob || signal.aborted) return;
      records.push({time,pose,png:blob,depth});
      bytes+=blob.size+depth.byteLength;
      status.textContent=records.length+' frames captured';
    }).finally(()=>{
      pending=undefined;
      if (bytes>=128*1024*1024 && !button.disabled && !signal.aborted) void stop();
    });
  }};
}
