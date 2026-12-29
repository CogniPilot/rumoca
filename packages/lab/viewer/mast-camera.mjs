import {MastVertexStage,MastFragmentStage,mastCalibration} from './generated/earth-materials.mjs';

// Four equidistant 200-degree cameras at the mast pod. All projection and
// stitching happens on the GPU. Images and calibration share a capture time.
export function mastCamera(T,renderer,world,boat,drawRange){
  const face=144,lens=256;
  const cubes=Array.from({length:4},()=>new T.WebGLCubeRenderTarget(face));
  const eye=new T.CubeCamera(.025,drawRange,cubes[0]);
  eye.layers.enable(1);
  // Cube textures use Three's native +Y-up cube convention, transformed here
  // from local forward (+X), port (+Y), up (+Z) via world-from-body rotation.
  const display=new T.Scene(),ortho=new T.OrthographicCamera(-1,1,1,-1,0,1);
  const atlas=new T.WebGLRenderTarget(lens*2,lens*2),pan=new T.WebGLRenderTarget(1024,512);
  const uniforms={att:{value:new T.Matrix3()},stitched:{value:null},pass:{value:0},selected:{value:0}};
  cubes.forEach((rt,i)=>uniforms['im'+i]={value:rt.texture});
  const material=new T.ShaderMaterial({uniforms,depthTest:false,depthWrite:false,
    vertexShader:MastVertexStage,fragmentShader:MastFragmentStage});
  display.add(new T.Mesh(new T.PlaneGeometry(2,2),material));
  function png(target){
    const pixels=new Uint8Array(target.width*target.height*4);renderer.readRenderTargetPixels(target,0,0,target.width,target.height,pixels);
    const canvas=document.createElement('canvas');canvas.width=target.width;canvas.height=target.height;
    const ctx=canvas.getContext('2d'),frame=ctx.createImageData(canvas.width,canvas.height);
    const stride=canvas.width*4;for(let j=0;j<canvas.height;j++)frame.data.set(pixels.subarray(j*stride,(j+1)*stride),(canvas.height-j-1)*stride);
    ctx.putImageData(frame,0,0);return canvas.toDataURL('image/png');
  }
  const live=new T.WebGLRenderTarget(lens,lens);
  const pixels=new Uint8Array(lens*lens*4);
  let previewImage;
  const port=new T.Vector3();
  function renderPort(i){
    eye.position.copy(boat.group.localToWorld(port.fromArray(boat.cameraPorts[i])));
    eye.renderTarget=cubes[i];
    eye.update(renderer,world);
  }
  function preview(index,canvas){
    boat.group.updateMatrixWorld(true);
    uniforms.att.value.setFromMatrix4(boat.group.matrixWorld);
    const previous=renderer.getRenderTarget();
    try{
      renderPort(index);
      uniforms.pass.value=2;
      uniforms.selected.value=index;
      uniforms.stitched.value=null;
      renderer.setRenderTarget(live);
      renderer.render(display,ortho);
      renderer.readRenderTargetPixels(live,0,0,lens,lens,pixels);
      const ctx=canvas.getContext('2d');
      previewImage??=ctx.createImageData(lens,lens);
      const stride=lens*4;
      for(let y=0;y<lens;y++)previewImage.data.set(pixels.subarray(y*stride,(y+1)*stride),(lens-y-1)*stride);
      ctx.putImageData(previewImage,0,0);
    }finally{renderer.setRenderTarget(previous);}
  }
  function capture(){
    boat.group.updateMatrixWorld(true);uniforms.att.value.setFromMatrix4(boat.group.matrixWorld);
    const previous=renderer.getRenderTarget(),lenses=[];
    try{
      for(let i=0;i<4;i++){
        lenses.push({...mastCalibration(i),positionBodyM:boat.cameraPorts[i],projection:'equidistant'});
        renderPort(i);
      }
      // WebGL checks all bound samplers for feedback, even on an inactive shader branch.
      uniforms.stitched.value=null;
      uniforms.pass.value=0;renderer.setRenderTarget(atlas);renderer.render(display,ortho);
      uniforms.stitched.value=atlas.texture;
      uniforms.pass.value=1;renderer.setRenderTarget(pan);renderer.render(display,ortho);
      return {lenses,raw:png(atlas),panorama:png(pan)};
    }finally{renderer.setRenderTarget(previous);}
  }
  return {preview,capture};
}
