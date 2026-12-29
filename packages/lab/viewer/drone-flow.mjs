import {flowGrid,OpticalFlowStage,SolarVertexStage as fullscreenVertex} from './generated/earth-materials.mjs';

// Correlation follows the public PX4Flow texture gate and SAD block matcher.
// https://github.com/PX4/PX4-Flow/blob/master/src/modules/flow/flow.c
export const flowProfiles={
  PAW3902:{fov:42,pixels:35,maxRate:7.4,minRange:.08,maxRange:30,texture:.026},
  PMW3901:{fov:42,pixels:35,maxRate:7.4,minRange:.08,maxRange:30,texture:.038}
};

export function droneFlowKernel(T,renderer){
  const grid=flowGrid,output=new T.WebGLRenderTarget(grid,grid,{depthBuffer:false});
  const uniforms={older:{value:null},newer:{value:null},pixels:{value:0},minTexture:{value:0}};
  const material=new T.ShaderMaterial({
    uniforms,depthTest:false,depthWrite:false,toneMapped:false,
    vertexShader:fullscreenVertex,fragmentShader:OpticalFlowStage
  });
  const scene=new T.Scene(),camera=new T.Camera(),quad=new T.Mesh(new T.PlaneGeometry(2,2),material);
  quad.frustumCulled=false;scene.add(quad);
  function compare(older,newer,profile){
    uniforms.older.value=older;uniforms.newer.value=newer;uniforms.pixels.value=profile.pixels;
    uniforms.minTexture.value=profile.texture;
    renderer.setRenderTarget(output);renderer.render(scene,camera);
    return output;
  }
  function measure(rgba,profile,dt,range){
    const tiles=[];
    for(let i=0;i<rgba.length;i+=4)if(rgba[i+2]>15)
      tiles.push([(rgba[i]/255-.5)*16,(rgba[i+1]/255-.5)*16,rgba[i+2]/255]);
    if(tiles.length<3||!(dt>0&&dt<.2)||!(range>=profile.minRange&&range<=profile.maxRange))
      return {pixelFlow:[0,0],angularFlow:[0,0],quality:0,dt,range};
    const median=axis=>tiles.map(row=>row[axis]).sort((a,b)=>a-b)[Math.floor(tiles.length/2)];
    const x=median(0),y=median(1),consistent=tiles.filter(row=>Math.hypot(row[0]-x,row[1]-y)<1.5);
    const focal=profile.pixels/(2*Math.tan(profile.fov*Math.PI/360));
    const integral=[Math.atan(x/focal),Math.atan(y/focal)];
    const quality=Math.hypot(...integral)/dt>profile.maxRate?0:
      Math.round(255*consistent.reduce((sum,row)=>sum+row[2],0)/(grid*grid));
    return {pixelFlow:[x,y],angularFlow:integral,quality,dt,range};
  }
  return {grid,compare,measure,dispose(){output.dispose();quad.geometry.dispose();material.dispose();}};
}
