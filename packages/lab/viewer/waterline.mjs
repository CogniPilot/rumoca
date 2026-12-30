// Modified by Rumoca for shared short wave displacement and camera port clipping.
// An eye straddling the local free surface sees air and water simultaneously.
import {portTarget,portView} from './generated/scene-projections.mjs';

export function waterCamera(T,renderer,water){
 const above=new T.WebGLRenderTarget(1,1),below=new T.WebGLRenderTarget(1,1);
 const gl=renderer.getContext();
 const samples=renderer.capabilities.isWebGL2&&gl.getContextAttributes()?.antialias?renderer.capabilities.maxSamples:0;
 const thumbnailAbove=new T.WebGLRenderTarget(1,1),thumbnailBelow=new T.WebGLRenderTarget(1,1);
 const scene=new T.Scene(),camera=new T.OrthographicCamera(-1,1,1,-1,0,1);
 const u={...water.U,air:{value:above.texture},sea:{value:below.texture},
   positionEye:{value:new T.Vector3()},forward:{value:new T.Vector3()},right:{value:new T.Vector3()},up:{value:new T.Vector3()},
   aspect:{value:1},slope:{value:.5},nearPlane:{value:.2}};
 const m=new T.ShaderMaterial({uniforms:u,depthTest:false,depthWrite:false,...water.waterline});
 scene.add(new T.Mesh(new T.PlaneGeometry(2,2),m));
 const size=new T.Vector2();
 // Two color/depth buffers plus the lighting pass share the waterline budget.
 function sizeWaterline(){
   renderer.getDrawingBufferSize(size);
   const {columns,rows,samples:count}=portTarget(size.x,size.y,water.U.oceanDetail.value,samples);
   size.set(columns,rows);
   if(above.samples!==count){
     above.dispose();below.dispose();
     above.samples=below.samples=count;
   }
 }
 function setMedium(world,submerged,fog){
   world.fog=fog;world.background=submerged?fog.color:null;
   water.dome.visible=!submerged;water.U.under.value=Number(submerged);
 }
 function drawWaterline(world,eye,fog,renderBelow,pictureSize,physicalPort,thumbnail){
   const destination=renderer.getRenderTarget();
   if(pictureSize)size.set(pictureSize.width,pictureSize.height);
   else sizeWaterline();
   const airTarget=pictureSize?thumbnailAbove:above,seaTarget=pictureSize?thumbnailBelow:below;
   airTarget.setSize(size.x,size.y);seaTarget.setSize(size.x,size.y);
   u.air.value=airTarget.texture;u.sea.value=seaTarget.texture;
   eye.updateMatrixWorld();eye.getWorldDirection(u.forward.value);u.right.value.setFromMatrixColumn(eye.matrixWorld,0);u.up.value.setFromMatrixColumn(eye.matrixWorld,1);
   u.positionEye.value.copy(eye.position);
   u.aspect.value=eye.aspect;u.nearPlane.value=eye.near;
   const background=world.background,airFog=world.fog,dome=water.dome.visible,under=water.U.under.value;
   try{
     // Clip both passes at the real submersible port when one is present.
     // Ordinary cameras classify the same near plane that the scene renders.
     const port=water.U.cameraPort.value;
     if(physicalPort)port.copy(physicalPort);
     else port.w=0;
     setMedium(world,false,null);
     renderer.setRenderTarget(airTarget);renderer.render(world,eye);
     setMedium(world,true,fog);
     const update=world.matrixWorldAutoUpdate;
     world.matrixWorldAutoUpdate=false;
     try{renderer.setRenderTarget(seaTarget);renderBelow(world,eye,thumbnail);}
     finally{world.matrixWorldAutoUpdate=update;}
     renderer.setRenderTarget(destination);renderer.render(scene,camera);
   }finally{
     water.U.cameraPort.value.w=0;
     renderer.setRenderTarget(destination);
     world.background=background;world.fog=airFog;water.dome.visible=dome;water.U.under.value=under;
   }
 }
 function draw(world,eye,{waterFog,airFog=null,renderBelow,band=0,airOnly=false,
   eyeHeight=airOnly?Infinity:eye.position.z-water.sampleSurface(eye.position.x,eye.position.y,true),
   pictureSize,physicalPort,thumbnail=false}){
   const view=portView(eyeHeight,band,eye.projectionMatrix.elements[5]);
   const submerged=Boolean(view.submerged);
   const fog=world.fog,background=world.background,dome=water.dome.visible,under=water.U.under.value;
   setMedium(world,submerged,submerged?waterFog:airFog);
   try{
     if(view.split){
       u.slope.value=view.slope;
       drawWaterline(world,eye,waterFog,renderBelow,pictureSize,physicalPort,thumbnail);
     }else if(submerged)renderBelow(world,eye,thumbnail);
     else renderer.render(world,eye);
   }finally{
     if(thumbnail){
       world.fog=fog;world.background=background;
       water.dome.visible=dome;water.U.under.value=under;
     }
   }
 }
 draw.preload=async()=>{
   sizeWaterline();
   const previous=renderer.getRenderTarget();
   try{
     for(const target of [above,below]){
       target.setSize(size.x,size.y);
       renderer.setRenderTarget(target);
       renderer.clear();
     }
   }finally{renderer.setRenderTarget(previous);}
   await renderer.compileAsync(scene,camera);
 };
 draw.dispose=()=>{above.dispose();below.dispose();thumbnailAbove.dispose();thumbnailBelow.dispose();scene.children[0].geometry.dispose();m.dispose();};
 return draw;
}
