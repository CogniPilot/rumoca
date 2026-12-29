import {mountAstronomy} from './earth-astronomy.mjs';
import {oceanAtlasRefresh} from './generated/scene-projections.mjs';

export function createOceanSky(T, scene, U, {cloudField, materials, radius=280, yUp=false}) {
 const {OceanDomeVertexStage,OceanDomeFragmentStage,OceanMapVertexStage,OceanMapFragmentStage}=materials;
 const astronomy=mountAstronomy(T,U);
 U.vaporField={value:cloudField(T)};
 const {width,height}=oceanAtlasRefresh(0,0,0,0);
 const skyTarget=new T.WebGLRenderTarget(width,height,{type:T.HalfFloatType});
 skyTarget.texture.wrapS=T.RepeatWrapping;
 skyTarget.texture.generateMipmaps=true;
 skyTarget.texture.minFilter=T.LinearMipmapLinearFilter;
 U.skyMap={value:skyTarget.texture};U.oceanDetail={value:0};
 const skyPass=new T.Scene(),skyEye=new T.OrthographicCamera(-1,1,1,-1,0,1);
 skyPass.add(new T.Mesh(new T.PlaneGeometry(2,2),new T.ShaderMaterial({uniforms:U,depthTest:false,depthWrite:false,
   vertexShader:OceanMapVertexStage,fragmentShader:OceanMapFragmentStage})));
 let lastSky,skyKey;
 function updateSky(renderer,time,key){
   if(lastSky!==undefined&&oceanAtlasRefresh(time,lastSky,U.storm.value,Number(key===skyKey)).reuse)return;
   const target=renderer.getRenderTarget();
   renderer.setRenderTarget(skyTarget);
   try {renderer.render(skyPass,skyEye);}
   finally {renderer.setRenderTarget(target);}
   lastSky=time;skyKey=key;
 }
 const dome=new T.Mesh(new T.SphereGeometry(radius,40,24),new T.ShaderMaterial({uniforms:U,side:T.BackSide,depthTest:false,depthWrite:false,
   vertexShader:OceanDomeVertexStage,fragmentShader:OceanDomeFragmentStage}));
 if(yUp)dome.rotation.x=-Math.PI/2;
 dome.renderOrder=-1;scene.add(dome);
 U.updateAstronomy=astronomy.update;
 return {dome, updateSky, astronomy,
   resize(width,height){skyTarget.setSize(width,height);lastSky=undefined;},
   dispose(){
     astronomy.dispose();
     dome.removeFromParent();
     skyTarget.dispose();
     for(const mesh of [dome,skyPass.children[0]]){mesh.geometry.dispose();mesh.material.dispose();}
     U.vaporField.value.dispose();
   },
 };
}
