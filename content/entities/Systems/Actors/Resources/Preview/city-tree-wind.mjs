import {MeshDepthMaterial,RGBADepthPacking,Vector2} from './vendor/three.module.mjs';

const uniforms=`
uniform float cityWindTime;
uniform vec2 cityTreeHeight;
uniform float cityLeafFlutter;
`;

const bend=`
  float h=clamp((position.y-cityTreeHeight.x)/cityTreeHeight.y,0.,1.);
  vec2 origin=modelMatrix[3].xz;
  vec2 breeze=vec2(.92,.39);
  float phase=dot(origin,breeze)*.27;
  float gust=.17+.13*sin(cityWindTime*1.63-phase)+.075*sin(cityWindTime*2.83+phase*.6);
  float flutter=cityLeafFlutter*.038*sin(cityWindTime*7.2+position.y*4.+position.x*5.+phase);
  vec2 localWind=vec2(dot(normalize(modelMatrix[0].xz),breeze),dot(normalize(modelMatrix[2].xz),breeze));
  transformed.xz+=h*h*(gust*localWind+flutter*vec2(-localWind.y,localWind.x));
`;

function animateMaterial(material,time,height,flutter){
  material.onBeforeCompile=shader=>{
    Object.assign(shader.uniforms,{
      cityWindTime:time,cityTreeHeight:{value:height},cityLeafFlutter:{value:flutter}
    });
    shader.vertexShader=shader.vertexShader
      .replace('#include <common>','#include <common>\n'+uniforms)
      .replace('#include <begin_vertex>','#include <begin_vertex>\n'+bend);
  };
  material.customProgramCacheKey=()=> 'city-tree-wind';
  return material;
}

export function cityTreeWind(root){
  const time={value:0},materials=new Map();
  root.traverse(tree=>{
    if(!/^Sidewalk[_ ]street[_ ]tree/.test(tree.name))return;
    const parts=tree.isMesh?[tree]:tree.children.filter(child=>child.isMesh);
    if(!parts.length)return;
    for(const mesh of parts)mesh.geometry.computeBoundingBox();
    const bottom=Math.min(...parts.map(mesh=>mesh.geometry.boundingBox.min.y));
    const top=Math.max(...parts.map(mesh=>mesh.geometry.boundingBox.max.y));
    const height=new Vector2(bottom,top-bottom);
    for(const mesh of parts){
      const source=mesh.material;
      const key=source.uuid+':'+bottom+':'+top;
      if(!materials.has(key)){
        const flutter=source.name.startsWith('Leaves')?1:0;
        const depth=new MeshDepthMaterial({
          depthPacking:RGBADepthPacking,map:source.map,alphaTest:source.alphaTest,side:source.side
        });
        materials.set(key,{
          material:animateMaterial(source.clone(),time,height,flutter),
          depth:animateMaterial(depth,time,height,flutter)
        });
      }
      const {material,depth}=materials.get(key);
      mesh.material=material;
      mesh.customDepthMaterial=depth;
      mesh.castShadow=true;
      mesh.geometry.computeBoundingSphere();
      mesh.geometry.boundingSphere.radius+=.5;
    }
  });
  return seconds=>{time.value=seconds;};
}
