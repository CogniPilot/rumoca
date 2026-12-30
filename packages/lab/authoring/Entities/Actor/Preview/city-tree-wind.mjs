import {MeshDepthMaterial,RGBADepthPacking,Vector2} from './vendor/three.module.mjs';
import {bindCityTree} from './generated/city-materials.mjs';

function animateMaterial(material,time,height,flutter){
  const uniforms={cityWindTime:time,cityTreeHeight:{value:height},cityLeafFlutter:{value:flutter}};
  material.onBeforeCompile=shader=>bindCityTree(shader,uniforms);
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
