import {DoubleSide,ShaderMaterial,UniformsLib,UniformsUtils} from './vendor/three.module.mjs';
import {CityWindowVertex as vertexShader,CityWindowFragment as fragmentShader} from './generated/city-materials.mjs';

export function cityInteriors(root){
  const materials=new Map(),roomBuildings=new Set();
  root.traverse(mesh=>{
    if(!mesh.isMesh || !mesh.geometry.attributes.uv || !/^City room \d+$/.test(mesh.material.name))return;
    const source=mesh.material;
    if(!source.map)return;
    if(!materials.has(source)){
      const uniforms=UniformsUtils.clone(UniformsLib.fog);
      uniforms.roomMap={value:source.map};
      materials.set(source,new ShaderMaterial({
        name:source.name,uniforms,vertexShader,fragmentShader,side:DoubleSide,fog:true
      }));
    }
    mesh.material=materials.get(source);
    mesh.castShadow=false;
    roomBuildings.add(mesh.parent);
  });
  root.traverse(mesh=>{
    // The room shader already draws the glass reflection. The exported glass
    // sheet can be only 1.4 mm in front of the room and flickers at street distance.
    if (mesh.isMesh && mesh.material.name === 'City window glass' && roomBuildings.has(mesh.parent)) {
      mesh.visible = false;
    }
  });
}
