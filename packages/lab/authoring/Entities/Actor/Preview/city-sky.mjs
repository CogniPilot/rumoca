import {CitySkyVertex,CitySkyFragment} from './generated/city-materials.mjs';
import {BackSide,Mesh,ShaderMaterial,SphereGeometry} from './vendor/three.module.mjs';

export function citySky(){
  const material=new ShaderMaterial({
    side:BackSide,
    depthWrite:false,
    vertexShader:CitySkyVertex,
    fragmentShader:CitySkyFragment
  });
  const sky=new Mesh(new SphereGeometry(180,24,12),material);
  sky.renderOrder=-100;
  return sky;
}
