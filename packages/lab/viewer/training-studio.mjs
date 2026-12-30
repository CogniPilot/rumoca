// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

import * as T from './vendor/three.module.mjs';
import {bindCarryGrid} from './generated/moving-materials.mjs';
import {planarReflection} from './planar-reflection.mjs';

export function lights(scene,renderer) {
  scene.background=new T.Color(0xb7cad7);
  scene.fog=new T.FogExp2(0xbbcfde,.008);
  scene.add(new T.HemisphereLight(0xeaf5ff,0x9099aa,1.95));
  const sun=new T.DirectionalLight(0xfff4df,2.3);
  sun.castShadow=true;
  sun.shadow.mapSize.set(2048,2048);
  sun.shadow.normalBias=.01;
  sun.shadow.bias=-.00005;
  scene.add(sun);
  const mirror=planarReflection(renderer,scene,'z');
  const material=new T.MeshStandardMaterial({color:0x95aebe,roughness:.68});
  material.onBeforeCompile=shader=>bindCarryGrid(shader,mirror.uniforms);
  const floor=new T.Mesh(new T.PlaneGeometry(1800,1800),material);
  floor.receiveShadow=true;
  scene.add(floor);
  renderer.shadowMap.autoUpdate=false;
  let many;
  return {
    fit(cols){
      many=cols>1;
      const d=Math.max(4,2.27*cols+1);
      sun.position.set(6,-4,10).setLength(2*d);
      const camera=sun.shadow.camera;
      Object.assign(camera,{left:-d,right:d,bottom:-d,top:d,near:.1,far:4*d});
      camera.updateProjectionMatrix();
    },
    render(camera){
      renderer.shadowMap.needsUpdate=true;
      mirror.update(camera,floor,many);
      renderer.render(scene,camera);
    }
  };
}
