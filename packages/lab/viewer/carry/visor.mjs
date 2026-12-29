// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

import * as T from './vendor/three.module.mjs';
import {bindDisplay} from './agibot-visor.mjs';
import {renderInstances} from './render-instances.mjs';


// The importer welds the head to its actuated parent. Express the box in
// that parent's frame so turning the character or the camera preserves gaze.
export function display(scene,asset,capacity){
  if(!asset)return null;
  const clock={value:0};
  function finish(material) {
    material.roughness=.16;
    material.metalness=.42;
    const coverage=material.onBeforeCompile;
    material.onBeforeCompile=shader=>{
      coverage(shader);
      bindDisplay(shader,clock);
    };
  }
  const instances=renderInstances(asset,capacity,scene,{finish,signals:true});
  const local=new T.Matrix4(),target=new T.Vector3(),state=new T.Vector4();
  const link=asset.children[0].userData.link;
  return {
    begin:instances.begin,end:instances.end,dispose:instances.dispose,
    write(pixels,links,i,time){
      local.copy(links[link]).invert();
      const box=links[30];
      target.setFromMatrixPosition(box).applyMatrix4(local);
      clock.value=time;
      state.set(target.y,target.z,box.elements[14],i);
      instances.write(pixels,links[link],links,state);
    }
  };
}
