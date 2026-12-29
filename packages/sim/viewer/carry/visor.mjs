// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

import * as T from './vendor/three.module.mjs';
import {displayDistance} from './agibot-visor.mjs';
import {renderInstances} from './render-instances.mjs';

function glass(material){
  material.roughness=.16;
  material.metalness=.42;
  const coverage=material.onBeforeCompile;
  material.onBeforeCompile=shader=>{
    coverage(shader);
    const declarations='varying vec3 visorPosition; flat varying vec4 faceInput;\n';
    shader.vertexShader=declarations+'attribute vec4 instanceSignals;\n'+shader.vertexShader.replace(
      '#include <begin_vertex>','#include <begin_vertex>\n visorPosition=position; faceInput=instanceSignals;');
    shader.fragmentShader=declarations+displayDistance+'\n'+shader.fragmentShader.replace(
      '#include <opaque_fragment>',`
      // Project directly onto the front surface of the glass, in torso coordinates.
      vec2 pixel=(visorPosition.yz-vec2(0.,.547))*1000.;
      float dist=displayDistance(pixel,faceInput);
      float aa=max(.35,length(fwidth(pixel))*.4);
      float led=(1.-smoothstep(-aa,aa,dist))+.23*exp(-abs(dist)*.55);
      float front=smoothstep(.103,.115,visorPosition.x);
      // Reflection of two upright strip lights in the polished visor.
      vec3 r=reflect(-normalize(vViewPosition),normal);
      float strip=exp(-65.*abs(abs(r.x)-.63))*smoothstep(-.5,.24,r.y);
      outgoingLight=outgoingLight*.42+vec3(.30,.36,.43)*strip;
      outgoingLight+=vec3(.65,.85,1.22)*led*front;
      #include <opaque_fragment>
    `);
  };
}

// The importer welds the head to its actuated parent. Express the box in
// that parent's frame so turning the character or the camera preserves gaze.
export function display(scene,asset,capacity){
  if(!asset)return null;
  const instances=renderInstances(asset,capacity,scene,{finish:glass,signals:true});
  const local=new T.Matrix4(),target=new T.Vector3(),state=new T.Vector4();
  const link=asset.children[0].userData.link;
  return {
    begin:instances.begin,end:instances.end,dispose:instances.dispose,
    write(pixels,links,i,time){
      local.copy(links[link]).invert();
      const box=links[30];
      target.setFromMatrixPosition(box).applyMatrix4(local);
      state.set(target.y,target.z-.547,box.elements[14],time+.87+(i%117)*.73);
      instances.write(pixels,links[link],links,state);
    }
  };
}
