import * as T from '../../vendor/three.module.mjs';
import {bindMovingFloor} from '../../generated/moving-materials.mjs';
import {planarReflection} from '../../planar-reflection.mjs';
import {presentationPass} from './resolve.mjs';
import {surface} from './surfaces.mjs';
import {floorShadows} from './penumbra.mjs';

function bounds(row) {
  return new T.Vector4(row[0],row[1],row[3],row[4]);
}

export function tileFloor(scene, renderer, data, sun, stock, pitch) {
  const fleet=!!pitch;
  const blue=stock.blue;
  const shadows=floorShadows(scene,renderer,sun,fleet);
  const present=presentationPass(renderer);
  const reflection=planarReflection(renderer,scene,'y',1);
  const uniforms = {
    ...shadows.uniforms,blue:{value:blue},pitch:{value:new T.Vector2(...(pitch??[11,10]))},
    gridAnchor:{value:fleet ? new T.Vector2() : new T.Vector2(-4,-5)},
    ...reflection.uniforms,
    batchView:{value:fleet}, rectangles:{value:data.solids.length},
    foundation:{value:Array.from({length:16},(_,i)=>bounds(data.solids[i]??data.landing))},
    dropZone:{value:new T.Vector2(...data.destination)},
  };
  const size=fleet?5000:160;
  const base=blue?stock.epoxy:stock.enamel;
  const material = surface({color:blue?0xe2e8ec:0xfaffff, roughness:.43, envMapIntensity:.40,
    map:base,bumpMap:base,bumpScale:.0004},uniforms,bindMovingFloor);
  const floor = new T.Mesh(new T.PlaneGeometry(size,size),material);
  const uv=floor.geometry.attributes.uv;
  for(let i=0;i<uv.count;i++)uv.setXY(i,(uv.getX(i)-.5)*size/1.9,(uv.getY(i)-.5)*size/1.9);
  floor.rotation.x = -Math.PI/2;
  floor.receiveShadow = true;
  scene.add(floor);

  return camera => {
    reflection.update(camera,floor,fleet);
    floor.receiveShadow = !shadows.update();
    present(scene,camera);
  };
}
