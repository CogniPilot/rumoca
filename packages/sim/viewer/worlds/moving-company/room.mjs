import * as T from '../../vendor/three.module.mjs';
import {lightStudio} from './surfaces.mjs';
import {tileFloor} from './floor.mjs';
import {stairs} from './stairs.mjs';
import {robotFinish} from './finishes.mjs';
import {cartons} from './carton.mjs';

function addRobot(scene, layout, robot,optional) {
  for(const part of robot.children){
    const level=part.userData.level;
    part.visible=(level===0||level===1)&&(!part.userData.optional||optional);
    part.layers.set(level===0?0:1);
    part.castShadow=level===1;
    part.receiveShadow=true;
    part.material.envMapIntensity=.84;
  }
  const [x,y] = layout.approach;
  robot.position.set(x,0,-y);
  scene.add(robot);
}

export function buildRoom(scene, renderer, layout, robot, stock, optional) {
  scene.background = new T.Color(0xf6f8fb);
  scene.fog = new T.Fog(0xf6f8fb, layout.turns?19:11, 36);
  const sun=lightStudio(scene, renderer);
  const shade=stairs(scene, layout, stock);
  const parcel=cartons(scene,stock,1).add(layout);
  for(const material of new Set(robot.children.map(part=>part.material)))robotFinish(material,stock.enamel);
  addRobot(scene, layout, robot, optional);
  return {draw:tileFloor(scene, renderer, layout, sun, stock),parcel,shade};
}
