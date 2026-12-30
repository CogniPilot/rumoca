import * as T from '../../vendor/three.module.mjs';
import {lightStudio,rounded,surface} from './surfaces.mjs';
import {tileFloor} from './floor.mjs';
import {bindMovingStep,RobotPart} from '../../generated/moving-materials.mjs';
import {coat,robotFinish,tread} from './finishes.mjs';
import {cartons} from './carton.mjs';

function addRobot(scene, layout, robot,optional) {
  for(const part of robot.children){
    const spec=RobotPart({level:part.userData.level,optional:Number(!!part.userData.optional),accessories:Number(optional)});
    part.visible=!!spec.visible;
    part.layers.set(spec.layer);
    part.castShadow=!!spec.shadow;
    part.receiveShadow=true;
    part.material.envMapIntensity=spec.intensity;
  }
  const [x,y] = layout.approach;
  robot.position.set(x,0,-y);
  scene.add(robot);
}

export function buildRoom(scene, renderer, layout, robot, stock, optional) {
  scene.background = new T.Color(0xf6f8fb);
  scene.fog = new T.Fog(0xf6f8fb, layout.turns?19:11, 36);
  const sun=lightStudio(scene, renderer);
  const parcel=cartons(scene,stock,1).add(layout);
  const {halfEast,halfNorth}=parcel.position;
  const shade={value:1}, footprint={value:new T.Vector4(...layout.pickup,halfEast,halfNorth)};
  let first;
  for(const [i,row] of layout.solids.entries()) {
    const {dx,dy,isPad}=layout.path[i], t=tread(stock,layout,i);
    first??=t;
    const material=surface({color:0xf6f6f5,roughness:.56,envMapIntensity:.43},{
      contactShade:shade, parcel:footprint, riser:{value:layout.rise}, direction:{value:new T.Vector2(dx,dy)},
      tread:{value:new T.Vector4(t.startAt,t.endAt,t.top,t.halfAcross)},
      isLanding:{value:Number(isPad)},isTop:{value:Number(row===layout.landing)},
    },bindMovingStep);
    coat(material,stock,t.finishRow);
    const step=rounded(t.width,t.height,t.depth,t.bevel,material);
    step.position.set(row[0],row[2],-row[1]);
    step.layers.enable(1);
    scene.add(step);
  }
  for(const material of new Set(robot.children.map(part=>part.material)))robotFinish(material,stock.enamel);
  addRobot(scene, layout, robot, optional);
  return {draw:tileFloor(scene, renderer, layout, sun, stock),parcel,shade,first};
}
