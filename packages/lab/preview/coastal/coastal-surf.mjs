import * as T from './vendor/three.module.mjs';
import {motionTexture} from './breaker-motion.mjs';
import display from './coastal.json' with {type:'json'};
import {programs,ShoreIndex,ShoreLine,Section,Resolution,DropSeed} from './generated/coastal-view.mjs';

const {surf,sectionLength,farRange,nearRange,nearExit,middleRange,middleExit} = display;

export function shoreEast({samples,start,step},north,tide=0,beachSlope=1) {
  const {lower,fraction}=ShoreIndex({north,south:start,spacing:step,last:samples.length-1});
  return ShoreLine({firstEast:samples[lower],secondEast:samples[lower+1],fraction,tide,beachSlope}).east;
}

function grid([along,across]) {
  return new T.PlaneGeometry(1,1,along,across).translate(.5,.5,0);
}

function sprayGeometry(first) {
  const count=surf.drops,points=new Float32Array(count*3);
  let state=surf.seed;
  for(let index=0;index<count;index++) {
    const drop=DropSeed({first,index,count,length_m:sectionLength,state});
    points[3*index]=drop.north;
    points[3*index+1]=drop.phase;
    points[3*index+2]=drop.seed;
    state=drop.nextState;
  }
  return new T.BufferGeometry().setAttribute('position',new T.BufferAttribute(points,3));
}

function oceanMaterial(uniforms,northRange,crossRange) {
  return new T.ShaderMaterial({uniforms:{...uniforms,northRange,crossRange:{value:new T.Vector2(...crossRange)}},
    ...programs.water,side:T.DoubleSide});
}

function shoreMaterial(uniforms,northRange,program) {
  return new T.ShaderMaterial({uniforms:{...uniforms,northRange},
    ...program,
    transparent:true,side:T.DoubleSide,forceSinglePass:true,depthWrite:false});
}

function makeSection(uniforms,material,north,seaGeometries) {
  const northRange={value:new T.Vector2(north,north+sectionLength)};
  const far = new T.Mesh(seaGeometries[0],oceanMaterial(uniforms,northRange,[surf.outerEdge,farRange]));
  const water = new T.Mesh(seaGeometries[1],oceanMaterial(uniforms,northRange,[surf.innerEdge,surf.outerEdge]));
  const curl = new T.Mesh(seaGeometries[2],shoreMaterial(uniforms,northRange,programs.breaker));
  const wash = new T.Mesh(seaGeometries[2],shoreMaterial(uniforms,northRange,programs.wash));
  const spray = new T.Points(sprayGeometry(north),material);
  const group = new T.Group();
  for (const mesh of [far,water,curl,wash,spray]) mesh.frustumCulled=false;
  group.name = 'Coastal surf';
  wash.renderOrder=3;
  curl.renderOrder=4;
  spray.renderOrder=5;
  group.add(far,water,curl,wash,spray);
  return {group,north,far,water,curl,wash,spray,tier:-1};
}

export function coastalSurf(scene,layout,shore) {
  const time = {value:0};
  const motion = motionTexture(T);
  const shoreline = new T.DataTexture(Float32Array.from(shore.samples),shore.samples.length,1,T.RedFormat,T.FloatType);
  shoreline.needsUpdate=true;
  const coast={
    shoreline:{value:shoreline},shoreRange:{value:new T.Vector2(shore.start,shore.step)},
    tide:{value:layout.seaLevel},beachSlope:{value:layout.beachSlope}
  };
  const uniforms = {
    ...coast,tm:time,breakerMotion:{value:motion},
    span:{value:display.breakerSpan},swell:{value:display.swell},windChop:{value:display.windChop}
  };
  const spray = new T.ShaderMaterial({uniforms,...programs.spray,
    transparent:true,depthWrite:false});
  const offshore = grid(surf.offshore);
  const meshes = surf.water.map((water,i)=>[grid(water),grid(surf.wash[i]),grid(surf.curl[i])]);
  const sections = [];
  for (let north=surf.south;north<surf.north;north+=sectionLength) {
    const section = makeSection(uniforms,spray,north,[offshore,...meshes[0]]);
    sections.push(section);
    scene.add(section.group);
  }
  return {
    coast,
    update(camera,seconds) {
      time.value=seconds;
      const counts=[0,0,0], {x,y,z}=camera.position;
      for (const section of sections) {
        const {station,visible}=Section({north:-z,first:section.north,length_m:sectionLength,horizon:farRange});
        section.group.visible=Boolean(visible);
        if (!section.group.visible) continue;
        const {tier,foam,spray}=Resolution({east:x,north:-z,up:y,station,tide:layout.seaLevel,
          shore:shoreEast(shore,station,layout.seaLevel,layout.beachSlope),
          previous:section.tier,nearRange,nearExit,middleRange,middleExit});
        counts[tier]++;
        if (tier === section.tier) continue;
        section.tier = tier;
        [section.water.geometry,section.wash.geometry,section.curl.geometry] = meshes[tier];
        section.curl.visible=section.wash.visible=Boolean(foam);
        section.spray.visible=Boolean(spray);
      }
      return counts;
    },
    dispose() {
      for (const {group,far,water,curl,wash,spray:points} of sections) {
        scene.remove(group);
        for (const mesh of [far,water,curl,wash]) mesh.material.dispose();
        points.geometry.dispose();
      }
      for (const geometry of [offshore,...meshes.flat()]) geometry.dispose();
      spray.dispose();
      motion.dispose();
      shoreline.dispose();
    }
  };
}
