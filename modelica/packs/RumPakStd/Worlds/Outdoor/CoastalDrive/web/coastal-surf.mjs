import * as T from './vendor/three.module.mjs';
import {motionTexture} from './breaker-motion.mjs';
import {shoreEast} from './terrain.mjs';
import {waterVertex, waterFragment, surfVertex, surfFragment, sprayVertex, sprayFragment} from './coastal-surf-shaders.mjs';

const sectionLength = 96;
const levels = [
  {water:[8,8], wash:[1,1], curl:[1,1]},
  {water:[32,22], wash:[24,12], curl:[32,16]},
  {water:[96,38], wash:[96,24], curl:[144,36]},
];

// Retain each band until the camera clears its outer threshold.
export function surfDetail(distance, previous) {
  if (distance < (previous === 2 ? 93 : 72)) return 2;
  if (distance < (previous > 0 ? 225 : 192)) return 1;
  return 0;
}

function grid([along,across], sheet=0) {
  const grid = new T.PlaneGeometry(1,1,along,across);
  const pos = grid.attributes.position;
  for (let i=0;i<pos.count;i++) pos.setXYZ(i,pos.getX(i)+.5,pos.getY(i)+.5,sheet);
  return grid;
}

function sprayGeometry(north) {
  const points = new Float32Array(sectionLength*9*3);
  let seed = 8309;
  function next() {
    seed = (1664525*seed+1013904223)>>>0;
    return seed/4294967296;
  }
  for(let i=0;i<points.length;i+=3) {
    points[i] = north+sectionLength*(i/points.length);
    points[i+1] = next();
    points[i+2] = next();
  }
  return new T.BufferGeometry().setAttribute('position',new T.BufferAttribute(points,3));
}

function oceanMaterial(uniforms,northRange,crossRange) {
  return new T.ShaderMaterial({uniforms:{...uniforms,northRange,crossRange:{value:new T.Vector2(...crossRange)}},
    vertexShader:waterVertex,fragmentShader:waterFragment,side:T.DoubleSide});
}

function shoreMaterial(uniforms,northRange,swash) {
  return new T.ShaderMaterial({uniforms:{...uniforms,northRange,swash:{value:swash}},
    vertexShader:surfVertex,fragmentShader:surfFragment,
    transparent:true,side:T.DoubleSide,forceSinglePass:true,depthWrite:false});
}

function makeSection(uniforms,material,north,seaGeometries) {
  const northRange={value:new T.Vector2(north,north+sectionLength)};
  const far = new T.Mesh(seaGeometries[0],oceanMaterial(uniforms,northRange,[26,830]));
  const water = new T.Mesh(seaGeometries[1],oceanMaterial(uniforms,northRange,[-2,26]));
  const curl = new T.Mesh(seaGeometries[2],shoreMaterial(uniforms,northRange,false));
  const wash = new T.Mesh(seaGeometries[2],shoreMaterial(uniforms,northRange,true));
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

export function coastalSurf(scene,layout,tiles,shore) {
  const start = Math.floor(Math.min(...tiles.map(tile=>-tile.maxZ))/sectionLength)*sectionLength;
  const end = Math.ceil(Math.max(...tiles.map(tile=>-tile.minZ))/sectionLength)*sectionLength;
  const time = {value:0};
  const motion = motionTexture(T);
  const shoreline = new T.DataTexture(Float32Array.from(shore.samples),shore.samples.length,1,T.RedFormat,T.FloatType);
  shoreline.needsUpdate=true;
  const coast={
    shoreline:{value:shoreline},shoreRange:{value:new T.Vector2(shore.start,shore.step)},
    tide:{value:layout.seaLevel},beachSlope:{value:layout.beachSlope}
  };
  const uniforms = {
    ...coast,tm:time,shoreWind:{value:.18},breakerMotion:{value:motion}
  };
  const spray = new T.ShaderMaterial({uniforms,vertexShader:sprayVertex,fragmentShader:sprayFragment,
    transparent:true,depthWrite:false});
  const offshore = grid([12,10]);
  const meshes = levels.map(({water,wash,curl})=>[grid(water),grid(wash,1),grid(curl)]);
  const sections = [];
  for (let north=start;north<end;north+=sectionLength) {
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
        const north = Math.min(section.north+sectionLength,Math.max(section.north,-z));
        const lateral = x-shoreEast(shore,north)+layout.seaLevel/layout.beachSlope;
        const distance = Math.hypot(lateral,-z-north,y-layout.seaLevel);
        section.group.visible = -z+830>=section.north && -z-830<=section.north+sectionLength;
        if (!section.group.visible) continue;
        const tier = surfDetail(distance,section.tier);
        counts[tier]++;
        if (tier === section.tier) continue;
        section.tier = tier;
        [section.water.geometry,section.wash.geometry,section.curl.geometry] = meshes[tier];
        section.curl.visible = section.wash.visible = tier>0;
        section.spray.visible = tier===2;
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
