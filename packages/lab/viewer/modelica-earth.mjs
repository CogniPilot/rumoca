import {reflective} from './generated/scene-projections.mjs';
import {sceneKit as T} from './frames.mjs';
import {solarProjection} from './earth-flare.mjs';
import {oceanVaporTexture,shelterFloats,writeShelters} from './modelica-sky.mjs';

// Auxiliary cameras sample the last published atmosphere for this scene.
const published = new WeakMap();
export const sceneAtmosphere = scene => published.get(scene);

export async function loadEarthShader(signal, names=['earth', 'EarthView']) {
  const shaders = await Promise.all(names.map(async name=>{
    const response = await fetch(new URL('./assets/modelica-render/'+name+'.wgsl',import.meta.url), {signal});
    if (!response.ok) throw Error('Unable to load the Modelica Earth shader '+name);
    return response.text();
  }));
  return shaders.join('\n');
}

// EarthView.wgsl reserves five boxes in its base frame and appends up to
// fourteen more. A single vehicle continues to upload just the base frame.
const baseFloats=64*4, baseVolumes=5, extraVolumes=14, volumeFloats=24;
const fleetFloats=baseFloats+extraVolumes*volumeFloats;
const baseBeams=4, extraBeams=2, beamFloats=12;
const beamEnd=fleetFloats+extraBeams*beamFloats, frameFloats=beamEnd+shelterFloats;

// Packed EarthFrame is shared by the Bevy and WebGPU adapters. All celestial
// directions are ENU, while lamps and instances keep their world transforms.
export function earthFrame() {
  const data = new Float32Array(frameFloats), base=data.subarray(0,baseFloats);
  const fleet = data.subarray(0,fleetFloats);
  const beams=data.subarray(0,beamEnd), shelters=data.subarray(beamEnd);
  const inverse = new T.Matrix4(), origin = new T.Vector3(), direction = new T.Vector3();
  const frustum=new T.Frustum(), unitBox=new T.Sphere(new T.Vector3(),Math.sqrt(3)/2);
  const bounds=new T.Sphere();
  function collect(scene, camera) {
    let beams=scene.userData.beams?.count ?? 0, volumes=0;
    let culling=false;
    if (beams) data.set(scene.userData.beams.data,72);
    scene.traverseVisible(object=>{
      if (!camera.layers.test(object.layers)) return;
      const flood=object.isPointLight && object.userData.earthBeam;
      if ((object.isSpotLight || flood) && object.intensity > 0 && beams<baseBeams+extraBeams) {
        const i=beams<baseBeams ? 72+beamFloats*beams : fleetFloats+beamFloats*(beams-baseBeams);
        beams++;
        object.getWorldPosition(origin).toArray(data,i);
        data[i+3]=object.distance||50000;
        if(flood) {
          data.fill(0,i+4,i+7);
          data[i+7]=data[i+11]=-1;
        } else {
          object.target.getWorldPosition(direction).sub(origin).normalize().toArray(data,i+4);
          data[i+7]=Math.cos(object.angle);
          data[i+11]=Math.cos(object.angle*(1-object.penumbra));
        }
        object.color.toArray(data,i+8);
        for(let j=i+8;j<i+11;j++) data[j]*=object.intensity;
      }
      if (object.userData.flightVolume && volumes<baseVolumes+extraVolumes) {
        if (object.userData.fleetVolume) {
          if (!culling) {
            frustum.setFromProjectionMatrix(inverse.multiplyMatrices(camera.projectionMatrix,camera.matrixWorldInverse));
            culling=true;
          }
          if (!frustum.intersectsSphere(bounds.copy(unitBox).applyMatrix4(object.matrixWorld))) return;
        }
        const i=volumes<baseVolumes ? 120+volumeFloats*volumes : baseFloats+volumeFloats*(volumes-baseVolumes);
        volumes++;
        inverse.copy(object.matrixWorld).invert().toArray(data,i);
        const u=object.userData.flightVolume===true ? object.material.uniforms : object.userData.flightVolume;
        data.set([u.kind.value,u.strength.value,u.time.value,u.floorY.value,u.waterImpact.value],i+16);
        origin.copy(camera.position).applyMatrix4(inverse).toArray(data,i+21);
      }
    });
    data[30]=beams;
    data[31]=volumes;
  }
  return (scene,camera,frame,width,height)=>{
    const {astronomy:u,observer,weather={},clouds={},sun}=frame;
    base.fill(0);
    camera.position.toArray(data);
    data[3]=u?.skyClock.value??(frame.simulationTime??0)%120;
    if(sun) sun.toArray(data,4);
    else data.set([0,0,1],4);
    data[7]=Number(!!frame.earth);
    const moon=u?.moonDir.value;
    if(moon) {
      direction.copy(moon).normalize().toArray(data,8);
      data[11]=moon.length();
    }
    data.set([clouds.cover??weather.low??0,weather.middle??0,weather.high??0,clouds.strength??0],12);
    data.set([clouds.limits?.x??1050,clouds.limits?.y??2300,u?.starAltitude.value??0,u?.starHaze.value??0],16);
    data.set([Number(!!frame.yUp),Number(!!observer?.catalog),Number(!!u?.haveStars.value),clouds.detail??1],20);
    data.set([frame.visibility??24000,weather.east??0,weather.north??0,frame.moonlight??0],24);
    clouds.travel?.toArray(data,28);
    for(let i=0;i<3;i++){
      if(observer?.rotation) data.set(observer.rotation.subarray(3*i,3*i+3),32+4*i);
      else data[32+5*i]=1;
    }
    if(observer?.planets)data.set(observer.planets,44);
    collect(scene,camera);
    data.set([weather.rain??0,weather.snow??0,weather.hail??0,frame.simulationTime??0],240);
    u?.lightning.value.toArray(data,244);
    solarProjection(camera,sun,frame.yUp,height,direction);
    data[246]=direction.x;
    data[247]=direction.y;
    data[251]=Number(!!frame.waves && frame.eyeHeight<0);
    data.set([width,height,0,direction.z],252);
    data[35]=writeShelters(shelters,camera,weather,frame.shelters);
    if(data[35])return data;
    if(data[30]>baseBeams)return beams;
    return data[31]>baseVolumes ? fleet : base;
  };
}

function lampCamera() {
  const lens = new T.Matrix4(), data = new Float32Array(25);
  return (scene,camera,frame,width,height)=>{
    if(!scene.userData.groundLights || !frame.observer?.projectLights || !frame.sun) return;
    lens.multiplyMatrices(camera.projectionMatrix,camera.matrixWorldInverse).toArray(data);
    camera.position.toArray(data,16);
    data.set([frame.simulationTime??0,frame.sun.z,frame.visibility??24000,
      width,height,scene.userData.lightScale??1],19);
    return data;
  };
}

export function lampProjection() {
  const pack=lampCamera();
  return (scene,camera,frame,width,height)=>{
    const data=pack(scene,camera,frame,width,height);
    return data && frame.observer.projectLights(scene.userData.groundLights,data);
  };
}

export async function earthBindings(device,pipeline,signal,index=2) {
  const pack=earthFrame(), vapor=oceanVaporTexture(device);
  const uniform=device.createBuffer({size:frameFloats*4,usage:GPUBufferUsage.UNIFORM|GPUBufferUsage.COPY_DST});
  const usage=GPUTextureUsage.TEXTURE_BINDING|GPUTextureUsage.COPY_DST;
  const diffuse=device.createTexture({size:[192,96],format:'rgba8unorm',usage:usage|GPUTextureUsage.RENDER_ATTACHMENT});
  const repeat=device.createSampler({minFilter:'linear',magFilter:'linear',addressModeU:'repeat',
    addressModeV:'repeat',addressModeW:'repeat'});
  const latitude=device.createSampler({minFilter:'linear',magFilter:'linear',addressModeU:'repeat'});
  const lens=lampCamera();
  let atlas, catalog, records, volume, group, lamps, cpu, capacity=0;
  return (encoder,scene,camera,frame,width,height)=>{
    published.set(scene,frame);
    const values=pack(scene,camera,frame,width,height);
    const data=lens(scene,camera,frame,width,height);
    const grid=data && frame.observer.projectLights(scene.userData.groundLights,data);
    const rows=(grid?.byteLength??0)/8192;
    values[254]=rows;
    if(!cpu || capacity<rows) {
      capacity=rows===0?0:Math.min(4096,2**Math.ceil(Math.log2(rows)));
      cpu?.destroy();
      cpu=device.createTexture({size:capacity?[512,capacity]:[1,1],format:'rgba32uint',usage});
    }
    if(rows) device.queue.writeTexture({texture:cpu},grid,{bytesPerRow:8192},[512,rows]);
    const texture=cpu;
    if(lamps!==texture){lamps=texture; group=undefined;}
    device.queue.writeBuffer(uniform,0,values);
    const image=frame.astronomy?.starAtlas.value.image;
    if (atlas!==image && frame.astronomy?.haveStars.value) {
      atlas=image;
      device.queue.copyExternalImageToTexture({source:image},{texture:diffuse},[192,96]);
    }
    const source=frame.observer?.catalog;
    if(!records || source!==catalog){
      catalog=source;
      const size=[source?.width??1,source?.height??1];
      records?.destroy();
      records=device.createTexture({size,format:'rgba32uint',usage});
      device.queue.writeTexture({texture:records},source?.data??new Uint32Array(4),{bytesPerRow:size[0]*16},size);
      group=undefined;
    }
    const view=vapor(frame.clouds?.volume);
    if (volume!==view || !group) {
      volume=view;
      group=device.createBindGroup({layout:pipeline.getBindGroupLayout(index),
        entries:[{buffer:uniform},volume,repeat,diffuse.createView(),latitude,records.createView(),lamps.createView()]
          .map((resource,binding)=>({resource,binding}))});
    }
    return group;
  };
}

// The ray and raster records bracket emissive RGB with glTF finish factors.
export function writeSurface(row,start,material) {
  row[start-1]=material.metalness ?? 0;
  row[start+3]=reflective(material) ? (material.roughness ?? 1) : -1;
  const color=material.emissive;
  const power=material.emissiveIntensity ?? 1;
  row[start]=(color?.r??0)*power;
  row[start+1]=(color?.g??0)*power;
  row[start+2]=(color?.b??0)*power;
}
