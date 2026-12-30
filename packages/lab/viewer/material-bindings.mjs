import {reflective,surfaceRoles} from './generated/scene-projections.mjs';
// Bind scene attributes, texture samples and coordinate frames to the generated
// materials. Keep the same ENU and linear-light interface as the native host.
import {bindSurfaceProgram,threeMaterials} from './surface-appearance.mjs';
import {labRuntime} from './modelica-gltf.mjs';
import {bindRoadLights} from './vehicle-lights.mjs';
import {lampGlare} from './lamp-glare.mjs';
import {bowSpray} from './water-release.mjs';
import vehicleBeams from './vehicle-beams.json' with {type:'json'};

// Pack the same three vec4 values per lamp as EarthView. Body coordinates
// are forward, port and up. The catalog scene uses X forward and Y up.
function bindBeams(T, body, read, lenses, target) {
  const position = new T.Vector3(), direction = new T.Vector3();
  let project = T.native?.beamPose;
  if (!project) labRuntime().then(runtime => { project = runtime.beamPose; });
  const beams = lenses.map(spec => {
    const tint = new T.Color(Number.parseInt(spec.color,16));
    const inputs = new Float64Array([spec.azimuth,spec.dip,0,0,spec.angle,spec.core,0,
      spec.intensity,tint.r,tint.g,tint.b]);
    const projected = new Float32Array(8);
    return {...spec, inputs, projected, intensityRGB:projected.subarray(5),
      mount: new T.Vector3(spec.forward,spec.up,-spec.left)};
  });
  return () => {
    target.count = 0;
    if (!body.visible || !project) return;
    body.updateWorldMatrix(true,false);
    for (const lamp of beams) {
      const power = read(lamp.power);
      if (!(power > 0) || target.count >= 4) continue;
      const {inputs,projected} = lamp;
      const pan = lamp.panOutput && read(lamp.panOutput) || 0;
      const tilt = lamp.tiltOutput && read(lamp.tiltOutput) || 0;
      if (inputs[2] !== pan || inputs[3] !== tilt || inputs[6] !== power) {
        inputs[2] = pan;
        inputs[3] = tilt;
        inputs[6] = power;
        project(inputs, projected);
      }
      const offset = 12 * target.count++;
      const data = target.data;
      position.copy(lamp.mount).applyMatrix4(body.matrixWorld).toArray(data,offset);
      data[offset+3] = lamp.distance;
      direction.set(projected[0],projected[2],-projected[1])
        .transformDirection(body.matrixWorld).toArray(data,offset+4);
      data[offset+7] = projected[3];
      data.set(lamp.intensityRGB,offset+8);
      data[offset+11] = projected[4];
    }
  };
}

function bindSurface(material,uniforms,detail) {
  if(!material.isMeshStandardMaterial)return;
  const coating=reflective(material);
  bindSurfaceProgram(material,{uniforms,detail,coating});
  return coating;
}

export function viewMaterials(T, scene, level, signal) {
  const hasWater=Number.isFinite(level);
  let reflects=false, coated=false;
  const heights = new Float32Array(32*32);
  let wake, packed, release, effects;
  const incident = {image:{data:heights,width:32,height:32},version:0};
  const lamps = {count:0,data:new Float32Array(48)};
  let updateLamps;
  const uniforms = {
    opticalRange:{value:24000},lampData:{value:lamps.data},lampCount:{value:0},
    tide:{value:new T.Vector2()}, swell:{value:new T.Vector4()},
    sourceENU:{value:new T.Vector3(5,8,4).normalize()},
    waterWind:{value:new T.Vector2()}, viewTime:{value:0}, waterLevel:{value:level ?? 0}, hasWater:{value:hasWater},
    hasSky:{value:false}, skyMap:{value:null},
  };
  function enableWebGL(three,host,scope=signal) {
    if (scope.aborted || effects?.host === host) return;
    effects=mountWebGL(three,host,uniforms,lamps,incident,scope);
    effects.release(release);
    scope.addEventListener('abort',()=>{if (effects?.host===host) effects=undefined;},{once:true});
  }
  if (T.WebGLRenderer) enableWebGL(T,scene);
  function apply(root, tiled=false) {
    const target=effects && root instanceof effects.Object3D ? effects : null;
    root.traverse(mesh => {
      if (mesh.material?.name === 'Water' || mesh.material?.name === 'River surface') {
        if (target) mesh.material = target.surface;
        else mesh.material.visible = false;
        reflects=true;
      }
      if (!mesh.isMesh || !mesh.material) return;
      for (const m of [mesh.material].flat()) {
        if (!target) {
          if (m.isMeshStandardMaterial && reflective(m)) coated=true;
          continue;
        }
        if (target.bound.has(m)) continue;
        target.bound.add(m);
        if (bindSurface(m,target.uniforms,tiled ? surfaceRoles(mesh,m).detail : undefined)) coated=true;
      }
    });
  }
  return {
    apply,enableWebGL,
    get reflects() { return reflects; },
    get needsSkyMap() { return reflects || coated; },
    water:hasWater,
    get waterFrame() {
      return {tide:uniforms.waterLevel.value, spacing:uniforms.tide.value.y, swell:uniforms.swell.value,
        incident, wake, wind:uniforms.waterWind.value, packed, release, time:uniforms.viewTime.value};
    },
    bindLights({entity,body},read,scope,redraw) {
      const road = bindRoadLights({entity,body},read,scope,redraw,uniforms.sourceENU.value);
      if (road) {
        updateLamps = road;
        scope.addEventListener('abort',()=>{ updateLamps=undefined; },{once:true});
        return;
      }
      const specs = vehicleBeams.filter(v=>v.kind==='beam' && (v.entity==='RumPakStd.'+entity.id || v.entity===entity.id));
      if (!specs.length) return;
      updateLamps = bindBeams(T,body,read,specs,lamps);
      scene.userData.beams = lamps;
      scope.addEventListener('abort',()=>{
        updateLamps=undefined;
        lamps.count=0;
        delete scene.userData.beams;
        uniforms.lampCount.value=0;
      },{once:true});
    },
    setSurface(data,time=0) {
      const size = data?.length ?? 0;
      if (!size && !packed) return;
      const gridEnd = heights.length+6;
      const wakeEnd = gridEnd+3+14*6;
      const hasRelease = size === wakeEnd+48+48*4;
      if (size && !hasRelease && size !== gridEnd && size !== wakeEnd) throw Error('Invalid wave grid');
      packed = size ? data : undefined;
      if (packed) {
        uniforms.tide.value.set(data[0],data[1]);
        uniforms.swell.value.set(data[2],data[3],data[4],data[5]);
        heights.set(data.subarray(6,gridEnd));
      } else {
        uniforms.tide.value.set(level ?? 0,0);
        uniforms.swell.value.set(0,0,0,0);
        heights.fill(0);
      }
      uniforms.viewTime.value = time;
      uniforms.waterLevel.value = uniforms.tide.value.x;
      wake = packed?.subarray(gridEnd,wakeEnd);
      incident.version++;
      release = hasRelease ? data.subarray(wakeEnd) : undefined;
      effects?.release(release);
    },
    setWeather(earth,map=earth?.astronomy?.skyMap?.value) {
      uniforms.hasSky.value = Boolean(map);
      uniforms.skyMap.value = map ?? null;
      uniforms.waterWind.value.set(earth.weather.east,earth.weather.north);
      uniforms.sourceENU.value.set(earth.sun.x,earth.sun.y,earth.sun.z);
      uniforms.opticalRange.value=earth.visibility ?? 24000;
    },
    draw(camera,time,webglActive=true) {
      updateLamps?.();
      effects?.glare(webglActive);
      uniforms.lampCount.value=lamps.count;
      if (effects) effects.horizon.visible = hasWater && camera.position.y < uniforms.waterLevel.value;
      if (!packed) uniforms.viewTime.value = time;
    }
  };
}

function mountWebGL(T,scene,shared,lamps,grid,signal) {
  const texture=new T.DataTexture(grid.image.data,grid.image.width,grid.image.height,T.RedFormat,T.FloatType);
  const uniforms={...shared,incident:{value:texture},
    hullBasis:{value:new T.Vector4(0,0,0,0)}, hullMotion:{value:new T.Vector4(0,0,0,0)},
    stems:{value:new Float32Array(8)}, sterns:{value:new Float32Array(8)},
    tracks:{value:new Float32Array(48*4)}, jets:{value:new Float32Array(4*6)}};
  const spray=uniforms.hasWater.value ? bowSpray(T,scene,uniforms,signal) : null;
  const glare = lampGlare(T,scene,lamps,uniforms.sourceENU,signal);
  const surface = new T.ShaderMaterial({
    name:'Water', uniforms, side:T.DoubleSide, transparent:true, toneMapped:false,
    vertexShader:threeMaterials.WaterSurfaceVertexStage,
    fragmentShader:threeMaterials.WaterSurfaceFragmentStage,
  });
  surface.forceSinglePass = true;
  const horizon = new T.Mesh(new T.PlaneGeometry(2,2),new T.ShaderMaterial({
    uniforms,depthWrite:false,toneMapped:false,
    vertexShader:threeMaterials.WaterHorizonVertexStage,
    fragmentShader:threeMaterials.WaterHorizonFragmentStage,
  }));
  horizon.frustumCulled = horizon.visible = false;
  horizon.renderOrder = 1000;
  scene.add(horizon);
  signal.addEventListener('abort', () => {
    scene.remove(horizon);
    horizon.geometry.dispose();
    horizon.material.dispose();
    texture.dispose();
    surface.dispose();
  },{once:true});
  function release(data) {
    texture.needsUpdate=true;
    if (data) {
      uniforms.hullBasis.value.fromArray(data);
      uniforms.hullMotion.value.fromArray(data,4);
      uniforms.stems.value.set(data.subarray(8,16));
      uniforms.sterns.value.set(data.subarray(16,24));
      uniforms.jets.value.set(data.subarray(24,48));
      uniforms.tracks.value.set(data.subarray(48));
    } else {
      uniforms.hullBasis.value.set(0,0,0,0);
      uniforms.hullMotion.value.set(0,0,0,0);
      for (const key of ['stems','sterns','tracks','jets']) uniforms[key].value.fill(0);
    }
    if (spray) spray.visible=Boolean(data) && uniforms.hullMotion.value.w>0;
  }
  return {surface,horizon,glare,release,uniforms,host:scene,Object3D:T.Object3D,bound:new WeakSet()};
}
