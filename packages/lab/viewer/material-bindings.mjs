import {atmosphereOrder,nearTree,reflective,roomReceiver,roomSource,surfaceExposure,surfaceRoles,vehicleActor} from './generated/scene-projections.mjs';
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

// Project the closest active glTF luminaires into a bounded uniform buffer.
// A tile release removes its lights even when its neighbouring shell stays.
function roomLights(uniforms) {
  const sources=new Map(), ranked=[];
  const data=new Float32Array(16*8);
  uniforms.roomData={value:data};
  uniforms.roomCount={value:0};
  function attach(root) {
    const lights=root.userData?.roomLights;
    if(!lights?.length || sources.has(root))return;
    sources.set(root,lights.map(values=>({values,shelter:root.userData.roomShelter??0})));
    const release=()=>{
      sources.delete(root);
      root.removeEventListener('removed',release);
    };
    root.addEventListener('removed',release);
  }
  function update({x,y,z}) {
    ranked.length=0;
    for(const group of sources.values())for(const light of group){
      roomSource(light,x,y,z,...light.values,uniforms.sourceENU.value.z,light.shelter);
      if(light.radius>0)ranked.push(light);
    }
    ranked.sort((a,b)=>a.priority-b.priority);
    const count=uniforms.roomCount.value=Math.min(ranked.length,data.length/8);
    for(let i=0;i<count;i++){
      const src=ranked[i];
      data.set([src.x,src.y,src.z,src.radius,src.red,src.green,src.blue,0],i*8);
    }
  }
  return {attach,update};
}

function bindSurface(material,uniforms,detail,tree,room) {
  if(!material.isMeshStandardMaterial)return;
  const exposure=surfaceExposure(material);
  // The same Ground node can contain both survey lawn and paved primitives.
  // A blade already carries its local colour variation in the vertex buffer.
  if (material.userData.treeMotion===3) detail=undefined;
  else if (exposure===2) detail='grass';
  else if (exposure===1 && detail==='grass') detail=undefined;
  const coating=reflective(material) || Boolean(material.userData.closedWindow && material.emissiveMap);
  bindSurfaceProgram(material,{uniforms,detail,coating,tree,exposure,room});
  return coating || exposure;
}

export function viewMaterials(T, scene, level, signal) {
  const hasWater=Number.isFinite(level);
  let reflects=false, coated=false;
  const heights = new Float32Array(32*32);
  let wake, packed, release, effects;
  const incident = {image:{data:heights,width:32,height:32},version:0};
  const lamps = {count:0,data:new Float32Array(48)};
  const stands=new Map();
  let updateLamps;
  const uniforms = {
    opticalRange:{value:24000},lampData:{value:lamps.data},lampCount:{value:0},
    tide:{value:new T.Vector2()}, swell:{value:new T.Vector4()},
    sourceENU:{value:new T.Vector3(5,8,4).normalize()},
    waterWind:{value:new T.Vector2()}, treeTime:{value:0}, treeEye:{value:new T.Vector3()},
    viewTime:{value:0}, waterLevel:{value:level ?? 0}, hasWater:{value:hasWater},
    hasSky:{value:false}, skyMap:{value:null},
    depositState:{value:new T.Vector4()},
    seasonState:{value:new T.Vector4(0,0,0,10000)},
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
      if(mesh.userData?.roomLights)target?.rooms.attach(mesh);
      const flow=mesh.material?.userData?.waterFlow;
      if (flow || mesh.material?.name === 'Water' || mesh.material?.name === 'River surface') {
        if (target) {
          // A shared shader can cover several different survey masks.
          mesh.userData.surveyMaterialName ??= mesh.material.name;
          mesh.material = flow ? target.channel(flow) : target.surface;
          mesh.renderOrder = atmosphereOrder().water;
        } else if (!flow) mesh.material.visible = false;
        reflects=true;
        if (flow) return;
      }
      if (!mesh.isMesh || !mesh.material) return;
      for (const m of [mesh.material].flat()) {
        const level=m.userData?.treeDetail;
        const car=m.userData?.carDetail;
        if (mesh.isInstancedMesh && (level || car!=null) && !stands.has(mesh)) {
          stands.set(mesh,instanceBatch(mesh,level,car,T.Vector3));
          const resource=mesh.addEventListener ? mesh : mesh.instanceMatrix;
          resource.addEventListener('dispose',()=>stands.delete(mesh),{once:true});
        }
        if (!target) {
          if (m.isMeshStandardMaterial && reflective(m)) coated=true;
          continue;
        }
        const roles=tiled ? surfaceRoles(mesh,m) : undefined;
        const motion=(mesh.isInstancedMesh || m.userData.treeMotion===3) && (m.userData.treeMotion ?? roles?.treeMotion);
        const tree=motion && target.tree(mesh,m,motion);
        if (target.bound.has(m)) continue;
        target.bound.add(m);
        if (bindSurface(m,target.uniforms,roles?.detail,tree,roomReceiver(m))) coated=true;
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
      const film=earth.astronomy?.depositState?.value;
      if(film)uniforms.depositState.value.copy(film);
      else uniforms.depositState.value.set(0,0,0,0);
      const season=earth.astronomy?.seasonState?.value;
      if(season)uniforms.seasonState.value.copy(season);
      else uniforms.seasonState.value.set(0,0,0,10000);
      uniforms.hasSky.value = Boolean(map);
      uniforms.skyMap.value = map ?? null;
      uniforms.waterWind.value.set(earth.weather.east,earth.weather.north);
      uniforms.treeTime.value=earth.simulationTime ?? 0;
      uniforms.sourceENU.value.set(earth.sun.x,earth.sun.y,earth.sun.z);
      uniforms.opticalRange.value=earth.visibility ?? 24000;
    },
    draw(camera,time,webglActive=true) {
      if (camera) {
        uniforms.treeEye.value.copy(camera.position);
        effects?.rooms.update(camera.position);
        for (const update of stands.values()) update(camera.position);
      }
      updateLamps?.();
      effects?.glare(webglActive);
      uniforms.lampCount.value=lamps.count;
      if (effects) effects.horizon.visible = Boolean(hasWater && camera && camera.position.y < uniforms.waterLevel.value);
      if (!packed) uniforms.viewTime.value = time;
    }
  };
}

// Each level references the same glTF placement accessors. Keep those immutable
// and repack a batch only on a range crossing, for the visible and shadow passes.
function instanceBatch(mesh,level,car,Vector3) {
  const matrices=mesh.instanceMatrix, colors=mesh.instanceColor;
  mesh.instanceMatrix=matrices.clone();
  if (colors) mesh.instanceColor=colors.clone();
  const active=new Uint8Array(mesh.count).fill(1);
  const source=matrices.array, detailed=level==='near', actor={};
  // Bound the original roots, not the compacted draw buffer. If even the
  // closest point is distant, the whole stand keeps its far representation.
  const low=new Vector3(Infinity,Infinity,Infinity), high=new Vector3(-Infinity,-Infinity,-Infinity);
  const point=new Vector3();
  for (let i=0;i<active.length;i++) {
    point.fromArray(source,i*16+12);
    low.min(point);
    high.max(point);
  }
  let distant=false;
  return ({x,y,z})=>{
    point.set(x,y,z).max(low).min(high);
    const far=car==null ? nearTree(x,y,z,point.x,point.y,point.z)===0
      : vehicleActor(actor,0,x,y,z,point.x,point.y,point.z,0,0).level===2;
    if (far && distant) return;
    distant=far;
    let dirty=false;
    for (let i=0;i<active.length;i++) {
      const p=i*16+12;
      const coverage=car==null ? nearTree(x,y,z,source[p],source[p+1],source[p+2]) : null;
      // A WebGPU crossfade needs each root pose, even for large static batches.
      const show=car!=null ? Number(vehicleActor(actor,0,x,y,z,source[p],source[p+1],source[p+2],0,0).level===car)
        : coverage>0 && coverage<1 ? 2 : Number(detailed ? coverage>0 : coverage<1);
      if (show===active[i]) continue;
      active[i]=show;
      dirty=true;
    }
    if (!dirty) return;
    mesh.count=0;
    if (level) mesh.userData.treeTransition=active.includes(2);
    for (let i=0;i<active.length;i++) {
      if (!active[i]) continue;
      mesh.instanceMatrix.copyAt(mesh.count,matrices,i);
      if (colors) mesh.instanceColor.copyAt(mesh.count,colors,i);
      mesh.count++;
    }
    mesh.instanceMatrix.needsUpdate=true;
    if (colors) mesh.instanceColor.needsUpdate=true;
    mesh.boundingSphere=mesh.boundingBox=null;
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
  function sheet(name,bindings){
    return new T.ShaderMaterial({
      name,uniforms:bindings,side:T.DoubleSide,transparent:true,toneMapped:false,forceSinglePass:true,
      vertexShader:threeMaterials.WaterSurfaceVertexStage,
      fragmentShader:threeMaterials.WaterSurfaceFragmentStage,
    });
  }
  const surface=sheet('Water',{...uniforms,waterFlow:{value:new T.Vector4(0,0,0,0)}});
  const channels=new Map();
  function channel(flow){
    const key=flow.join(',');
    if(!channels.has(key)){
      // Survey meshes already have elevations and finite banks. A moving
      // ocean grid and its hull release must never displace these vertices.
      channels.set(key,sheet('Channel',{...uniforms,tide:{value:new T.Vector2()},
        hullBasis:{value:new T.Vector4(0,0,0,0)},waterFlow:{value:new T.Vector4().fromArray(flow)}}));
      channels.get(key).userData.sharedSurface=true;
    }
    return channels.get(key);
  }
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
    for(const material of channels.values())material.dispose();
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
  // Both passes use the same per-instance deformation, including leaf cutouts.
  const forest=new WeakMap();
  function tree(mesh,material,role) {
    if (!forest.has(material)) {
      const detail=material.userData.treeDetail;
      const pose={treeTime:uniforms.treeTime,treeWind:uniforms.waterWind,treeEye:uniforms.treeEye,
        seasonState:uniforms.seasonState,depositState:uniforms.depositState,
        treeMotion:{value:role},treeDetail:{value:detail==='near' ? 1 : detail==='far' ? -1 : 0}};
      const depth=new T.MeshDepthMaterial({depthPacking:T.RGBADepthPacking,
        map:material.map,alphaTest:material.alphaTest,side:material.side});
      depth.onBeforeCompile=shader=>threeMaterials.bindTreeMotion(shader,pose);
      depth.customProgramCacheKey=()=> 'landscape-tree-depth';
      material.addEventListener('dispose',()=>depth.dispose());
      forest.set(material,{depth,pose});
    }
    const {depth,pose}=forest.get(material);
    mesh.customDepthMaterial=depth;
    return pose;
  }
  return {surface,channel,horizon,glare,release,tree,rooms:roomLights(uniforms),uniforms,host:scene,Object3D:T.Object3D,bound:new WeakSet()};
}
