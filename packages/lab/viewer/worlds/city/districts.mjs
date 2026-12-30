import {tileBlend} from '../../surface-appearance.mjs';
import {districtRuntime} from '../../district-runtime.mjs';
import {sceneKit as T, Box3, Frustum, Matrix4, TextureLoader, Vector3} from '../../frames.mjs';
import {modelBytes, modelLoader} from '../../library-model.mjs';
import {footprint, groundTrack, streamTiles} from '../../world-tile-streaming.mjs';
import {streetPose, streetProgress, vehicleActor, tileEnvelope, tileObstacle, tileProfile} from '../../generated/scene-projections.mjs';
import {streetWalkerJoint, streetWalkerLook, streetWalkerFabric} from '../../generated/scene-projections.mjs';
import {wardrobe} from '../../gui-launcher.mjs';
import {mountTurf} from '../../scenery-turf.mjs';

export function release(root) {
  const resources = new Set();
  root.traverse(node => {
    if (!node.isMesh) return;
    resources.add(node.geometry);
    if (node.isInstancedMesh) node.dispose();
    for (const material of [node.material].flat()) {
      if(material.userData?.sharedSurface)continue;
      resources.add(material);
      for (const value of Object.values(material)) if (value?.isTexture) resources.add(value);
    }
  });
  root.removeFromParent();
  for (const item of resources) item.dispose();
}

// Shared neutral bind positions are fitted once per garment, never per frame.
function fittedSurface(source,name,outfit,jaw,body) {
  const geometry=source.clone(), {position,normal}=geometry.attributes;
  const hidden=name===wardrobe.skinMaterial && new Uint8Array(position.count), point={};
  const cloth=Number(wardrobe.shirts.includes(name) || name==='clothing_jeans');
  const iris=Number(name===wardrobe.eyeMaterial);
  const ocular=Number(!!iris || name==='Eye' || name==='Cornea');
  const lash=Number(name==='Eyelashes');
  for(let i=0;i<position.count;i++){
    streetWalkerFabric(point,position.getX(i),position.getY(i),position.getZ(i),
      normal.getX(i),normal.getY(i),normal.getZ(i),outfit,cloth,ocular,iris,lash,jaw,body);
    if(hidden)hidden[i]=point.covered;
    position.setXYZ(i,point.fx,point.fy,point.fz);
  }
  if(hidden){
    const indices=geometry.index.array, keep=[];
    for(let i=0;i<indices.length;i+=3){
      const a=indices[i],b=indices[i+1],c=indices[i+2];
      if(!hidden[a]||!hidden[b]||!hidden[c])keep.push(a,b,c);
    }
    geometry.setIndex(keep);
  }
  geometry.computeVertexNormals();
  return geometry;
}

function pedestrian(person,signal) {
  const variants=new Map(), skeletons=new Set(), joint={};
  person.traverse(node=>{
    if(!node.isSkinnedMesh)return;
    node.geometry.computeVertexNormals();
    node.material.flatShading=false;
    node.frustumCulled=false;
  });
  signal.addEventListener('abort',()=>{
    for(const item of variants.values())item.dispose();
    for(const rig of skeletons)rig.dispose?.();
  },{once:true});
  return (root,id)=>{
    const look=streetWalkerLook({},id);
    const hair=wardrobe.hairChoices[look.hair-1]||wardrobe.defaultHair[look.body-1];
    let rig;
    root.traverse(node=>{
      if(!node.isSkinnedMesh)return;
      const name=node.material.name, shirt=wardrobe.shirts.includes(name);
      const hairstyle=wardrobe.hairMeshes.includes(name);
      if(hairstyle)node.visible=name===wardrobe.hairMeshes[hair-1];
      if(shirt)node.visible=name===wardrobe.shirts[look.outfit-1];
      if(name===wardrobe.browMaterial)node.visible=look.brows!==wardrobe.hiddenBrows;
      if(!node.visible)return;
      // Object3D.clone keeps the original skeleton reference. Each walker
      // needs its own joints while all its clothing follows that same rig.
      if(!rig){
        const source=node.skeleton, bones=source.bones.map(b=>root.getObjectByName(b.name));
        rig=T.native ? {...source,bones} : new T.Skeleton(bones,source.boneInverses);
        skeletons.add(rig);
      }
      node.skeleton=rig;
      const skin=name===wardrobe.skinMaterial;
      if(!hairstyle && name!==wardrobe.browMaterial && name!=='clothing_shoes'){
        const body=skin || shirt || name==='clothing_jeans' ? look.body : 0;
        const jaw=skin ? look.jaw : 0, outfit=skin ? look.outfit : 0;
        const key=[name,outfit,jaw,body].join('/');
        if(!variants.has(key))variants.set(key,fittedSurface(node.geometry,name,outfit,jaw,body));
        node.geometry=variants.get(key);
      }
      const color=shirt ? look.alternate || wardrobe.shirtColors[look.color-1]
        : hairstyle || name===wardrobe.browMaterial ? wardrobe.hairColors[look.hairColor-1]
        : name==='clothing_jeans' ? look.denim : name==='clothing_shoes' ? look.shoes
        : skin ? look.complexion || wardrobe.skinColors[wardrobe.skinChoices[look.skin-1]-1]
        : name===wardrobe.eyeMaterial ? wardrobe.eyeColors[look.eyes-1] : undefined;
      if(color==null)return;
      const key=name+':'+color;
      if(!variants.has(key)){
        const material=node.material.clone();
        material.color.setHex(color);
        variants.set(key,material);
      }
      node.material=variants.get(key);
    });
    const joints=rig.bones.filter(bone=>bone.userData.channel);
    return ({phase,walking})=>{
      for(const bone of joints){
        streetWalkerJoint(joint,bone.userData.channel,phase,walking);
        bone.quaternion.set(joint.qx,joint.qy,joint.qz,joint.qw);
      }
    };
  };
}

// Routes carry absolute station samples. Only their cursor and the pose buffers
// belong to the viewer, so a reset or a skipped frame needs no motion replay.
export function mountActivity(scene, routes, person, car, signal, sceneChanged, prepare, traffic, ownsModels=true) {
  const tracks = routes.filter(({points}) => points.length >= 2).map(route => ({route, end:1}));
  const progress = {}, pose = {}, vehicle = {};
  const actor = person && pedestrian(person,signal);
  const group = new T.Group();
  group.visible = !traffic;
  scene.add(group);
  function spawn(track, source) {
    const {id, walk} = track.route;
    const root = track.root ?? new T.Group();
    const model = source.clone();
    const wheels = [], lamps = [];
    model.traverse(node => {
      if (node.name.startsWith('Wheel')) wheels.push(node);
      if (!node.isMesh) return;
      node.castShadow = node.material.name !== 'Contact';
      node.receiveShadow = true;
      if (node.material.name === 'Running lights' || node.material.name === 'Tail lights') lamps.push(node.material);
    });
    track.animate = walk ? actor(model,id) : () => {
      for (const wheel of wheels) wheel.rotation.x = vehicle.roll;
      for (const lamp of lamps) lamp.emissiveIntensity = vehicle.lights;
    };
    track.source = source;
    root.clear();
    root.add(model);
    if (!track.root) {
      root.name = 'Route ' + id;
      track.root = root;
      group.add(root);
    }
    prepare?.(root);
    sceneChanged?.();
  }
  function locate(track, eye, time, sunUp) {
    const {speed, offset, activity, threshold, points, wheelTravel, walk} = track.route;
    streetProgress(progress, time, speed, offset, points.at(-1)[3], sunUp, activity[0], activity[1], threshold);
    if (!progress.active) return false;
    if (progress.station < points[track.end-1][3]) track.end = 1;
    while (track.end < points.length-1 && progress.station >= points[track.end][3]) track.end++;
    const a = points[track.end-1], b = points[track.end];
    const prior=points[track.end-2] ?? points.at(-2);
    const next=points[track.end+1] ?? points[1];
    return streetPose(pose, progress.station, progress.travel, speed, Number(walk), eye.x, eye.y, eye.z,
      a[0], a[1], a[2], a[3], b[0], b[1], b[2], b[3],
      wheelTravel?.[track.end-1] ?? a[3], wheelTravel?.[track.end] ?? b[3],
      ...prior,...next,points.at(-1)[3],track.route.id).visible;
  }
  signal.addEventListener('abort', () => {
    group.removeFromParent();
    if (person && ownsModels) release(person);
    if (car && ownsModels) release(car);
  }, {once:true});
  return (eye, time, sunUp) => {
    if (traffic) {
      const frame = traffic.sample();
      group.visible = !!frame;
      if (!frame) return;
      time = frame.seconds;
      sunUp = frame.sunUp;
    }
    for (const track of tracks) {
      if (!locate(track, eye, time, sunUp)) {
        if (track.root) track.root.visible = false;
        continue;
      }
      if (track.route.walk) {
        if (!track.root) spawn(track, person);
      } else {
        vehicleActor(vehicle,track.route.id,eye.x,eye.y,eye.z,pose.x,pose.y,pose.z,pose.odometer,sunUp);
        if (track.level !== vehicle.level) {
          const source = car.getObjectByName('Car'+vehicle.style+vehicle.level) ?? car;
          if (source !== track.source) spawn(track, source);
          track.level = vehicle.level;
        }
      }
      const {root} = track;
      root.visible = true;
      root.position.set(pose.x, pose.y, pose.z);
      if (track.route.walk) root.scale.set(pose.width,pose.height,pose.depth);
      root.quaternion.set(pose.qx, pose.qy, pose.qz, pose.qw);
      track.animate?.(pose);
    }
  };
}

export function sharedTileLoader(signal) {
  if (T.native) return modelLoader(signal);
  const manager = new T.LoadingManager();
  const loader = new TextureLoader(manager);
  const sources = new Map();
  manager.addHandler(/\.(?:jpg|png)$/i, {
    load(url, onLoad, _progress, onError) {
      if (signal.aborted) return onError(signal.reason);
      if (!sources.has(url)) {
        const pending = new Promise((resolve, reject) => loader.load(url, resolve, undefined, reject));
        sources.set(url, pending);
        void pending.catch(() => sources.delete(url));
      }
      // Each glTF can set its own sampling and color space. The clones share
      // one decoded image and can be disposed as their tiles are unloaded.
      void sources.get(url).then(base => {
        const texture = base.clone();
        texture.needsUpdate = true;
        onLoad(texture);
      }, onError);
    },
  });
  signal.addEventListener('abort', () => sources.clear(), {once: true});
  return modelLoader(signal,manager);
}

export function districtAssets(map, assetUrl, signal) {
  const loader = sharedTileLoader(signal);
  const build = map.model && districtRuntime(assetUrl, map.model, signal, map);
  return async (tile, level, request) => {
    const address = assetUrl(tile[level]);
    const bytes = tile.recipe && level !== 'interior'
      ? await build(tile.recipe, level, request)
      : await modelBytes(address, {signal:request,digest:map.hashes?.[tile[level]]});
    request.throwIfAborted();
    const {scene} = await loader.parseAsync(bytes, new URL('.', address).href);
    scene.userData.district = tile.id;
    return scene;
  };
}

export function mountDistricts(scene, map, assetUrl, signal, sceneChanged, prepareTile, initial,
  assets = districtAssets(map, assetUrl, signal), Turf) {
  signal.throwIfAborted();
  let turf = Turf && mountTurf(scene,Turf,prepareTile);
  const streaming = map.streaming;
  const profile = altitude => tileProfile(streaming?.near ?? -1, streaming?.far ?? -1, altitude, streaming?.height ?? Infinity);
  const {anisotropy} = profile(0);
  function prepareMesh(mesh, detail = false) {
    if (!mesh.isMesh) return;
    if (detail) mesh.userData.sceneryDetail = true;
    const materials = [mesh.material].flat();
    mesh.castShadow = materials.some(material => material.userData.castsShadow);
    mesh.receiveShadow = materials.some(material => material.userData.receivesShadow);
    for (const material of materials) {
      for (const texture of [material.map, material.normalMap, material.roughnessMap]) {
        if (texture) texture.anisotropy = anisotropy;
      }
    }
  }
  const tiles = streamTiles(map.tiles, {
    blend:tileBlend,
    initial,
    near: streaming?.near,
    far: streaming?.far,
    async load(tile, level, signal) {
      const tileScene = await assets(tile, level, signal);
      tileScene.traverse(mesh => prepareMesh(mesh, true));
      prepareTile?.(tileScene);
      return tileScene;
    },
    mount(tile) {
      scene.add(tile);
      try {
        turf?.add(tile);
      } catch (error) {
        release(tile);
        throw error;
      }
      sceneChanged?.();
    },
    release(tile) {
      turf?.remove(tile);
      release(tile);
      sceneChanged?.();
    },
  });
  function close() {
    tiles.close();
    turf?.dispose();
    turf = undefined;
  }
  signal.addEventListener('abort',close,{once:true});
  // The catalog has already attached site-wide layers and the initial patch.
  if (initial) scene.traverse(prepareMesh);
  if (turf) for (const root of scene.children) turf.add(root);
  const frustum = new Frustum();
  const projection = new Matrix4();
  const observe = groundTrack();
  const bounds = streaming?.frustum && new Map(map.tiles.map(tile => {
    const b = tileEnvelope(tile.minX, tile.maxX, tile.minZ, tile.maxZ, tile.minY??0, tile.maxY??0);
    return [tile.id, new Box3(new Vector3(b.lowX, b.lowY, b.lowZ), new Vector3(b.highX, b.highY, b.highZ))];
  }));
  return {
    ...tiles, close,
    update(x, z, cameraX, cameraZ, seconds = 0, camera) {
      const lookahead = observe(x,z,seconds);
      if (bounds) {
        camera.updateMatrixWorld();
        frustum.setFromProjectionMatrix(projection.multiplyMatrices(camera.projectionMatrix, camera.matrixWorldInverse));
      }
      tiles.update(x,z,cameraX,cameraZ,lookahead,bounds && {
        high: !!profile(camera.position.y).high,
        visible: tile => frustum.intersectsBox(bounds.get(tile.id)),
      });
      if (camera) turf?.update(camera.position);
    },
    obstacles(east, north, capacity) {
      return districtObstacles(map, east, north, capacity);
    },
  };
}

export function districtObstacles(map, east, north, capacity) {
  const nearby = [];
  for (const tile of map.tiles) {
    if (!footprint(tile, east, -north).nearby) continue;
    const count = tile.boxCount ?? tile.obstacles?.length ?? 0;
    for (let i = 0; i < count; ++i) {
      const row = tile.boxes ?? tile.obstacles[i];
      const k = tile.boxes ? i * 7 : 0;
      const {distance, includeBox} = tileObstacle(east, north, row[k], row[k+1], row[k+3], row[k+4]);
      if (includeBox) nearby.push({box:tile.boxes ? row.subarray(k,k+7) : row, distance});
    }
  }
  return nearby.sort((a,b) => a.distance - b.distance).slice(0,capacity).map(row => row.box);
}
