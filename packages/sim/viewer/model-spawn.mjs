// Register the visual root separately from scenery, camera targets and collision meshes.
const spawnCue=new URL('./assets/audio/magic-smite.mp3',import.meta.url);
const scanDuration=900;
const scenes=new WeakMap();
const spawnedModels=new WeakSet();
const revealed=new WeakSet();
const originalMaterials=new WeakMap();

export function isSpawnedModel(root){
  return spawnedModels.has(root);
}

export function addSpawnedModel(scene,root,{replaces}={}){
  // A multiplayer ghost can be cloned from a model midway through its reveal.
  // Discard the copied effect before it becomes the new model's permanent skin.
  if(!revealed.has(root)){
    const overlays=[];
    root.traverse(mesh=>{
      if(mesh.userData.spawnWire)overlays.push(mesh);
      if(Array.isArray(mesh.material)){
        if(mesh.material.some(m=>originalMaterials.has(m)))mesh.material=mesh.material.map(m=>originalMaterials.get(m)??m);
      }else if(originalMaterials.has(mesh.material))mesh.material=originalMaterials.get(mesh.material);
    });
    for(const overlay of overlays)overlay.removeFromParent();
    // Refining an existing model's mesh keeps its reveal state.
    if(replaces&&revealed.has(replaces))revealed.add(root);
  }
  spawnedModels.add(root);
  scene.add(root);
  if(!revealed.has(root))scenes.get(scene)?.set(root,{roots:[root],cue:spawnCue});
  return root;
}

// Equipment may follow several independently articulated links. Scan the union
// of those parts at one height without reparenting any physics-driven mesh.
export function scanEquipment(scene,roots,{cue,removing=false,onFinish}){
  const models=scenes.get(scene);
  if(!models||!roots.length){onFinish?.();return;}
  const previous=models.get(roots[0]);
  // Keep the last visible scan height if the player reverses a change mid-sweep.
  const offset=previous?.playhead??previous?.offset??(removing?scanDuration:0);
  models.set(roots[0],{roots,cue,removing,onFinish,offset,effect:previous?.effect});
}

export function modelSpawnEffects(T,scene,renderer,signal,upAxis='z',playCue){
  const models=new Map();
  scenes.set(scene,models);
  const previousClipping=renderer.localClippingEnabled;
  const origin=new T.Vector3(),bounds=new T.Box3(),part=new T.Box3();
  function begin(roots){
    const meshes=[];
    bounds.makeEmpty();
    for(const root of roots){
      root.updateWorldMatrix(true,true);
      root.traverseVisible(mesh=>{
        if(mesh.userData.spawnWire||!mesh.isMesh||!mesh.geometry?.attributes.position)return;
        const materials=Array.isArray(mesh.material)?mesh.material:[mesh.material];
        if(materials.some(m=>originalMaterials.has(m))||!materials.some(m=>m?.visible&&m.colorWrite))return;
        if(!mesh.geometry.boundingBox)mesh.geometry.computeBoundingBox();
        bounds.union(part.copy(mesh.geometry.boundingBox).applyMatrix4(mesh.matrixWorld));
        meshes.push(mesh);
      });
    }
    if(bounds.isEmpty())return;
    roots[0].getWorldPosition(origin);
    const base=bounds.min[upAxis]-origin[upAxis],height=Math.max(.01,bounds.max[upAxis]-bounds.min[upAxis]);
    const up=new T.Vector3();up[upAxis]=1;
    const solidTop=new T.Plane(up.clone().negate());
    const wireTop=new T.Plane(up.clone().negate()),wireBottom=new T.Plane(up.clone());
    const uniforms={scanUpper:{value:0},scanLower:{value:0},scanHeight:{value:height},scanTime:{value:0}};
    // Use the deformed vertex position so the scan stays on moving limbs and instances.
    function scanShader(material,wire){
      const prior=material.onBeforeCompile,programKey=material.customProgramCacheKey();
      material.customProgramCacheKey=()=>programKey+'-spawn-'+upAxis+(wire?'-wire':'-surface');
      material.onBeforeCompile=function(shader,renderer){
        prior.call(this,shader,renderer);
        if(!shader.vertexShader.includes('#include <project_vertex>')||!shader.fragmentShader.includes('#include <opaque_fragment>'))return;
        Object.assign(shader.uniforms,uniforms);
        shader.vertexShader='varying float spawnLevel;\n'+shader.vertexShader.replace('#include <project_vertex>',`#include <project_vertex>
          vec4 spawnPosition=vec4(transformed,1.);
          #ifdef USE_BATCHING
            spawnPosition=batchingMatrix*spawnPosition;
          #endif
          #ifdef USE_INSTANCING
            spawnPosition=instanceMatrix*spawnPosition;
          #endif
          spawnLevel=(modelMatrix*spawnPosition).${upAxis};`);
        shader.fragmentShader='varying float spawnLevel; uniform float scanUpper, scanLower, scanHeight, scanTime;\n'+
          shader.fragmentShader.replace('#include <opaque_fragment>',(wire?`
            float scanDistance=(scanUpper-spawnLevel)/scanHeight;
            float band=1.-smoothstep(.006,.09,scanDistance);
            float bands=.5+.5*cos((spawnLevel-scanLower)/scanHeight*246.+scanTime*13.);
            float pulse=.88+.12*sin(scanTime*61.);
            outgoingLight=mix(vec3(1.,.046,.002),vec3(1.,.90,.37),band)*(.64+.36*bands)*pulse;
            diffuseColor.a=.74+.26*band;`:`
            float hotEdge=1.-smoothstep(0.,.023,(scanLower-spawnLevel)/scanHeight);
            outgoingLight+=hotEdge*vec3(1.,.37,.028);`)+'\n#include <opaque_fragment>');
      };
    }
    const hologram=new T.MeshBasicMaterial({wireframe:true,transparent:true,toneMapped:false,side:T.DoubleSide,
      blending:T.AdditiveBlending,depthWrite:false,clippingPlanes:[wireTop,wireBottom]});
    hologram.forceSinglePass=true;
    scanShader(hologram,true);
    const clones=new Map(),parts=[];
    function clipped(original){
      if(!clones.has(original)){
        const material=original.clone();
        material.onBeforeCompile=original.onBeforeCompile;
        material.customProgramCacheKey=original.customProgramCacheKey;
        material.clippingPlanes=[...(original.clippingPlanes??[]),solidTop];
        scanShader(material,false);
        clones.set(original,material);
        originalMaterials.set(material,original);
      }
      return clones.get(original);
    }
    for(const mesh of meshes){
      const original=mesh.material;
      const solid=Array.isArray(original)?original.map(clipped):clipped(original);
      const wire=mesh.isSkinnedMesh?new T.SkinnedMesh(mesh.geometry,hologram):
        mesh.isInstancedMesh?new T.InstancedMesh(mesh.geometry,hologram,mesh.count):new T.Mesh(mesh.geometry,hologram);
      if(mesh.isSkinnedMesh){
        wire.bindMode=mesh.bindMode;
        wire.bind(mesh.skeleton,mesh.bindMatrix);
      }
      if(mesh.isInstancedMesh)wire.instanceMatrix=mesh.instanceMatrix;
      wire.morphTargetInfluences=mesh.morphTargetInfluences;
      wire.userData.spawnWire=true;
      wire.layers.mask=mesh.layers.mask;
      wire.frustumCulled=false;
      wire.raycast=()=>{};
      mesh.material=solid;
      mesh.add(wire);
      parts.push({mesh,original,solid,wire});
    }
    // The wire frontier traverses the height in 0.6 s. The surface follows 0.3 s behind it.
    const rise=t=>1-(1-Math.max(0,Math.min(1,t/.6)))**2;
    return {
      update(t){
        const bottom=roots[0].getWorldPosition(origin)[upAxis]+base-height*.01,span=height*1.02;
        wireTop.constant=bottom+span*rise(t);
        solidTop.constant=bottom+span*rise(t-.3);
        wireBottom.constant=-solidTop.constant;
        uniforms.scanUpper.value=wireTop.constant;uniforms.scanLower.value=solidTop.constant;uniforms.scanTime.value=t;
      },
      dispose(){
        for(const {mesh,original,solid,wire} of parts){
          wire.removeFromParent();
          if(mesh.material===solid)mesh.material=original;
        }
        for(const material of clones.values())material.dispose();
        hologram.dispose();
      }
    };
  }
  signal.addEventListener('abort',()=>{
    for(const {effect,onFinish} of models.values()){effect?.dispose();onFinish?.();}
    models.clear();scenes.delete(scene);
    renderer.localClippingEnabled=previousClipping;
  },{once:true});
  function prepare(roots){
    const effect=begin(roots);
    effect?.update(.45);
    return ()=>effect?.dispose();
  }
  function draw(now){
    let clipping=previousClipping;
    for(const [root,entry] of models){
      if(!root.parent){
        entry.effect?.dispose();entry.onFinish?.();models.delete(root);
        continue;
      }
      if(!root.visible&&!entry.effect)continue;
      if(!entry.effect){
        entry.effect=begin(entry.roots);
        if(!entry.effect)continue;
        revealed.add(root);
      }
      if(entry.start===undefined){
        entry.start=now;
        if(entry.cue)playCue?.(entry.cue);
      }
      const elapsed=now-entry.start;
      const playhead=(entry.offset??0)+(entry.removing?-elapsed:elapsed);
      if(entry.removing?playhead<=0:playhead>=scanDuration){
        entry.effect.dispose();entry.onFinish?.();models.delete(root);
        continue;
      }
      entry.playhead=playhead;
      entry.effect.update(playhead/1000);
      clipping=true;
    }
    renderer.localClippingEnabled=clipping;
  }
  return {draw,prepare};
}
