import {GLTFLoader} from './vendor/gltf-loader.mjs';
import {attachSkates,setMicroduckPose} from './microduck-skates.mjs';

const assets=new URL('./microduck/',import.meta.url);
const names=['trunk_base','yaw2roll','hip_l','upper_leg_left','leg','ankle_left','neck','neck_pitch',
  'yaw_roll_motion','jaw_soft','bearing_roll','hip_l_2','upper_leg_right','leg_2','ankle_right'];
const vector=(element,attribute,fallback)=>{
  const raw=element.getAttribute(attribute);
  return raw===null?fallback:raw.trim().split(/\s+/).map(Number);
};
let resources;
let groundHullAsset;
function loadGroundHulls(){
  groundHullAsset??=fetch(new URL('./assets/microduck-collision/hulls.json',import.meta.url)).then(async response=>{
    if(!response.ok)throw Error('Could not load MicroDuck ground collision geometry');
    return (await response.json()).shapes.filter(shape=>(shape.contype&1)!==0);
  }).catch(error=>{groundHullAsset=undefined;throw error;});
  return groundHullAsset;
}
async function loadResources(){
  const [gltf,response]=await Promise.all([new GLTFLoader().loadAsync(new URL('microduck.glb',assets).href),
    fetch(new URL('robot.xml',assets))]);
  if(!response.ok)throw Error('Could not load MicroDuck robot geometry');
  const xml=new DOMParser().parseFromString(await response.text(),'application/xml');
  if(xml.querySelector('parsererror'))throw Error('Invalid MicroDuck robot geometry');
  const geometries=new Map();
  gltf.scene.traverse(node=>{
    if(node.isMesh){
      if(!node.geometry.hasAttribute('normal'))node.geometry.computeVertexNormals();
      geometries.set(node.name,node.geometry);
      if(node.userData.meshFile)geometries.set(node.userData.meshFile,node.geometry);
    }
  });
  const meshes=new Map([...xml.querySelectorAll('asset > mesh')].map(mesh=>{
    const file=mesh.getAttribute('file').split('/').at(-1);
    return [mesh.getAttribute('name')??file.replace(/\.[^.]+$/,''),{file,scale:vector(mesh,'scale',[1,1,1])}];
  }));
  return {xml,geometries,meshes};
}
export async function loadMicroduckModel(T){
  resources??=loadResources().catch(error=>{resources=null;throw error;});
  const {xml,geometries,meshes}=await resources;
  const group=new T.Group(),matrix=new T.Matrix4();
  const jawMeshes=[];
  group.name='MicroDuck';
  const materials=new Map([...xml.querySelectorAll('asset > material')].map(material=>{
    const [r,g,b]=vector(material,'rgba',[.6,.65,.55,1]);
    return [material.getAttribute('name'),new T.MeshStandardMaterial({color:new T.Color(r,g,b),roughness:.67})];
  }));
  const fallback=new T.MeshStandardMaterial({color:0x9da8a8});
  const bodies=names.map(name=>{
    const body=xml.querySelector('body[name="'+name+'"]');
    if(!body)throw Error('Missing MicroDuck body '+name);
    const part=new T.Group();
    part.name=name;
    group.add(part);
    for(const entry of body.children){
      if(entry.tagName!=='geom'||entry.getAttribute('class')!=='visual')continue;
      const definition=meshes.get(entry.getAttribute('mesh'));
      if(!definition)continue;
      const geometry=geometries.get(definition.file)??geometries.get(definition.file.replace(/\.[^.]+$/,''));
      if(!geometry)throw Error('Missing MicroDuck mesh '+definition.file);
      const mesh=new T.Mesh(geometry,materials.get(entry.getAttribute('material'))??fallback);
      mesh.name=definition.file;
      mesh.scale.fromArray(definition.scale);
      mesh.position.fromArray(vector(entry,'pos',[0,0,0]));
      const [w,x,y,z]=vector(entry,'quat',[1,0,0,0]);
      mesh.quaternion.set(x,y,z,w).normalize();
      part.add(mesh);
      if(definition.file==='jaw.stl'||definition.file==='jaw_soft.stl'){
        jawMeshes.push(mesh);
        mesh.userData.rigidJaw=definition.file==='jaw.stl';
      }
    }
    return part;
  });
  let jawPivot,jawAxis,jawSign;
  if(jawMeshes.length){
    const reference=jawMeshes.find(mesh=>mesh.userData.rigidJaw)??jawMeshes[0];
    reference.updateMatrix();
    jawPivot=new T.Group();jawPivot.name='MicroDuck jaw pivot';
    // Pollen's fitted hinge centre and shaft axis in jaw mesh coordinates.
    jawPivot.position.set(0,.00004,.0075).applyMatrix4(reference.matrix);
    jawAxis=new T.Vector3(1,0,0).applyQuaternion(reference.quaternion).normalize();
    reference.parent.add(jawPivot);
    for(const mesh of jawMeshes){mesh.position.sub(jawPivot.position);jawPivot.add(mesh);}
  }
  const singingJoints=['neck','neck_pitch','yaw_roll_motion','jaw_soft'].map(name=>names.indexOf(name));
  const headAxis=new T.Vector3(),headRotation=new T.Quaternion();
  function setSingingHead(values,angles){
    // The solver exports independent world-frame body poses. Rotate each
    // joint and its descendants about the MJCF hinge in the measured pose.
    for(const index of singingJoints)setMicroduckPose(bodies[index],matrix,values,index);
    for(const [i,index] of singingJoints.entries()){
      const pivot=bodies[index];
      headAxis.set(0,0,1).applyQuaternion(pivot.quaternion);
      headRotation.setFromAxisAngle(headAxis,angles[i]);
      for(let j=i;j<singingJoints.length;j++){
        const child=bodies[singingJoints[j]];
        if(j!==i)child.position.sub(pivot.position).applyQuaternion(headRotation).add(pivot.position);
        child.quaternion.premultiply(headRotation);
      }
    }
  }
  const tofSite=xml.querySelector('site[name="tof"]'),tofMount=new T.Object3D();
  const [w,x,y,z]=vector(tofSite,'quat',[1,0,0,0]);
  tofMount.position.fromArray(vector(tofSite,'pos',[0,0,0]));
  tofMount.quaternion.set(x,y,z,w).normalize();
  bodies[names.indexOf(tofSite.closest('body').getAttribute('name'))].add(tofMount);
  let skates;
  let wires,preparingWires;
  function drawGroundHulls(painter){
    if(!wires){
      preparingWires??=loadGroundHulls().then(shapes=>{
        wires=shapes.map(({body,site,vertices,faces})=>{
          const part=bodies[names.indexOf(body)];
          const sitePose=new T.Matrix4();
          if(site){
            const anchor=xml.querySelector('body[name="'+body+'"] > site[name="'+site+'"]');
            const [w,x,y,z]=vector(anchor,'quat',[1,0,0,0]);
            sitePose.makeRotationFromQuaternion(new T.Quaternion(x,y,z,w).normalize());
            sitePose.setPosition(...vector(anchor,'pos',[0,0,0]));
          }
          // Draw the hull's creases. Diagonals on a flat contact face carry no
          // shape information and used to obscure the ankle and head outlines.
          const hull=new T.BufferGeometry();
          hull.setAttribute('position',new T.Float32BufferAttribute(vertices.flat(),3));
          hull.setIndex(faces.flat());
          const edges=new T.EdgesGeometry(hull,8);
          edges.applyMatrix4(sitePose);
          const lines=edges.getAttribute('position').array;
          edges.dispose();
          hull.dispose();
          return {part,lines};
        });
      }).catch(error=>console.warn('MicroDuck ground collision overlay:',error));
      return;
    }
    for(const {part,lines} of wires){
      part.updateWorldMatrix(true,false);
      painter.lines(part,lines,'#69e2bb');
    }
  }
  return {group,tofMount,setSingingHead,drawGroundHulls,pose(values,x=0,y=0,z=0){
    bodies.forEach((body,i)=>setMicroduckPose(body,matrix,values,i,x,y,z));
    if(jawPivot&&jawSign===undefined){
      const worldAxis=jawAxis.clone().applyQuaternion(jawPivot.parent.quaternion);
      jawSign=worldAxis.y<0?-1:1;
    }
  },setMouth(open){if(jawPivot)jawPivot.quaternion.setFromAxisAngle(jawAxis,.32*(jawSign??1)*open);},
  async prepareRollers(signal){skates??=await attachSkates(T,[bodies[5],bodies[14]],signal);},
  rollerPose(values,revealScene){skates?.pose(values,revealScene);},
  dispose(){materials.forEach(material=>material.dispose());fallback.dispose();skates?.dispose();}};
}

// Keep these materials for the view's lifetime so expiring a replica or its
// reveal cannot release the last reference to an already linked program.
export async function warmMicroduckPrograms(T,renderer,scene,camera,prepareSpawn,signal){
  const robot=await loadMicroduckModel(T);
  let disposeSpawn;
  function dispose(){
    disposeSpawn?.();
    robot.dispose();
  }
  try{
    await robot.prepareRollers(signal);
    signal.throwIfAborted();
    const warmScene=new T.Scene();
    scene.traverseVisible(object=>{if(object.isLight)warmScene.add(object.clone(false));});
    warmScene.environment=scene.environment;
    warmScene.add(robot.group);
    // Include both the walking ankle shells and the attached skate meshes.
    robot.group.traverse(object=>{object.visible=true;object.frustumCulled=false;});
    const scissor=renderer.getScissor(new T.Vector4());
    const scissorTest=renderer.getScissorTest(),clipping=renderer.localClippingEnabled;
    const target=renderer.getRenderTarget();
    try{
      // The screen uses a different output color space and tone mapping
      // from an offscreen target. Draw here without touching any pixels.
      renderer.setRenderTarget(null);
      renderer.setScissor(0,0,0,0);
      renderer.setScissorTest(true);
      renderer.render(warmScene,camera);
      disposeSpawn=prepareSpawn([robot.group]);
      renderer.localClippingEnabled=true;
      renderer.render(warmScene,camera);
    }finally{
      renderer.localClippingEnabled=clipping;
      renderer.setScissor(scissor);
      renderer.setScissorTest(scissorTest);
      renderer.setRenderTarget(target);
    }
  }catch(error){
    dispose();
    throw error;
  }
  signal.addEventListener('abort',dispose,{once:true});
}
