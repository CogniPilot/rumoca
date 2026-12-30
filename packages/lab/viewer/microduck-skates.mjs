import {scanEquipment} from './model-spawn.mjs';
const equipCue=new URL('../library/models/Entities.Microduck.Robot/audio/skate-level-up.opus',import.meta.url);
const removeCue=new URL('../library/models/Entities.Microduck.Robot/audio/skate-level-down.opus',import.meta.url);
const files=['ankle_l_v1','ankle_r_v1','roller_blade','tire','rim'];
let skateGeometry;

async function loadSkateGeometry(T){
  return new Map(await Promise.all(files.map(async name=>{
    const response=await fetch(new URL('assets/microduck-rollers/'+name+'.stl',import.meta.url));
    if(!response.ok)throw Error('Could not load MicroDuck skate mesh '+name);
    const data=new DataView(await response.arrayBuffer()),faces=data.getUint32(80,true);
    if(data.byteLength!==84+50*faces)throw Error('Invalid MicroDuck skate mesh '+name);
    const positions=new Float32Array(faces*9);
    for(let i=0;i<faces;i++)for(let j=0;j<9;j++)positions[i*9+j]=data.getFloat32(96+i*50+j*4,true);
    const geometry=new T.BufferGeometry();
    geometry.setAttribute('position',new T.BufferAttribute(positions,3));
    geometry.computeVertexNormals();
    return [name,geometry];
  })));
}

export function setMicroduckPose(body,matrix,values,i,x=0,y=0,z=0){
  const j=i*12+3;
  body.position.set(values[j-3]-x,values[j-2]-y,values[j-1]-z);
  matrix.set(values[j],values[j+1],values[j+2],0,values[j+3],values[j+4],values[j+5],0,
    values[j+6],values[j+7],values[j+8],0,0,0,0,1);
  body.quaternion.setFromRotationMatrix(matrix);
}

export async function attachSkates(T,feet,signal){
  skateGeometry??=loadSkateGeometry(T).catch(error=>{skateGeometry=undefined;throw error;});
  const geometries=await skateGeometry;
  signal?.throwIfAborted();
  const colors=[[.98,.714,.004],[.902,.902,.902],[.349,.376,.4],[.729,.251,.106]];
  const materials=colors.map(rgb=>new T.MeshStandardMaterial({color:new T.Color(...rgb),roughness:.67}));
  const matrix=new T.Matrix4();
  function part(name,material,position,[w,x,y,z]){
    const mesh=new T.Mesh(geometries.get(name),materials[material]);
    mesh.position.fromArray(position);
    mesh.quaternion.set(x,y,z,w);
    return mesh;
  }
  // Pollen's MJCF supplies the mounts and colours. Each wheel follows its
  // Modelica body pose, including rotation about the passive axle.
  const ankles=feet.map((foot,i)=>{
    const shell=foot.children.find(mesh=>mesh.name===foot.name+'.stl');
    const replacement=new T.Group();
    replacement.name="MicroDuck skate";
    const position=i?[.022,.00622291,-.0647]:[-.022,.00622291,-.0647];
    const rotation=i?[.5,-.5,.5,.5]:[.5,-.5,-.5,-.5];
    replacement.add(part(files[i],0,position,rotation),part('roller_blade',1,i?[.022,.00622291,.0355181]:position,rotation));
    replacement.visible=false;
    foot.add(replacement);
    return {shell,replacement};
  });
  const wheels=Array.from({length:4},(_,i)=>{
    const wheel=new T.Group(),position=[.0175,.0387229,-.05],rotation=[.5,-.5,-.5,-.5];
    wheel.add(part('tire',2,position,rotation),part('rim',3,position,rotation));
    wheel.visible=false;
    feet[Math.floor(i/2)].add(wheel);
    return wheel;
  });
  const parts=[...ankles.map(ankle=>ankle.replacement),...wheels];
  let equipped=false;
  const inverseFoot=new T.Quaternion();
  function showSkates(visible){
    for(const {shell} of ankles)if(shell)shell.visible=!visible;
    for(const part of parts)part.visible=visible;
  }
  return {pose(values,scene){
    if(values){
      // Store the solved wheel pose in ankle coordinates so it follows a walking
      // foot throughout removal, after the walking plant takes over from the skate plant.
      wheels.forEach((wheel,i)=>{
        setMicroduckPose(wheel,matrix,values,i);
        const foot=wheel.parent;
        inverseFoot.copy(foot.quaternion).invert();
        wheel.position.sub(foot.position).applyQuaternion(inverseFoot);
        wheel.quaternion.premultiply(inverseFoot);
      });
    }
    if(equipped===Boolean(values))return;
    equipped=Boolean(values);
    if(equipped)showSkates(true);
    if(scene){
      scanEquipment(scene,parts,{cue:equipped?equipCue:removeCue,removing:!equipped,
        onFinish:equipped?undefined:()=>showSkates(false)});
    }else showSkates(equipped);
  },dispose(){materials.forEach(material=>material.dispose());}};
}
