import {sceneKit as T} from './frames.mjs';
import {DamageBinding,DamageRay,DamageStamp,FleetComponent} from './generated/flight.mjs';

const localPoint=(forward,left,up)=>new T.Vector3(forward,up,-left);

function exposed(mesh,body){
  for(let node=mesh;node!==body;node=node.parent){
    if(!node?.visible)return false;
  }
  return true;
}

function sweep({path,location,normal}){
  const [[x0,y0,z0],[x1,y1,z1]]=path??[location,location];
  const [nx,ny,nz]=normal??[0,0,0];
  const v=DamageRay({swept:+!!path,x0,y0,z0,x1,y1,z1,nx,ny,nz});
  return [localPoint(v.startX,v.startY,v.startZ),localPoint(v.endX,v.endY,v.endZ)];
}

// The mesh playing the selected pilot changes when the camera switches.
// Keep impact decals local to their struck mesh, including moving surfaces.
function skin(body,parts){
  const groups=parts.map(part=>(part.nodes??[]).map(name=>body.getObjectByName(name)).filter(Boolean));
  const exterior=[];
  body.traverse(node=>{
    if(node.isMesh&&!node.material.transparent)exterior.push(node);
  });
  const scars=[];
  const ray=new T.Raycaster(),front=new T.Vector3(0,0,1);
  function stamp(mark,geometry,material){
    const [start,end]=sweep(mark);
    body.localToWorld(start);
    body.localToWorld(end);
    ray.far=start.distanceTo(end);
    if(!ray.far)return;
    ray.set(start,end.sub(start).normalize());
    const hit=ray.intersectObjects(exterior,false).find(({object})=>exposed(object,body));
    if(!hit)return;
    const {object,face,point}=hit;
    const worldNormal=face.normal.clone().applyNormalMatrix(new T.Matrix3().getNormalMatrix(object.matrixWorld));
    const {orientation,standOff}=DamageStamp({incidence:ray.ray.direction.dot(worldNormal)});
    const normal=face.normal.clone().multiplyScalar(orientation);
    const spot=new T.Mesh(geometry,material);
    spot.name='Impact';
    spot.quaternion.setFromUnitVectors(front,normal);
    spot.rotateZ(mark.rotation);
    spot.position.copy(object.worldToLocal(point.addScaledVector(worldNormal,standOff)));
    spot.scale.setScalar(mark.size);
    object.add(spot);
    scars.push(spot);
  }
  let owner=-1,count=0;
  function clear(){
    for(const spot of scars)spot.removeFromParent();
    scars.length=0;
    count=0;
    for(const group of groups)for(const node of group)node.visible=true;
  }
  function draw(i,{holes,components},geometry,material,rewind){
    const binding=DamageBinding({seat:i,owner,count,marks:holes.length,rewind,texture:+!!material.map});
    if(binding.clear)clear();
    owner=i;
    for(const [id,group] of groups.entries()){
      const {detached}=FleetComponent({health:components[id]});
      for(const node of group)node.visible=!detached;
    }
    if(!binding.paint)return;
    body.updateWorldMatrix(true,true);
    while(count<holes.length)stamp(holes[count++],geometry,material);
  }
  return {draw,clear};
}

export function airframeDamage(parts=[],signal){
  const geometry=new T.PlaneGeometry();
  const material=new T.MeshBasicMaterial({
    transparent:true,depthWrite:false,polygonOffset:true,polygonOffsetFactor:-1,polygonOffsetUnits:-1
  });
  const skins=new Map();
  signal.addEventListener('abort',()=>{
    for(const item of skins.values())item.clear();
    skins.clear();
    geometry.dispose();
    material.map?.dispose();
    material.dispose();
  },{once:true});
  return {
    texture(bytes){
      const stride=96*96*4;
      const map=new T.DataTexture(bytes.subarray(4*stride,5*stride),96,96);
      map.colorSpace=T.SRGBColorSpace;
      map.magFilter=map.minFilter=T.LinearFilter;
      map.needsUpdate=true;
      material.map=map;
      material.needsUpdate=true;
    },
    draw({arena,bodies},rewind=0){
      for(const [i,pilot] of arena.pilots.entries()){
        const body=bodies[i];
        if(!skins.has(body))skins.set(body,skin(body,parts));
        skins.get(body).draw(i,pilot,geometry,material,rewind);
      }
    }
  };
}
