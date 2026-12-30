import {sceneKit as T} from './frames.mjs';
import {geoSupport} from './generated/scene-projections.mjs';

export function groundAt(scene, point, fallback) {
  const ground=[];
  scene.traverse(node=>{
    if(node.isMesh && /terrain|surveyed_asphalt/i.test(node.name))ground.push(node);
  });
  const top=point.clone();
  top.y=geoSupport(point.y,0,0,0,0,0).probe;
  const ray=new T.Raycaster(top,new T.Vector3(0,-1,0));
  return ray.intersectObjects(ground,false)[0]?.point.y ?? fallback;
}

// Use the actual deformed vertex positions for ground support. Reuse the
// support height after the final rotation, including through the skid.
export function groundSupport(mesh){
  const bounds=new T.Box3();
  let support;
  return (ground,settled=false)=>{
    const cached=support!==undefined;
    let bottom=0;
    if(!cached){
      mesh.updateWorldMatrix(true,true);
      bottom=bounds.setFromObject(mesh,true).min.y;
      if(!Number.isFinite(bottom))return false;
    }
    const result=geoSupport(mesh.position.y,bottom,ground,Number(settled),Number(cached),support??0);
    if(!result.contact)return false;
    if(result.retain)support=result.height;
    mesh.position.y=result.placed;
    mesh.updateMatrixWorld(true);
    return true;
  };
}
