// Frame ordering and range noise live in MicroduckPerception.mo. This adapter
// samples the forward geometry seen by its beams, including the duck's own beak.
import {MeshBVH} from './vendor/mesh-bvh.mjs';

export function headRangefinder(T,model){
  const beams=model.get('beam'),limit=model.get('rangeLimit');
  const trees=new WeakMap(),origin=new T.Vector3(),rotation=new T.Quaternion(),direction=new T.Vector3();
  const box=new T.Box3(),instance=new T.Matrix4(),matrix=new T.Matrix4();
  const ray=new T.Ray(),point=new T.Vector3(),worldRay=new T.Ray();
  const slant=new Float64Array(64),gaussian=new Float64Array(64);
  let previousTick=-1,sequence=0;
  return function capture(scene,mount,time){
    const tick=Math.floor(time*15+1e-8);
    if(tick===previousTick||!Number.isFinite(tick))return;
    previousTick=tick;
    mount.getWorldPosition(origin);mount.getWorldQuaternion(rotation);
    const targets=[];
    function add(geometry,world){
      if(!geometry.boundingBox)geometry.computeBoundingBox();
      box.copy(geometry.boundingBox).applyMatrix4(world);
      if(box.distanceToPoint(origin)>limit)return;
      targets.push({geometry,world:world.clone(),inverse:world.clone().invert(),bounds:box.clone()});
    }
    scene.traverseVisible(mesh=>{
      if(!mesh.isMesh||mesh.userData.spawnWire||!mesh.layers.isEnabled(0))return;
      const mat=mesh.material;
      if(!Array.isArray(mat)&&(!mat.visible||mat.wireframe||mat.colorWrite===false||
          mat.blending===T.AdditiveBlending||mat.isShaderMaterial&&!mat.depthWrite))return;
      if(!mesh.geometry.attributes.position)return;
      if(mesh.isInstancedMesh){
        if(!mesh.boundingBox)mesh.computeBoundingBox();
        if(box.copy(mesh.boundingBox).applyMatrix4(mesh.matrixWorld).distanceToPoint(origin)>limit)return;
        for(let i=0;i<mesh.count;i++){
          mesh.getMatrixAt(i,instance);add(mesh.geometry,matrix.multiplyMatrices(mesh.matrixWorld,instance));
        }
      }else add(mesh.geometry,mesh.matrixWorld);
    });
    for(let k=0;k<64;k++){
      direction.fromArray(beams,3*k).applyQuaternion(rotation);
      worldRay.set(origin,direction);
      let nearest=Infinity;
      for(const {geometry,world,inverse,bounds} of targets){
        if(!worldRay.intersectsBox(bounds))continue;
        let tree=trees.get(geometry);
        if(!tree){tree=new MeshBVH(geometry,{indirect:true,verbose:false});trees.set(geometry,tree);}
        ray.copy(worldRay).applyMatrix4(inverse);
        const hit=tree.raycastFirst(ray,T.DoubleSide);
        if(hit)nearest=Math.min(nearest,point.copy(hit.point).applyMatrix4(world).distanceTo(origin));
      }
      slant[k]=Number.isFinite(nearest)?nearest:-1;
      gaussian[k]=Math.sqrt(-2*Math.log(1-Math.random()))*Math.cos(2*Math.PI*Math.random());
    }
    model.set('slant',slant);model.set('gaussian',gaussian);
    const [distance_mm,status]=model.getMany(['distanceMm','zoneStatus']);
    return {seq:++sequence,t_ns:Math.round(time*1e9),rows:8,cols:8,distance_mm,status};
  };
}
