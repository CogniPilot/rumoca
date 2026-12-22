import assert from 'node:assert/strict';
import test from 'node:test';
import * as T from '../viewer/vendor/three.module.mjs';
import {keeperAttic,keeperShell,stairRunner} from '../viewer/station-rooms.mjs';
import {stairs,upstairs} from '../viewer/station-layout.mjs';

function stationMeshes(depth){
  const meshes=[];
  const finishes=['stone','plaster','sage','oak','trim','seam','planks','runner','brass'];
  const materials=Object.fromEntries(finishes.map(name=>[name,new T.MeshBasicMaterial({name,side:T.DoubleSide})]));
  const workshop={
    box(material,x,y,z,w,d,h,rx=0,ry=0,rz=0){
      const mesh=new T.Mesh(new T.BoxGeometry(w,d,h),material);
      mesh.position.set(x,y,z);
      mesh.rotation.set(rx,ry,rz,'ZYX');
      mesh.updateMatrixWorld();
      meshes.push(mesh);
    },
    rod(){},
    drum(){},
  };
  keeperShell(workshop,materials,depth,[-3.63,-1.23,1.23,3.63]);
  keeperAttic(workshop,materials,depth);
  return meshes;
}

test('each exterior face at the attic band and house corners belongs to one masonry panel', () => {
  const depth=5.55,meshes=stationMeshes(depth);
  const cases=[
    [[8,2.14,5.38],[-1,0,0],3],
    [[-8,1.87,5.38],[1,0,0],3],
    [[2.83,-3,5.38],[0,1,0],3],
    [[-1.07,depth+3,5.38],[0,-1,0],3],
    [[8,.075,3.12],[-1,0,0],3],
    [[8,.229,3.12],[-1,0,0],3],
    [[8,.253,2.701],[-1,0,0],3],
    [[-8,depth-.07,4.1],[1,0,0],3],
    [[4.775,-3,4.1],[0,1,0],3],
    [[-4.79,depth+3,4.1],[0,-1,0],3],
  ];
  for(const [origin,direction,distance] of cases){
    const ray=new T.Raycaster(new T.Vector3(...origin),new T.Vector3(...direction));
    const faces=new Set(ray.intersectObjects(meshes,false)
      .filter(hit=>Math.abs(hit.distance-distance)<1e-6).map(hit=>hit.object));
    assert.equal(faces.size,1,`exterior surface seen from ${origin}`);
    assert.equal([...faces][0].material.name,'stone');
  }
});

test('each main stair has one exposed wooden tread and one continuous carpet over its nose',()=>{
  const meshes=stationMeshes(5.55);
  const carpet=new T.Mesh(stairRunner(T),new T.MeshBasicMaterial());
  const {x,start,end,count}=stairs,run=(end-start)/count,rise=upstairs/count;
  const down=new T.Vector3(0,0,-1),forward=new T.Vector3(0,1,0);
  let previousV=0;
  for(let i=0;i<count;i++){
    const y=start+i*run,z=(i+1)*rise;
    const ray=new T.Raycaster(new T.Vector3(x+.507,y+.41*run,z+.02),down,0,.021);
    assert.deepEqual(ray.intersectObjects(meshes,false).map(hit=>hit.object.material.name),['planks']);
    ray.ray.origin.x=x+.11;
    const top=ray.intersectObject(carpet)[0];
    const riserRay=new T.Raycaster(new T.Vector3(x+.11,y-.09,z-rise/2),forward,0,.10);
    const front=riserRay.intersectObject(carpet)[0];
    assert.ok(front && top);
    assert.ok(front.uv.y>previousV && top.uv.y>front.uv.y);
    previousV=top.uv.y;
  }
});
