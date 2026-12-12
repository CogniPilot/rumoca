import {fishCollisionShapes} from './fish-collision-shapes.mjs';

export function baitfishScale(index){
  return .68+.4*Math.abs(Math.sin(index));
}

export function fishBodyShape(species,scale=1){
  return fishCollisionShapes[species].map(value=>value*scale);
}

// Only the main camera enables this layer. Diagnostics stay out of the sensor images.
export const fishCollisionLayer=4;

export function createFishCollisionOverlay(T,parent,capacity){
  const geometry=new T.SphereGeometry(1,8,6);
  const material=new T.MeshBasicMaterial({color:0x8fe5ef,wireframe:true,toneMapped:false,transparent:true,opacity:.75,depthWrite:false,depthTest:false});
  const mesh=new T.InstancedMesh(geometry,material,capacity*3);
  mesh.name='Fish collision shapes';
  mesh.layers.set(fishCollisionLayer);
  mesh.renderOrder=10;
  mesh.instanceMatrix.setUsage(T.DynamicDrawUsage);
  mesh.count=0;
  mesh.frustumCulled=false;
  parent.add(mesh);
  const matrix=new T.Matrix4();
  return {
    begin(){mesh.count=0;},
    add(x,y,z,yaw,[center,span,radius]){
      const dx=Math.cos(yaw),dy=Math.sin(yaw);
      matrix.makeScale(radius,radius,radius);
      for(let j=-1;j<=1;j++){
        const offset=center+j*span;
        matrix.setPosition(x+offset*dx,y+offset*dy,z);
        mesh.setMatrixAt(mesh.count++,matrix);
      }
    },
    end(){mesh.visible=mesh.count>0;mesh.instanceMatrix.needsUpdate=true;},
    dispose(){mesh.removeFromParent();mesh.dispose();geometry.dispose();material.dispose();}
  };
}
