// Upload one camera-facing quad per released droplet.
import {threeMaterials} from './surface-appearance.mjs';

export function bowSpray(T,scene,uniforms,signal){
  const positions=[],indices=[];
  for(let i=0;i<4*96;i++){
    const k=4*i;
    positions.push(-1,-1,i,1,-1,i,1,1,i,-1,1,i);
    indices.push(k,k+1,k+2,k,k+2,k+3);
  }
  const geometry=new T.BufferGeometry();
  geometry.setAttribute('position',new T.Float32BufferAttribute(positions,3));
  geometry.setIndex(indices);
  const material=new T.ShaderMaterial({uniforms,
    vertexShader:threeMaterials.WaterSprayVertexStage,fragmentShader:threeMaterials.WaterSprayFragmentStage,
    depthWrite:false,transparent:true,toneMapped:false});
  const mesh=new T.Mesh(geometry,material);
  mesh.name='Bow spray';
  mesh.frustumCulled=mesh.visible=false;
  mesh.renderOrder=5;
  scene.add(mesh);
  signal.addEventListener('abort',()=>{
    scene.remove(mesh);
    material.dispose();
    geometry.dispose();
  },{once:true});
  return mesh;
}
