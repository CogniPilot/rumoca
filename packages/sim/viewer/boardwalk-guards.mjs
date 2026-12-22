// Batch by finish so a longer boardwalk doesn't cost additional draw calls.
export function guardMeshes(T,shell,{boards,posts,ropes}){
  let timber,hemp;
  shell.traverse(mesh=>{
    if(mesh.material?.name==='Salt-weathered wood')timber=mesh.material;
    if(mesh.material?.name==='Braided hemp'){
      mesh.visible=false;hemp=mesh.material;
    }
    if(mesh.name==='Dune_rope_posts')mesh.visible=false;
  });
  const group=new T.Group();
  group.name='Boardwalk guards';
  const matrix=new T.Matrix4(),turn=new T.Quaternion(),up=new T.Vector3(0,0,1);
  const center=new T.Vector3(),size=new T.Vector3(),axis=new T.Vector3(0,1,0);
  function batch(name,source,geometry,count,color){
    const material=source.clone();
    material.vertexColors=false;
    material.color.setHex(color);
    const mesh=new T.InstancedMesh(geometry,material,count);
    mesh.name=name;mesh.castShadow=mesh.receiveShadow=true;
    group.add(mesh);
    return mesh;
  }
  function wood(name,rows,post){
    const geometry=new T.BoxGeometry(1,1,1);
    const {position,uv}=geometry.attributes;
    for(let i=0;i<uv.count;i++){
      const along=post?position.getZ(i):position.getX(i);
      const across=position.getY(i)+(post?position.getX(i):position.getZ(i));
      uv.setXY(i,.5+along*(post?.95:.25),.45+.085*across);
    }
    const mesh=batch(name,timber,geometry,rows.length,post?0xe5b98c:0xffbd8c);
    rows.forEach(([x,y,z,hx,hy,hz,yaw],i)=>{
      mesh.setMatrixAt(i,matrix.compose(center.set(x,y,z),turn.setFromAxisAngle(up,yaw),size.set(2*hx,2*hy,2*hz)));
      mesh.setColorAt(i,new T.Color().setScalar(.8+.2*((i*37)%13)/12));
    });
  }
  wood('Cedar toe boards',boards,false);
  wood('Cedar guard posts',posts,true);
  const rope=batch('Hemp guard lines',hemp,new T.CylinderGeometry(1,1,1,8,1,true),ropes.length,0xffe3bf);
  const dir=new T.Vector3();
  ropes.forEach(([x,y,z,u,v,w,r],i)=>{
    dir.set(u-x,v-y,w-z);
    center.set((x+u)/2,(y+v)/2,(z+w)/2);
    size.set(r,dir.length()+.002,r);
    rope.setMatrixAt(i,matrix.compose(center,turn.setFromUnitVectors(axis,dir.normalize()),size));
  });
  return group;
}
