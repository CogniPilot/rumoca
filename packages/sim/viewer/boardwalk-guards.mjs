import {curbHeight,curbThickness} from './island-obstacles.mjs';
import {rampHeight} from './island-boardwalk.mjs';
// Batch by finish so a longer boardwalk doesn't cost additional draw calls.
export function guardMeshes(T,shell,{boards,posts,ropes,ramp,sections,timbers=[]}){
  let timber,hemp;
  shell.traverse(mesh=>{
    if(mesh.material?.name==='Salt-weathered wood')timber=mesh.material;
    if(mesh.material?.name==='Braided hemp'){
      mesh.visible=false;hemp=mesh.material;
    }
    if(mesh.name==='Dune_rope_posts'||mesh.name==='Walkable_planks'||mesh.name==='Dune_grasses')mesh.visible=false;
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
  if(ramp){
    const planks=[],corners=[];
    let taper=0;
    for(let i=0;i<sections.length;i++){
      const [a,b]=sections[i],[c,d]=sections[(i+1)%sections.length];
      const x=(a[0]+b[0]+c[0]+d[0])/4,y=(a[1]+b[1]+c[1]+d[1])/4;
      const u=(b[0]+d[0]-a[0]-c[0])/2,v=(b[1]+d[1]-a[1]-c[1])/2;
      const outer=Math.hypot(d[0]-b[0],d[1]-b[1]),inner=Math.hypot(c[0]-a[0],c[1]-a[1]);
      // Share the plank edges. Subpixel openings flicker as the camera crosses them.
      const width=(outer+inner)/2,scale=width/Math.hypot(u,v);
      const curved=outer-inner>1e-6;
      if(curved)taper=(outer-inner)/width;
      (curved?corners:planks).push(new T.Matrix4().set(u,-v*scale,0,x,v,u*scale,0,y,0,0,.05,a[2]-.025,0,0,0,1));
    }
    for(const p of ramp.patches){
      const dx=p.x1-p.x0,dy=p.y1-p.y0,n=p.step?1:Math.ceil((p.alongX?dx:dy)/.15),depth=p.step?.18:.06;
      for(let i=0;i<n;i++){
        const x=p.x0+dx*(p.alongX?(i+.5)/n:.5),y=p.y0+dy*(p.alongX?.5:(i+.5)/n);
        const slope=[0,0],z=rampHeight(p,x,y,slope);
        const w=p.alongX?dx/n:dx,h=p.alongX?dy:dy/n;
        // The long axis follows the grain. Shear the plank to its support plane.
        const a=p.alongX?0:w,b=p.alongX?-w:0,c=p.alongX?h:0,d=p.alongX?0:h;
        planks.push(new T.Matrix4().set(a,b,0,x,c,d,0,y,
          a*slope[0]+c*slope[1],b*slope[0]+d*slope[1],depth,z-depth/2,0,0,0,1));
      }
    }
    // All turns share one radius. Taper each inside edge to its shorter chord.
    for(const rows of [planks,corners]){
      const geometry=new T.BoxGeometry(1,1,1);
      if(rows===corners){
        const p=geometry.attributes.position;
        for(let i=0;i<p.count;i++)p.setY(i,p.getY(i)*(1+taper*p.getX(i)));
        geometry.computeVertexNormals();
      }
      const mesh=batch('Boardwalk and beach access',timber,geometry,rows.length,0xffe6c2);
      rows.forEach((m,i)=>{
        mesh.setMatrixAt(i,m);
        mesh.setColorAt(i,new T.Color().setScalar(.85+.15*((i*17)%11)/10));
      });
    }
  }
  wood('Cedar toe boards',boards,false);
  if(timbers.length){
    const mesh=batch('Sloped cedar curbs',timber,new T.BoxGeometry(),timbers.length,0xffbd8c);
    timbers.forEach(([[x,y,z],[u,v,w]],i)=>{
      // Shear the long axis so the end grain remains plumb at both posts.
      const dx=u-x,dy=v-y,t=curbThickness/Math.hypot(dx,dy);
      mesh.setMatrixAt(i,matrix.set(dx,-dy*t,0,(x+u)/2,dy,dx*t,0,(y+v)/2,
        w-z,0,curbHeight,(z+w+curbHeight)/2,0,0,0,1));
    });
  }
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
