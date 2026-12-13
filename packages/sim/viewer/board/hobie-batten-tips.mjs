export function attachHobieBattenTips(T,pivot,cloth,rows,jib){
  const strip=new T.BoxGeometry(jib?.014:.022,.018,.0025).translate(0,.003,0);
  const shape=new T.Shape();
  if(jib){
    shape.moveTo(-.007,.011);
    shape.quadraticCurveTo(-.0085,.012,-.0085,.018);
    shape.lineTo(-.0085,.036);
    shape.quadraticCurveTo(-.0085,.039,-.006,.039);
    shape.quadraticCurveTo(-.004,.039,-.004,.0365);
    shape.lineTo(-.004,.024);
    shape.quadraticCurveTo(-.004,.021,-.0025,.021);
    shape.quadraticCurveTo(-.001,.021,-.001,.024);
    shape.lineTo(-.001,.0355);
    shape.quadraticCurveTo(-.001,.038,.002,.038);
    shape.lineTo(.006,.038);
    shape.quadraticCurveTo(.0085,.038,.0085,.0355);
    shape.lineTo(.0085,.018);
    shape.quadraticCurveTo(.0085,.012,.007,.011);
  }else{
    shape.moveTo(-.0125,.010);
    shape.quadraticCurveTo(-.0125,.024,-.0105,.035);
    shape.quadraticCurveTo(-.009,.040,-.003,.040);
    shape.quadraticCurveTo(-.0015,.040,-.0015,.038);
    shape.lineTo(-.0015,.033);
    shape.quadraticCurveTo(0,.030,.0015,.033);
    shape.lineTo(.0015,.038);
    shape.quadraticCurveTo(.0015,.040,.003,.040);
    shape.quadraticCurveTo(.009,.040,.0105,.035);
    shape.quadraticCurveTo(.0125,.024,.0125,.010);
  }
  shape.closePath();
  for(const [x,y] of jib?[[.0038,.029]]:[[-.005,.029],[.005,.029]]){
    const hole=new T.Path();
    hole.absarc(x,y,.0022,0,Math.PI*2,true);
    shape.holes.push(hole);
  }
  const depth=jib?.004:.005;
  const cap=new T.ExtrudeGeometry(shape,{
    depth,bevelEnabled:true,bevelThickness:.0005,bevelSize:.0005,bevelSegments:1,curveSegments:6
  }).translate(0,0,-depth/2);
  const glass=new T.MeshStandardMaterial({color:0xa4cfd2,roughness:.52});
  const nylon=new T.MeshStandardMaterial({color:0xf1efe1,roughness:.52});
  const tips=rows.map(row=>{
    const tip=new T.Group();
    tip.name=(jib?'Jib':'Main')+' batten tip';
    tip.add(new T.Mesh(strip,glass),new T.Mesh(cap,nylon));
    pivot.add(tip);
    return {row,tip};
  });
  const end=new T.Vector3(),inside=new T.Vector3(),leech=new T.Vector3();
  const chord=new T.Vector3(),normal=new T.Vector3(),across=new T.Vector3(),basis=new T.Matrix4();
  return ()=>{
    for(const {row,tip} of tips){
      const lower=Math.floor(row),j=lower*4+3,fraction=row-lower;
      tip.position.fromBufferAttribute(cloth,j).lerp(end.fromBufferAttribute(cloth,j+4),fraction);
      inside.fromBufferAttribute(cloth,j-1).lerp(end.fromBufferAttribute(cloth,j+3),fraction);
      chord.copy(tip.position).sub(inside).normalize();
      leech.fromBufferAttribute(cloth,j+4).sub(end.fromBufferAttribute(cloth,j));
      normal.crossVectors(leech,chord).normalize();
      tip.visible=normal.lengthSq()>0;
      if(!tip.visible)continue;
      across.crossVectors(chord,normal);
      tip.quaternion.setFromRotationMatrix(basis.makeBasis(across,chord,normal));
    }
  };
}
