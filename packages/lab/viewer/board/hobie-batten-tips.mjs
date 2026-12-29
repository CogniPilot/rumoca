import {battenCaps as capSpec,sailLayout,sailStation,sailTip} from '../generated/scene-projections.mjs';

export function attachHobieBattenTips(T,pivot,cloth,rows,jib){
  const {stripWidth,stripHeight,stripThickness,stripOffset,holeRadius,bevel}=capSpec;
  const index=Number(jib);
  const strip=new T.BoxGeometry(stripWidth[index],stripHeight,stripThickness).translate(0,stripOffset,0);
  const shape=new T.Shape();
  for(const [kind,x,y,u,v] of jib?capSpec.jib:capSpec.main){
    if(kind===0)shape.moveTo(x,y);
    else if(kind===1)shape.lineTo(x,y);
    else shape.quadraticCurveTo(x,y,u,v);
  }
  shape.closePath();
  for(const [x,y] of jib?capSpec.jibHoles:capSpec.mainHoles){
    const hole=new T.Path();
    hole.absarc(x,y,holeRadius,0,Math.PI*2,true);
    shape.holes.push(hole);
  }
  const depth=capSpec.depth[index];
  const cap=new T.ExtrudeGeometry(shape,{
    depth,bevelEnabled:true,bevelThickness:bevel,bevelSize:bevel,bevelSegments:1,curveSegments:6
  }).translate(0,0,-depth/2);
  const glass=new T.MeshStandardMaterial({color:0xa4cfd2,roughness:.52});
  const nylon=new T.MeshStandardMaterial({color:0xf1efe1,roughness:.52});
  const stations=cloth.count/sailLayout(index).cols;
  const tips=rows.map(row=>{
    const tip=new T.Group();
    tip.name=(jib?'Jib':'Main')+' batten tip';
    tip.add(new T.Mesh(strip,glass),new T.Mesh(cap,nylon));
    pivot.add(tip);
    return {tip,...sailStation(row,stations)};
  });
  const basis=new T.Matrix4();
  return ()=>{
    for(const {tip,lower:a,upper:b,t} of tips){
      const p=sailTip(t,cloth.getX(a),cloth.getY(a),cloth.getZ(a),cloth.getX(b),cloth.getY(b),cloth.getZ(b),
        cloth.getX(a-1),cloth.getY(a-1),cloth.getZ(a-1),cloth.getX(b-1),cloth.getY(b-1),cloth.getZ(b-1));
      tip.position.set(p.x,p.y,p.z);
      tip.visible=Boolean(p.visible);
      if(!tip.visible)continue;
      basis.set(p.ux,p.cx,p.nx,0,p.uy,p.cy,p.ny,0,p.uz,p.cz,p.nz,0,0,0,0,1);
      tip.quaternion.setFromRotationMatrix(basis);
    }
  };
}
