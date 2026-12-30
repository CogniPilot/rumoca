import {Color} from '../../../viewer/vendor/three.module.mjs';
import {Palm, Stem, Frond, Leaf, Blade} from '../../generated/coastal.mjs';

const bark=new Color(0x957965),leaf=new Color(0x405d34),tip=new Color(0x88974d);

export function palmGeometry(batch,leaves,{x,y,z,height,variant},near) {
  const palm=Palm({x,y,z,height,variant,near:Number(near)});
  const {sides,rings,root,dx,dz,fronds,heading,scale}=palm;
  const points=[],colors=[],indices=[];
  for(let row=0;row<=rings;row++)for(let column=0;column<=sides;column++) {
    const p=Stem({east:x,root,south:z,height,dx,dz,rings,sides,row,column});
    points.push([p.x,p.y,p.z]);
    colors.push(bark.clone().multiplyScalar(p.shade).toArray());
    const k=points.length-1;
    if(row&&column)indices.push(k-sides-2,k-1,k,k-sides-2,k,k-sides-1);
  }
  batch.surface(points,colors,indices);
  for(let index=0;index<fronds;index++) {
    frond(leaves,palm,Frond({heading,scale,fronds,index}),Number(near));
  }
}

function frond(batch,{cx,cy,cz,steps},{dx,dz,layer,length,width,tint},near) {
  const rgb=leaf.clone().lerp(tip,tint).toArray();
  const blades=[],bladeColors=[],bladeIndices=[];
  const points=[],colors=[],indices=[];
  for(let index=0;index<=steps;index++) {
    const p=Leaf({cx,cy,cz,dx,dz,layer,length,width,steps,index,near});
    const {x,y,z,span}=p,k=points.length;
    points.push([p.leftX,y,p.leftZ],[p.rightX,y,p.rightZ]);
    colors.push(rgb,rgb);
    if(index)indices.push(k-2,k-1,k,k,k-1,k+1);
    if(!p.leaflets)continue;
    for(const side of [-1,1]) {
      const b=Blade({x,y,z,dx,dz,span,side}),i=blades.length;
      blades.push([x,y,z],[b.footX,y,b.footZ],[b.midX,b.midY,b.midZ],[b.tipX,b.tipY,b.tipZ]);
      bladeColors.push(rgb,rgb,rgb,rgb);
      bladeIndices.push(i,i+1,i+2,i+1,i+3,i+2);
    }
  }
  batch.surface(points,colors,indices);
  if(blades.length)batch.surface(blades,bladeColors,bladeIndices);
}
