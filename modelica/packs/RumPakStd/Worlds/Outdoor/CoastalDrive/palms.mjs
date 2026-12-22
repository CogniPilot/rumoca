import {Color, Vector3} from '../../../../../../packages/sim/viewer/vendor/three.module.mjs';

const bark=new Color(0x957965),leaf=new Color(0x405d34),tip=new Color(0x88974d);
const tau=2*Math.PI;

export function palmGeometry(batch,leaves,{x,y,z,height,variant},near) {
  const lean=.45+.8*variant;
  const heading=variant*26.71;
  const base=new Vector3(x,y-.08,z);
  const center=u=>base.clone().add(new Vector3(lean*Math.cos(heading)*u*u,height*u,lean*Math.sin(heading)*u*u));
  trunk(batch,center,height,near);
  const crown=center(1),count=near?16:10;
  for(let i=0;i<count;i++) {
    const angle=heading+i*2.39996,layer=i/count;
    const direction=new Vector3(Math.cos(angle),0,Math.sin(angle));
    const side=new Vector3(-direction.z,0,direction.x);
    const length=(1.9+1.25*layer)*(height/7)**.62;
    const width=(.29+.17*layer)*(height/7)**.62;
    const point=u=>crown.clone().addScaledVector(direction,length*u)
      .add(new Vector3(0,(1-.59*layer)*Math.sin(Math.PI*.82*u)-1.60*layer*u*u*u,0));
    const tint=leaf.clone().lerp(tip,.13+.55*layer).toArray();
    frond(leaves,point,direction,side,width,tint,near);
  }
}

function trunk(batch,center,height,near) {
  const sides=near?9:6,rings=near?Math.ceil(height*5):7;
  const points=[],colors=[],indices=[];
  for(let row=0;row<=rings;row++) {
    const u=row/rings,p=center(u);
    const radius=(.135+height*.012)*(1-.42*u+.55*Math.exp(-24*u))*(row%3===0?1.075:1);
    for(let i=0;i<=sides;i++) {
      const a=i*tau/sides;
      points.push([p.x+radius*Math.cos(a),p.y,p.z+radius*Math.sin(a)]);
      colors.push(bark.clone().multiplyScalar((row%3===0?.80:1)+.09*Math.sin(a*3.2+row)).toArray());
      const k=row*(sides+1)+i;
      if(row&&i)indices.push(k-sides-2,k-1,k,k-sides-2,k,k-sides-1);
    }
  }
  batch.surface(points,colors,indices);
}

function frond(batch,point,forward,side,width,tint,near) {
  const steps=near?12:5;
  const blades=[],bladeColors=[],bladeIndices=[];
  const points=[],colors=[],indices=[];
  for(let step=0;step<=steps;step++) {
    const t=step/steps;
    const p=point(t);
    const span=width*(.27+.73*Math.sin(Math.PI*t))*(1-t)**.6;
    for (const sign of [-1,1]) {
      const edge=p.clone().addScaledVector(side,sign*(near?.012:span));
      points.push(edge.toArray());
      colors.push(tint);
    }
    const k=step*2;
    if(step)indices.push(k-2,k-1,k,k,k-1,k+1);
    if(!near||step===steps)continue;
    for(const sign of [-1,1]) {
      const foot=p.clone().addScaledVector(forward,.10);
      const end=foot.clone().addScaledVector(side,sign*span).addScaledVector(forward,.17);
      end.y-=.58*span;
      const middle=p.clone().lerp(end,.44);
      const tipIndex=blades.length;
      blades.push(p.toArray(),foot.toArray(),middle.clone().addScaledVector(forward,.09).toArray(),end.toArray());
      bladeColors.push(tint,tint,tint,tint);
      bladeIndices.push(tipIndex,tipIndex+1,tipIndex+2,tipIndex+1,tipIndex+3,tipIndex+2);
    }
  }
  batch.surface(points,colors,indices);
  if(blades.length)batch.surface(blades,bladeColors,bladeIndices);
}
