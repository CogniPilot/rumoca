import {shoreBounds,shoreCell,shoreContact} from '../../generated/scene-projections.mjs';

export function waterIndex(triangles) {
  const cells=new Map();
  for(const triangle of triangles){
    const [[ax,ay],[bx,by],[cx,cy]]=triangle;
    const {firstI,lastI,firstJ,lastJ}=shoreBounds(ax,ay,bx,by,cx,cy);
    for(let i=firstI;i<=lastI;i++){
      if(!cells.has(i))cells.set(i,new Map());
      const column=cells.get(i);
      for(let j=firstJ;j<=lastJ;j++){
        if(!column.has(j))column.set(j,[]);
        column.get(j).push(triangle);
      }
    }
  }
  return (east,north)=>{
    const {i,j}=shoreCell(east,north);
    return cells.get(i)?.get(j)?.some(([[ax,ay],[bx,by],[cx,cy]])=>
      shoreContact(ax,ay,bx,by,cx,cy,east,north).wet) ?? false;
  };
}

export function bindWater(session,contains,names) {
  const mask=new Float64Array(4);
  const inputs=session.bind_inputs(JSON.stringify([1,2,3,4].map(i=>`overWater[${i}]`)));
  const slots=[1,2,3].flatMap(i=>[1,2].map(j=>names.indexOf(`collisionWheels[${i},${j}]`)));
  if(slots.includes(-1))throw Error('Water contact requires wheel positions');
  return (east,north,points)=>{
    let changed=false;
    for(let i=0;i<4;i++){
      const value=Number(i===0?contains(east,north):contains(points[slots[2*i-2]],points[slots[2*i-1]]));
      if(value!==mask[i])changed=true;
      mask[i]=value;
    }
    if(changed)session.write_bound(inputs,mask);
  };
}
