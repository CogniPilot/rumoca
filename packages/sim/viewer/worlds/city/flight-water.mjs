// Shore triangles and contact points use local ENU metres, including openings for bridges.
const cell = coordinate => Math.floor(coordinate / 128);
const key = (i,j) => i*65536+j;
const side = ([ax,ay],[bx,by],x,y) => (bx-ax)*(y-ay)-(by-ay)*(x-ax);

export function waterIndex(triangles) {
  const cells=new Map();
  for(const triangle of triangles){
    const [[a,b],[c,d],[e,f]]=triangle;
    for(let i=cell(Math.min(a,c,e));i<=cell(Math.max(a,c,e));i++){
      for(let j=cell(Math.min(b,d,f));j<=cell(Math.max(b,d,f));j++){
        const id=key(i,j);
        if(!cells.has(id))cells.set(id,[]);
        cells.get(id).push(triangle);
      }
    }
  }
  return (x,y)=>cells.get(key(cell(x),cell(y)))?.some(([a,b,c])=>{
    const u=side(a,b,x,y),v=side(b,c,x,y),w=side(c,a,x,y);
    return (u>=0 && v>=0 && w>=0)||(u<=0 && v<=0 && w<=0);
  }) ?? false;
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
