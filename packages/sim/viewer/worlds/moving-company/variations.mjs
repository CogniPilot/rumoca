// SPDX-License-Identifier: Apache-2.0
export const boxes = [
  ['Standard','M','#27619b'], ['Compact','XS','#af4829'], ['Small','S','#297356'],
  ['Medium','M','#3150a5'], ['Large','L','#924426'], ['Extra large','XL','#38416d'],
];
const routeNames = ['Straight','Quarter turn','Switchback','Offset','Three turns'];
export const title = data => routeNames[Math.abs(data.route)] + (data.route ? (data.route<0?' right':' left') : '');

export function variation(base, id, columns=64) {
  if (!id) return course(base,{finish:0,n:base.steps.length,run:2*base.steps[0][3],
    rise:2*base.steps[0][5],width:2*base.steps[0][4],depth:base.landing[3]*2,
    span:base.landing[4]*2,kind:0,mass:base.cartonMass,route:0});
  let state = id;
  const integer = (a,b) => {
    state = (Math.imul(state,1664525)+1013904223)>>>0;
    return Math.floor(state/4294967296*(b-a+1))+a;
  };
  // Neighbouring two-by-two islands contrast tall and short flights. The
  // handedness changes between islands, independent of the individual box.
  const col=id%columns, row=Math.floor(id/columns);
  const x=Math.floor(col/2), y=Math.floor(row/2);
  const group=(x+3*y)%8;
  const n=[5,12,7,10,6,11,8,9][group];
  const route=[0,4,1,-2,0,-3,2,-1,0,3,-1,2,0,-4,-2,1][(x+5*y)%16];
  const run=integer(30,37)/100, rise=integer(11,18)/100;
  const width=integer(12,18)/10, depth=integer(19,26)/10, span=integer(20,27)/10;
  const kind=(x+2*y+col%2+3*(row%2))%boxes.length;
  const mass=integer(2,kind>=4?10:20)/2;
  return course(base,{finish:(col+3*row+x+y)%8,n,run,rise,width,depth,span,kind,mass,route});
}

// Axis-aligned collision rows follow MovingCompany.Layout.blocks. Each change
// in direction pivots about the centre of a level, square intermediate landing.
export function course(base, p) {
  const {n,run,rise,width,depth,span,kind,mass,route}=p;
  const turns=Math.abs(route)===4 ? 3 : Math.min(2,Math.abs(route));
  const steps=[], pads=[], solids=[], path=[];
  let x=0, y=0, dx=1, dy=0, k=0;
  const pad=width+.32;
  function advance(length) { x+=dx*length; y+=dy*length; }
  function add(length,breadth,top,isPad) {
    advance(length/2);
    const row=[x,y,top/2,(dx?length:breadth)/2,(dy?length:breadth)/2,top/2,0];
    solids.push(row);
    (isPad?pads:steps).push(row);
    path.push({x,y,top,dx,dy,isPad});
    return row;
  }
  for(let i=1;i<=n;i++){
    add(run,width,i*rise,false);
    advance(run/2);
    if(k<turns && i===Math.floor(n*(k+1)/(turns+1))){
      add(pad,pad,i*rise,true);
      k++;
      const move=Math.sign(route)*(Math.abs(route)>=3 && k===2?-1:1);
      [dx,dy]=[-dy*move,dx*move];
      advance(pad/2);
    }
  }
  const landing=add(depth,span,n*rise,true);
  const offset=depth/2-(base.landing[0]+base.landing[3]-base.pickup[0]);
  const pickup=[x+dx*offset,y+dy*offset];
  const cartonSize=base.cartonSizes[kind];
  const bounds=[base.destination[0]-.38,-1.25,0,.42];
  for(const [a,b,,hx,hy] of solids){
    bounds[0]=Math.min(bounds[0],a-hx);
    bounds[1]=Math.min(bounds[1],b-hy);
    bounds[2]=Math.max(bounds[2],a+hx);
    bounds[3]=Math.max(bounds[3],b+hy);
  }
  return {...base,...p,steps,pads,solids,path,turns,landing,pickup,bounds,yaw:Math.atan2(dy,dx),
    cartonSize,cartonMass:mass};
}
