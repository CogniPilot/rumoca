// Local metres from the centre of the front threshold.
export const upstairs=2.74, attic=5.49, eave=5.6, gallery=10.41, wallThickness=.22;
export const stairs={x:2.5,half:.61,start:1,end:4.52,count:16,nosing:.025,tread:.038};
export const atticStairs={half:.51,start:-4.18,end:-.33,count:16};
export const spiral={count:60,turn:20,start:.43,outer:1.36};
export const dormer={halfWidth:.93,back:1.55};
const tau=2*Math.PI;
export const chimney={width:.76,depth:.62,shoulder:8.08,crown:8.34,top:8.88};
export const roofRidge=7.55,roofPitch=.7;

// Local +y points into the room. The hearth and roof pot share this axis.
export function fireplaceSites(depth){
  return [{x:-2.43,y:.53,angle:0},{x:4.47,y:depth/2,angle:Math.PI/2}];
}

export function houseSlabs(depth){
  const {x,half,start,end}=stairs;
  return [[-5,x-half,0,depth],[x+half,5,0,depth],[x-half,x+half,0,start],[x-half,x+half,end,depth]];
}

export function atticSlabs(depth){
  const {half,start,end}=atticStairs, middle=depth/2;
  return [[-5,start,0,depth],[end,5,0,depth],
    [start,end,0,middle-half],[start,end,middle+half,depth]];
}

export function mainRoofSections(depth){
  const ridge=depth/2, {halfWidth,back}=dormer;
  return [[-5.39,-halfWidth,-.39,ridge],[-halfWidth,halfWidth,-.39,0],
    [-halfWidth,halfWidth,back,ridge],[halfWidth,5.39,-.39,ridge],
    [-5.39,5.39,ridge,depth+.39]];
}

// Choose the tread on the actor's turn of the spiral, including when descending.
export function stationHeight(s,e,n,z=s.deck,slope){
  const {tower:[tx,ty],porch:{west,east,back},deck,north}=s;
  const h=z-deck,dx=e-tx,dy=n-ty,r=Math.hypot(dx,dy);
  if(r<=s.radius){
    const {outer,start,turn,count}=spiral;
    const angle=((Math.atan2(dy,dx)-start)/tau+1)%1;
    if(r>.17&&r<outer+.03){
      const lap=gallery*turn/count;
      const t=Math.round(h/lap-angle)+angle;
      if(t>=0&&t<=count/turn&&Math.abs(h-t*lap)<lap/2){
        if(slope){
          slope[0]=-dy*lap/(tau*r*r);
          slope[1]=dx*lap/(tau*r*r);
        }
        return deck+t*lap;
      }
    }
    return deck+(h>gallery-1.4?gallery:0);
  }
  if(e>tx&&e<west&&Math.abs(dy)<.95)return deck;
  if(e<west||e>east||n<back||n>north)return null;
  const y=n-back,x=e-(west+east)/2;
  const {half,start,end}=atticStairs;
  if(h>upstairs-.25&&Math.abs(y-(north-back)/2)<half&&x>=start&&x<=end){
    const rate=(attic-upstairs)/(end-start);
    if(slope)slope[0]=rate;
    return deck+upstairs+(x-start)*rate;
  }
  if(h>(attic+upstairs)/2)return deck+attic;
  if(Math.abs(x-stairs.x)<stairs.half&&y>=stairs.start&&y<stairs.end){
    const rate=upstairs/(stairs.end-stairs.start);
    if(slope)slope[1]=rate;
    return deck+(y-stairs.start)*rate;
  }
  return deck+(h>upstairs/2?upstairs:0);
}

export function roomBounds(s){
  const {porch:{west,east,back},deck,north,tower:[x,y]}=s;
  const cx=(west+east)/2,rows=[];
  function wall(a,b,c,d,lo=0,hi=5.4){
    rows.push([(a+b)/2,(c+d)/2,deck+(lo+hi)/2,(b-a)/2,(d-c)/2,(hi-lo)/2,0]);
  }
  wall(west,cx-.65,back,back+.22);
  wall(cx+.65,east,back,back+.22);
  wall(cx-.65,cx+.65,back,back+.22,2.3);
  wall(west,east,north-.22,north);
  wall(east-.22,east,back,north);
  wall(west,west+.22,back,y-.76);
  wall(west,west+.22,y+.76,north);
  wall(west,west+.22,y-.76,y+.76,2.37);
  for(const side of [-1,1]){
    const u=y+side*.88;
    wall(x+2,west,u-.115,u+.115,0,2.55);
  }
  wall(cx+stairs.x-stairs.half-.045,cx+stairs.x-stairs.half+.03,back+stairs.start,back+stairs.end,0,upstairs+.91);
  wall(cx+stairs.x+stairs.half-.03,cx+stairs.x+stairs.half+.045,back+stairs.start,back+stairs.end,0,upstairs+.91);
  // Ground-level doorway faces east towards the keeper's house.
  for(let i=0;i<16;i++){
    const a=i*tau/16;
    const bottom=i===0?2.4:0;
    rows.push([x+2.32*Math.cos(a),y+2.32*Math.sin(a),deck+(bottom+gallery)/2,.13,.47,(gallery-bottom)/2,a]);
  }
  wall(x-.135,x+.135,y-.135,y+.135,0,gallery+1.2);
  return rows;
}
