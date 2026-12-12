const turn=2*Math.PI;
const wrap=angle=>((angle%turn)+turn)%turn;

function mastCoordinate(stations,z,axis){
  if(!stations)return axis===0?.44-.112*(z-.443):0;
  let lower=0;
  while(lower+6<stations.length&&z>stations[lower+5])lower+=3;
  const fraction=Math.max(0,Math.min(1,(z-stations[lower+2])/(stations[lower+5]-stations[lower+2])));
  return stations[lower+axis]+fraction*(stations[lower+3+axis]-stations[lower+axis]);
}

// Render an unobstructed sheet between its measured endpoints. Two straight
// legs meet a short circular arc around the mast's moving centreline.
export function routeMastSheet(from,to,sag,stations,radius,points,priorSide){
  const bottom=stations?.[2]??.443;
  if(Math.max(from.z,to.z)<bottom)return 0;
  const ax=from.x-mastCoordinate(stations,from.z,0),ay=from.y-mastCoordinate(stations,from.z,1);
  const bx=to.x-mastCoordinate(stations,to.z,0),by=to.y-mastCoordinate(stations,to.z,1);
  const dx=bx-ax,dy=by-ay,lengthSquared=dx*dx+dy*dy;
  if(!lengthSquared)return 0;
  const near=Math.max(0,Math.min(1,-(ax*dx+ay*dy)/lengthSquared));
  if((ax+near*dx)**2+(ay+near*dy)**2>=radius*radius)return 0;
  const ar=Math.hypot(ax,ay),br=Math.hypot(bx,by);
  const clearance=Math.min(radius,ar,br);
  if(clearance<.001)return 0;
  const a=Math.atan2(ay,ax),b=Math.atan2(by,bx);
  const ao=Math.acos(clearance/ar),bo=Math.acos(clearance/br);
  const counterclockwise=wrap(b-bo-a-ao),clockwise=wrap(a-ao-b-bo);
  const side=Math.abs(counterclockwise-clockwise)*clearance<.025&&priorSide?priorSide:
    counterclockwise<=clockwise?1:-1;
  const start=a+side*ao,sweep=side===1?counterclockwise:clockwise;
  const first=Math.sqrt(ar*ar-clearance*clearance),last=Math.sqrt(br*br-clearance*clearance);
  const arc=sweep*clearance,distance=first+arc+last,count=points.length/3;
  if(distance<.001)return 0;
  const before=Math.floor((count-1)/4),after=count-1-before,spans=after-before;
  const enterX=clearance*Math.cos(start),enterY=clearance*Math.sin(start);
  const exitX=clearance*Math.cos(start+side*sweep),exitY=clearance*Math.sin(start+side*sweep);
  for(let i=0;i<count;i++){
    let x,y,along;
    if(i<=before){
      const local=i/before;
      x=ax+local*(enterX-ax);y=ay+local*(enterY-ay);along=local*first;
    }else if(i<after){
      const local=(i-before)/spans,angle=start+side*local*sweep;
      x=clearance*Math.cos(angle);y=clearance*Math.sin(angle);along=first+local*arc;
    }else{
      const local=(i-after)/(count-1-after);
      x=exitX+local*(bx-exitX);y=exitY+local*(by-exitY);along=first+arc+local*last;
    }
    const fraction=along/distance;
    const z=from.z+fraction*(to.z-from.z)-4*fraction*(1-fraction)*sag;
    const offset=3*i;
    points[offset]=mastCoordinate(stations,z,0)+x;
    points[offset+1]=mastCoordinate(stations,z,1)+y;
    points[offset+2]=z;
  }
  points[0]=from.x;points[1]=from.y;points[2]=from.z;
  const end=points.length-3;
  points[end]=to.x;points[end+1]=to.y;points[end+2]=to.z;
  return side;
}
