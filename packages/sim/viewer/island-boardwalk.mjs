import {pierDecks} from './ocean-pier.mjs';

// ENU survey of the southern headland. Leave clearance for the trunks on
// either side and keep the bridge to the landing pad at its original height.
export function surveyBoardwalk(layout,ground){
  if(layout.beachRamp)return layout;
  const halfWidth=layout.halfWidth*2,z=layout.deckHeight;
  const west=24,east=49.3,south=layout.helipadSpurBounds[3]+halfWidth,north=48.3,r=3.8;
  const points=[],normals=[];
  const add=(x,y,u,v)=>{points.push([x,y,z]);normals.push([u,v]);};
  function straight(x,y,u,v,length){
    const n=Math.ceil(length/.16);
    for(let i=0;i<n;i++)add(x+u*i*length/n,y+v*i*length/n,v,-u);
  }
  function corner(x,y,start){
    for(let i=0;i<38;i++){
      const angle=(start+i/38)*Math.PI/2,u=Math.cos(angle),v=Math.sin(angle);
      add(x+r*u,y+r*v,u,v);
    }
  }
  straight(36,south,1,0,east-r-36);
  corner(east-r,south+r,-1);
  straight(east,south+r,0,1,north-south-2*r);
  corner(east-r,north-r,0);
  straight(east-r,north,-1,0,east-west-2*r);
  corner(west+r,north-r,1);
  straight(west,north-r,0,-1,north-south-2*r);
  corner(west+r,south+r,2);
  straight(west+r,south,1,0,36-west-r);
  const sections=points.map(([x,y],i)=>[-halfWidth,halfWidth].map(h=>
    [x+h*normals[i][0],y+h*normals[i][1],z]));
  const ramp=beachRamp(sections,ground,layout.helipadSpurBounds[3]);
  const porch={west:34,east:44,front:south+halfWidth,back:40.55};
  const station={porch,north:46.1,tower:[30.8,42.75],radius:2.56,deck:z,
    columns:[-4.9,-2.96,-1.14,1.14,2.96,4.9]};
  // Survey the entire building footprint, including the flared tower foot.
  let lowest=z;
  for(let x=station.tower[0]-3.25;x<=porch.east+.5;x+=.25){
    for(let y=porch.front-.5;y<=station.north+.6;y+=.25)lowest=Math.min(lowest,ground(x,y));
  }
  station.footing=lowest-.6;
  ramp.patches.push({x0:porch.west,x1:porch.east,y0:porch.front,y1:porch.back,
    sw:z,se:z,nw:z,ne:z,alongX:true});
  const exits=[ramp.rails];
  for(const [x,y] of [[33.6,south-halfWidth],[east+halfWidth,43],[35,north+halfWidth]]){
    const outer=sections.map(pair=>pair[1]);
    const key=([u,v])=>Math.hypot(u-x,v-y);
    const middle=outer.reduce((i,p,j)=>key(p)<key(outer[i])?j:i,0);
    const [dx,dy]=normals[middle],a=outer[middle-5],b=outer[middle+5];
    const reach=4.8;
    const foot=p=>[p[0]+dx*reach,p[1]+dy*reach];
    const bottom=(ground(...foot(a))+ground(...foot(b)))/2;
    const count=Math.ceil((z-bottom)/.16);
    const at=(p,i)=>[p[0]+dx*reach*i/count,p[1]+dy*reach*i/count,z-(z-bottom)*i/count];
    exits.push([a,b].map(p=>[p,at(p,count)]));
    for(let i=0;i<count;i++){
      const [x0,y0,h]=at(a,i),[x1,y1]=at(b,i+1);
      const height=h-(z-bottom)/(2*count);
      ramp.patches.push({x0:Math.min(x0,x1),x1:Math.max(x0,x1),y0:Math.min(y0,y1),y1:Math.max(y0,y1),
        sw:height,se:height,nw:height,ne:height,alongX:!!dx,step:true});
    }
  }
  return {...layout,centerline:JSON.stringify(points),deckNormals:JSON.stringify(normals),
    halfWidth,station,beachRamp:{patches:ramp.patches,exits,station}};
}

// Switch back around the palm on the south slope. Rectangular flights and
// level turns are shared by the survey, walking contacts and drone solids.
function beachRamp(sections,ground,edge){
  const outer=sections.map(row=>row[1]);
  const nearest=x=>outer.reduce((best,p)=>Math.hypot(p[0]-x,p[1]-edge)<
    Math.hypot(best[0]-x,best[1]-edge)?p:best);
  const a=nearest(38.1),b=nearest(39.45);
  const [west,,high]=a,east=b[0],width=east-west;
  const north=a[1],south=north-width,turn=48.15,end=40.6;
  const beach=31.15-width/2,inner=beach+width;
  const upper=2.57,lower=2.17;
  const patches=[];
  function deck(x0,x1,y0,y1,sw,se,nw,ne,alongX){
    patches.push({x0,x1,y0,y1,sw,se,nw,ne,alongX});
  }
  deck(west,east,south,north,high,high,high,high,false);
  deck(east,turn,south,north,high,upper,high,upper,true);
  deck(turn,turn+width,south,north,upper,upper,upper,upper,false);
  deck(turn,turn+width,inner,south,lower,lower,upper,upper,false);
  deck(turn,turn+width,beach,inner,lower,lower,lower,lower,false);
  const low=ground(end,beach),top=ground(end,inner);
  deck(end,turn,beach,inner,low,lower,top,lower,true);
  // The lower landing turns onto the jetty while the stairs still open onto sand.
  const [pierWest,,,jetty,level]=pierDecks[0],westPier=pierWest+.1;
  deck(westPier,end,beach,inner,low,low,top,top,false);
  deck(westPier,end,jetty,beach,level,level,low,low,false);
  const rails=[
    [a,[west,south,high],[east,south,high],[turn,south,upper],[turn,inner,lower],[end,inner,top],[westPier,inner,top],[westPier,beach,low],[westPier,jetty,level]],
    [b,[turn,north,upper],[turn+width,north,upper],
      [turn+width,south,upper],[turn+width,inner,lower],[turn+width,beach,lower],
      [turn,beach,lower],[end,beach,low],[end,jetty,level]]
  ];
  return {patches,rails};
}

export function rampHeight(p,x,y,slope){
  const {x0,x1,y0,y1,sw,se,nw,ne}=p;
  const u=(x-x0)/(x1-x0),v=(y-y0)/(y1-y0);
  if(slope){
    slope[0]=((se-sw)*(1-v)+(ne-nw)*v)/(x1-x0);
    slope[1]=((nw-sw)*(1-u)+(ne-se)*u)/(y1-y0);
  }
  return (sw*(1-u)+se*u)*(1-v)+(nw*(1-u)+ne*u)*v;
}

export function rampSolids(patches){
  const rows=[];
  for(const p of patches){
    const {x0,x1,y0,y1,alongX}=p;
    // One plane can span several planks. Keep each solid inside the aircraft's
    // corner-based broad phase and subdivide patches with changing cross-slope.
    const planar=Math.abs(p.sw+p.ne-p.se-p.nw)<1e-8;
    const count=Math.ceil((alongX?x1-x0:y1-y0)/(planar?7.5:1.6));
    for(let i=0;i<count;i++){
      const row=[];
      for(const [a,b] of [[0,0],[1,0],[0,1],[1,1]]){
        const x=x0+(x1-x0)*(alongX?(i+a)/count:a);
        const y=y0+(y1-y0)*(alongX?b:(i+b)/count);
        row.push(x,y,rampHeight(p,x,y));
      }
      rows.push([...row,p.step?.18:.06]);
    }
  }
  return rows;
}
