import {sonarPanel,SonarSetup,SonarEdge,SonarFace,SonarRing,SonarScreen,SonarHit} from './gui-charts.mjs';

export const fan=SonarSetup({});
export const sonarRanges=[fan.nearRange,fan.middleRange,fan.farRange];
export const sonarHalfBearing=fan.halfBearing;
export const sonarMount=[fan.mountX,fan.mountY,fan.mountZ];
const {bearings,elevations,guideSteps}=fan;
const depths=[fan.guide1,fan.guide2,fan.guide3];
const colours=['',sonarPanel.bottomInk,sonarPanel.structureInk,sonarPanel.fishInk,sonarPanel.animalInk];

export function sonarEdge(a,b){
  const [ax,ay,az]=a.xyz,[bx,by,bz]=b.xyz;
  return SonarEdge({ax,ay,az,bx,by,bz,rangeA:a.r,rangeB:b.r,kind:a.kind});
}

// Join neighboring returns of the same kind. Missing beams and discontinuities
// leave gaps where the sonar has no continuous surface measurement.
export function sonarFaces(points){
  const beams=new Array(bearings*elevations),faces=[];
  for(const point of points)if(point.kind<=fan.structure)beams[point.beam]=point;
  function triangle(a,b,c){
    if(a&&b&&c&&a.kind===b.kind&&a.kind===c.kind&&sonarEdge(a,b).joined&&sonarEdge(b,c).joined&&sonarEdge(c,a).joined){
      faces.push([a,b,c]);
    }
  }
  for(let row=0;row<elevations-1;row++){
    for(let column=0;column<bearings-1;column++){
      const i=row*bearings+column;
      const a=beams[i],b=beams[i+1],c=beams[i+bearings],d=beams[i+bearings+1];
      triangle(a,b,c);triangle(b,d,c);
    }
  }
  return faces;
}

function layer(face){
  const [a,b,c]=face;
  const [ax,ay,az]=a.xyz,[bx,by,bz]=b.xyz,[cx,cy,cz]=c.xyz;
  const {red,green,blue,depth}=SonarFace({ax,ay,az,bx,by,bz,cx,cy,cz,kind:a.kind,
    depthA:a.screen[2],depthB:b.screen[2],depthC:c.screen[2]});
  return {face,depth,colour:'rgb('+[red,green,blue].join(',')+')'};
}

function line(c,points){
  c.beginPath();
  c.moveTo(points[0][0],points[0][1]);
  for(let i=1;i<points.length;i++)c.lineTo(points[i][0],points[i][1]);
  c.stroke();
}

function arc(ring,below,rangeM){
  const points=Array.from({length:fan.guideCount},(_,index)=>SonarRing({rangeM,ring,index,below}));
  const {metres,labelX,labelY}=below?points.at(-1):points[0];
  return {points:points.map(({x,y})=>[x,y]),label:[(below||metres)+' m',labelX,labelY]};
}

const origin=SonarScreen({ahead:0,port:0,up:0,rangeM:fan.nearRange,kind:0});
const bow=[origin.x,origin.y];

function guides(c,grid,depthGrid){
  c.lineWidth=1.2;c.strokeStyle='#aac7c477';
  for(const ring of grid)line(c,ring.points);
  const outer=grid.at(-1).points;
  line(c,[outer[0],bow,outer.at(-1)]);
  line(c,[bow,outer[guideSteps]]);
  c.strokeStyle='#b3cfcb4d';
  for(const ring of depthGrid)line(c,ring.points);
  for(const i of [0,guideSteps,fan.guideCount-1])line(c,[outer[i],...depthGrid.map(ring=>ring.points[i])]);

  c.font='600 17px system-ui';
  c.lineWidth=3;c.lineJoin='round';c.strokeStyle=sonarPanel.background;
  function label(text,x,y,fill){
    c.strokeText(text,x,y);c.fillStyle=fill;c.fillText(text,x,y);
  }
  c.textAlign='left';
  for(const ring of grid)label(...ring.label,'#dfeddf');
  c.textAlign='right';
  for(const ring of depthGrid)label(...ring.label,'#a8c4c2');
  c.textAlign='left';

  const [x,y]=bow;
  c.fillStyle='#132a32';c.strokeStyle='#dae7e1';c.lineWidth=1.5;
  c.beginPath();c.moveTo(x,y-11);c.lineTo(x+6,y-1);c.lineTo(x+5,y+8);
  c.lineTo(x-5,y+8);c.lineTo(x-6,y-1);c.closePath();c.fill();c.stroke();
}

export function sonarView(canvas){
  const c=canvas.getContext('2d');
  let points=[],layers=[],range,grid,depthGrid;
  function setRange(metres){
    range=metres;
    grid=[1,2,3,4].map(ring=>arc(ring,0,range));
    depthGrid=depths.map(depth=>arc(4,depth,range));
  }
  setRange(sonarRanges[0]);
  function update(echoes){
    points=echoes;
    const surfaces=sonarFaces(points);
    const covered=new Set(surfaces.flat());
    for(const p of points){
      const [ahead,port,up]=p.xyz;
      const mark=SonarScreen({ahead,port,up,rangeM:range,kind:p.kind});
      p.screen=[mark.x,mark.y,mark.depth];
      p.mark=mark;
    }
    layers=surfaces.map(layer);
    for(const p of points)if(!covered.has(p))layers.push({point:p,depth:p.screen[2]});
    layers.sort((a,b)=>b.depth-a.depth);
  }
  function draw(selected){
    c.fillStyle=sonarPanel.background;c.fillRect(0,0,canvas.width,canvas.height);
    for(const {face,point,colour} of layers){
      if(face){
        c.fillStyle=c.strokeStyle=colour;c.lineWidth=.8;
        c.beginPath();
        for(const [i,p] of face.entries()){
          const [x,y]=p.screen;
          if(i===0)c.moveTo(x,y);else c.lineTo(x,y);
        }
        c.closePath();c.fill();c.stroke();
      }else{
        const {x,y,left,top,right,bottom}=point.mark;
        c.fillStyle=colours[point.kind];c.beginPath();
        c.moveTo(x,top);c.lineTo(right,y);c.lineTo(x,bottom);c.lineTo(left,y);c.closePath();c.fill();
      }
    }
    guides(c,grid,depthGrid);
    if(selected){
      const [x,y]=selected.screen;
      c.strokeStyle=sonarPanel.selectedInk;c.lineWidth=1.6;
      c.beginPath();c.arc(x,y,fan.selectionRadius,0,fan.fullCircle);c.stroke();
    }
    c.font='600 17px system-ui';c.fillStyle='#99bdba';
    c.fillText(sonarPanel.depth,18,330);
    c.textAlign='right';
    c.fillText(sonarPanel.slant+' · '+range+' m',622,330);
    c.textAlign='left';
  }
  function pick(event){
    const rect=canvas.getBoundingClientRect();
    let nearest=Infinity,chosen;
    for(const p of points){
      const [x,y]=p.screen;
      const {score}=SonarHit({x,y,width:canvas.width,height:canvas.height,left:rect.left,top:rect.top,
        displayWidth:rect.width,displayHeight:rect.height,pointerX:event.clientX,pointerY:event.clientY});
      if(score>=0&&score<nearest){nearest=score;chosen=p;}
    }
    return chosen;
  }
  return {setRange,update,draw,pick};
}
