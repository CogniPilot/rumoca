// Modified by Rumoca for the island survey limits.
import {wreckSites} from './red-sea-sites.mjs';
import {sonarPanel,SonarSetup,MapScreen,SonarBand,SonarChart,SonarContour,SonarCrossing,SonarFix,SonarWreck}
  from './gui-charts.mjs';

// A ray crosses the cove several times. Join intersections on shared
// edges of the survey triangles to follow the inlet all the way around.
function surveyContour(shelf,level){
  const {center:[cx,cy],columns,rows,width,height}=shelf;
  shelf.plane(cx,cy);
  const values=shelf.samples,stride=columns+1,edges=new Map(),points=new Map();
  function crossing(a,b){
    if(a>b)[a,b]=[b,a];
    const key=a*values.length+b;
    if(!points.has(key)){
      const {east,north}=SonarCrossing({a,b,valueA:values[a],valueB:values[b],level,columns,rows,width,height,cx,cy});
      points.set(key,[east,north]);
    }
    return key;
  }
  function triangle(a,b,c){
    const sa=values[a]>=level,sb=values[b]>=level,sc=values[c]>=level;
    if(sa===sb&&sb===sc)return;
    const join=(u,v)=>{if(!edges.has(u))edges.set(u,[]);edges.get(u).push(v);};
    const u=sa!==sb?crossing(a,b):crossing(a,c);
    const v=sb!==sc?crossing(b,c):crossing(a,c);
    join(u,v);join(v,u);
  }
  for(let j=0;j<rows;j++)for(let i=0;i<columns;i++){
    const k=j*stride+i;
    triangle(k,k+1,k+stride);triangle(k+1,k+stride,k+stride+1);
  }
  let coast=[];
  for(const first of edges.keys()){
    const chain=[];
    let k=first;
    while(edges.has(k)){
      chain.push(points.get(k));
      const [a,b]=edges.get(k);
      edges.delete(k);
      k=edges.has(a)?a:b;
    }
    if(chain.length>coast.length)coast=chain;
  }
  return coast;
}

export function contour({center,height,shelf},level){
  if(shelf?.plane)return surveyContour(shelf,level);
  const [cx,cy]=center;
  const ray=(index,lo=0,hi=0)=>SonarContour({index,lo,hi,cx,cy,survey:Number(!!shelf),
    width:shelf?.width??0,height:shelf?.height??0});
  return Array.from({length:ray(0).count},(_,i)=>{
    const {limit,iterations}=ray(i);
    let lo=0,hi=limit;
    for(let j=0;j<iterations;j++){
      const {mid,sampleX,sampleY}=ray(i,lo,hi);
      if(height(sampleX,sampleY)>=level)lo=mid;else hi=mid;
    }
    const {east,north}=ray(i,lo,hi);
    return [east,north];
  });
}

export function cruiserChart(canvas,fitButton,terrain){
  const c=canvas.getContext('2d'),{width:w,height:h}=canvas;
  const fan=SonarSetup({});
  const bands=[[fan.deep,sonarPanel.deep],[fan.shoal,sonarPanel.shoal],[fan.shallow,sonarPanel.shallow],[0,sonarPanel.land]];
  let contours,scan,fit=false;
  function draw(){
    if(!scan)return;
    const {pose,range,points}=scan;
    const [east,north,,roll,pitch,yaw]=pose;
    const chart=SonarChart({east,north,yaw,rangeM:range,width:w,height:h,fit:Number(fit)});
    const {centerEast,centerNorth,grid,startE,startN,bar,scale}=chart;
    const project=(east,north)=>MapScreen({east,north,centerEast,centerNorth,width:w,height:h,scale});
    function echo(ahead,port,up){
      const {fixEast,fixNorth}=SonarFix({east,north,roll,pitch,yaw,ahead,port,up});
      return project(fixEast,fixNorth);
    }
    c.fillStyle=sonarPanel.water;c.fillRect(0,0,w,h);
    c.lineWidth=1;c.strokeStyle='#426d7b33';
    c.beginPath();
    for(let e=startE; ;e+=grid){
      const {x}=project(e,north);
      if(!(x<w))break;
      c.moveTo(x,0);c.lineTo(x,h);
    }
    for(let n=startN; ;n-=grid){
      const {y}=project(east,n);
      if(!(y<h))break;
      c.moveTo(0,y);c.lineTo(w,y);
    }
    c.stroke();
    contours??=bands.map(([level,fill])=>({level,fill,points:contour(terrain,level)}));
    for(const {level,fill,points} of contours){
      c.beginPath();
      points.forEach(([e,n],i)=>{const {x,y}=project(e,n);if(i===0)c.moveTo(x,y);else c.lineTo(x,y);});
      c.closePath();c.fillStyle=fill;c.fill();
      c.strokeStyle=level===0?'#786d4f':'#557e83';c.stroke();
      const {label,metres}=SonarBand({level,scale,count:points.length});
      if(points[label]){
        const {x,y}=project(...points[label]);
        c.font='600 13px system-ui';c.fillStyle='#284e5b';c.fillText(String(metres),x+4,y+5);
      }
    }

    const {x,y}=echo(0,0,0);
    c.beginPath();c.moveTo(x,y);
    c.arc(x,y,chart.reach,chart.startAngle,chart.endAngle);
    c.closePath();c.fillStyle='#245eab28';c.strokeStyle='#215c8b';c.lineWidth=1.6;c.fill();c.stroke();
    c.beginPath();c.moveTo(x,y);c.lineTo(x+chart.leadX,y+chart.leadY);c.stroke();
    for(const point of points){
      if(point.kind===fan.seabed)continue;
      const {x,y}=echo(...point.xyz);
      c.fillStyle=point.kind===fan.structure?'#744260':'#a64918';
      c.fillRect(x-chart.echoHalf,y-chart.echoHalf,chart.echoSize,chart.echoSize);
    }

    c.strokeStyle='#6a3d67';c.lineWidth=1.6;c.setLineDash([4,3]);
    c.font='600 14px system-ui';c.fillStyle='#553251';
    for(const site of wreckSites){
      const {x,y}=project(site.east,site.north);
      const b=SonarWreck({x,y,halfLength:site.halfLength,halfBeam:site.halfBeam,scale});
      c.strokeRect(b.left,b.top,b.width,b.height);
      c.fillText(site.name,b.left,b.textY);
    }
    c.setLineDash([]);
    const boat=project(east,north);
    c.save();c.translate(boat.x,boat.y);c.rotate(chart.heading);
    const {bowY,beam,sternY,notchY}=chart;
    c.beginPath();c.moveTo(0,bowY);c.lineTo(beam,sternY);c.lineTo(0,notchY);c.lineTo(-beam,sternY);c.closePath();
    c.fillStyle='#152c42';c.strokeStyle='#f4ffff';c.lineWidth=1.5;c.fill();c.stroke();c.restore();

    c.fillStyle='#193a4b';c.font='700 16px system-ui';c.fillText('N',chart.northX,chart.northY);
    c.beginPath();c.moveTo(chart.tipX,chart.tipY);c.lineTo(chart.tailLeft,chart.tailY);c.lineTo(chart.tailRight,chart.tailY);c.closePath();c.fill();
    c.fillRect(16,38,bar,2);c.fillRect(16,34,2,8);c.fillRect(chart.barEnd,34,2,8);
    c.font='600 14px system-ui';c.fillText(grid+' m',16,30);
    c.textAlign='right';c.fillText(sonarPanel.units,chart.unitsX,chart.unitsY);c.textAlign='left';
  }
  fitButton.addEventListener('click',()=>{
    fit=!fit;fitButton.setAttribute('aria-pressed',String(fit));draw();
  });
  return (pose,range,points=[])=>{scan={pose,range,points};draw();};
}
