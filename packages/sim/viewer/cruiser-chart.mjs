// Modified by Rumoca for the island survey limits.
import {wreckSites} from './red-sea-sites.mjs';
import {sonarHalfBearing,sonarMount} from './cruiser-sonar-view.mjs';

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
      const t=(level-values[a])/(values[b]-values[a]);
      const u=a%stride+t*(b%stride-a%stride);
      const v=Math.floor(a/stride)+t*(Math.floor(b/stride)-Math.floor(a/stride));
      points.set(key,[cx+width*(u/columns-.5),cy+height*(v/rows-.5)]);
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
  const count=shelf?288:96;
  return Array.from({length:count},(_,i)=>{
    const angle=2*Math.PI*i/count,x=17*Math.cos(angle),y=11*Math.sin(angle);
    let lo=0,hi=shelf?Math.min(shelf.width/Math.abs(x),shelf.height/Math.abs(y))/2:3;
    for(let j=0;j<14;j++){
      const mid=(lo+hi)/2;
      if(height(mid*x,mid*y)>=level)lo=mid;else hi=mid;
    }
    return [center[0]+lo*x,center[1]+lo*y];
  });
}

function eastNorth(pose,ahead,port,up){
  const [e,n,,roll,pitch,yaw]=pose;
  const y=Math.cos(roll)*port-Math.sin(roll)*up;
  const z=Math.sin(roll)*port+Math.cos(roll)*up;
  const x=Math.cos(pitch)*ahead+Math.sin(pitch)*z;
  return [e+Math.cos(yaw)*x-Math.sin(yaw)*y,n+Math.sin(yaw)*x+Math.cos(yaw)*y];
}

export function cruiserChart(canvas,fitButton,terrain){
  const c=canvas.getContext('2d'),{width:w,height:h}=canvas;
  const bands=[[-10,'#a9d1d8'],[-6,'#c0dfe1'],[-3,'#daebe5'],[0,'#eddfb5']];
  let contours,scan,fit=false;
  function draw(){
    if(!scan)return;
    const {pose,range,points}=scan;
    const [east,north,,,,yaw]=pose;
    const offset=fit ? .38*range : 0,scale=w/(fit?Math.max(200,2.35*range):200);
    const focusE=east+offset*Math.cos(yaw),focusN=north+offset*Math.sin(yaw);
    const px=e=>w/2+(e-focusE)*scale,py=n=>h/2-(n-focusN)*scale;
    c.fillStyle='#91bdcd';c.fillRect(0,0,w,h);
    const grid=fit&&range>=200?100:25;
    c.lineWidth=1;c.strokeStyle='#426d7b33';
    c.beginPath();
    for(let e=Math.ceil((focusE-w/(2*scale))/grid)*grid;px(e)<w;e+=grid){
      c.moveTo(px(e),0);c.lineTo(px(e),h);
    }
    for(let n=Math.floor((focusN+h/(2*scale))/grid)*grid;py(n)<h;n-=grid){
      c.moveTo(0,py(n));c.lineTo(w,py(n));
    }
    c.stroke();
    contours??=bands.map(([level,fill])=>({level,fill,points:contour(terrain,level)}));
    for(const {level,fill,points} of contours){
      c.beginPath();
      points.forEach(([e,n],i)=>{if(i===0)c.moveTo(px(e),py(n));else c.lineTo(px(e),py(n));});
      c.closePath();c.fillStyle=fill;c.fill();
      c.strokeStyle=level===0?'#786d4f':'#557e83';c.stroke();
      if(level<0&&scale>1){
        const [e,n]=points[Math.floor(points.length*(level===-3?60:level===-6?71:82)/96)];
        c.font='600 13px system-ui';c.fillStyle='#284e5b';c.fillText(String(-level),px(e)+4,py(n)+5);
      }
    }

    const [e,n]=eastNorth(pose,...sonarMount),x=px(e),y=py(n),heading=-yaw;
    c.beginPath();c.moveTo(x,y);
    c.arc(x,y,range*scale,heading-sonarHalfBearing,heading+sonarHalfBearing);
    c.closePath();c.fillStyle='#245eab28';c.strokeStyle='#215c8b';c.lineWidth=1.6;c.fill();c.stroke();
    c.beginPath();c.moveTo(x,y);c.lineTo(x+Math.cos(yaw)*range*scale,y-Math.sin(yaw)*range*scale);c.stroke();
    for(const point of points){
      if(point.kind===1)continue;
      const [a,p,u]=point.xyz,[ee,nn]=eastNorth(pose,a+sonarMount[0],p+sonarMount[1],u+sonarMount[2]);
      c.fillStyle=point.kind===2?'#744260':'#a64918';
      c.fillRect(px(ee)-1.4,py(nn)-1.4,2.8,2.8);
    }

    c.strokeStyle='#6a3d67';c.lineWidth=1.6;c.setLineDash([4,3]);
    c.font='600 14px system-ui';c.fillStyle='#553251';
    for(const site of wreckSites){
      c.strokeRect(px(site.east-site.halfLength),py(site.north+site.halfBeam),2*site.halfLength*scale,2*site.halfBeam*scale);
      c.fillText(site.name,px(site.east-site.halfLength),py(site.north-site.halfBeam)+16);
    }
    c.setLineDash([]);
    c.save();c.translate(px(east),py(north));c.rotate(heading+Math.PI/2);
    c.beginPath();c.moveTo(0,-10);c.lineTo(6,7);c.lineTo(0,4);c.lineTo(-6,7);c.closePath();
    c.fillStyle='#152c42';c.strokeStyle='#f4ffff';c.lineWidth=1.5;c.fill();c.stroke();c.restore();

    c.fillStyle='#193a4b';c.font='700 16px system-ui';c.fillText('N',w-32,28);
    c.beginPath();c.moveTo(w-26,35);c.lineTo(w-31,50);c.lineTo(w-21,50);c.closePath();c.fill();
    const bar=grid*scale;
    c.fillRect(16,38,bar,2);c.fillRect(16,34,2,8);c.fillRect(16+bar,34,2,8);
    c.font='600 14px system-ui';c.fillText(grid+' m',16,30);
    c.textAlign='right';c.fillText('Depths in m',w-16,h-17);c.textAlign='left';
  }
  fitButton.addEventListener('click',()=>{
    fit=!fit;fitButton.setAttribute('aria-pressed',String(fit));draw();
  });
  return (pose,range,points=[])=>{scan={pose,range,points};draw();};
}
