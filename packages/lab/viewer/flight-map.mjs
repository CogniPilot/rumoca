// SPDX-License-Identifier: Apache-2.0
import {sceneEnu, sceneHeading} from './generated/scene-projections.mjs';
import {acceptsSceneKey} from './presentation-system.mjs';
import {paintRunways, runwayAxes} from './chart-runways.mjs';
import {MapZoom,style} from './gui-charts.mjs';
import widgets from './gui-actions.mjs';

const rad=Math.PI/180, tau=2*Math.PI, size=768, center=size/2;
const wrap=(x,n)=>x-n*Math.floor(x/n);

// Inverse of the scenery service's local, latitude-scaled Mercator chart.
export function chartPoint({latitude,longitude},east,south) {
  const metres=tau*6378137*Math.cos(latitude*rad);
  const u=wrap(.5+longitude/360+east/metres,1);
  const v=.5-Math.asinh(Math.tan(latitude*rad))/tau+south/metres;
  return {u,v,metres,longitude:(u-.5)*360,latitude:Math.atan(Math.sinh(tau*(.5-v)))/rad};
}

export function chartHeading(frame,q) {
  const {east,north,up}=sceneEnu(q.x,q.y,q.z);
  return wrap(frame.angle+sceneHeading(q.w,east,north,up).compass,tau);
}

export function chartRunways(departures=[],x,z,angle,scale) {
  const runways=[];
  // The airport index publishes the two thresholds of each strip in order.
  for(let i=0;i+1<departures.length;i+=2){
    const {east,north,length,width,heading,runway}=departures[i];
    runways.push({pavement:[east,north,Math.PI/2-heading*rad,length,width],
      inset:[0,0],ends:[runway,departures[i+1].runway]});
  }
  const c=Math.cos(angle),s=Math.sin(angle);
  const project=([e,n])=>[center/2+scale*((e-x)*c+(-n-z)*s),center/2+scale*((-n-z)*c-(e-x)*s)];
  const axes=runwayAxes({runways},project,scale);
  for(const axis of axes) {
    const {dx,dy}=axis;
    axis.dx=c*dx+s*dy;
    axis.dy=c*dy-s*dx;
  }
  return axes;
}

function bitmap(side) {
  const canvas=document.createElement('canvas');
  canvas.width=canvas.height=side;
  return canvas;
}

const ink=[
  ['park','#90b690'],['water','#5286ac'],['waterway','#5286ac',2],
  ['apron','#b1baba'],['building','#899599'],['minor','#fffceb',1.5],
  ['major','#929686',5],['major','#ffda94',3],['rail','#767d81',1],
  ['taxiway','#787d80',3],['runway','#47586b',6],
];

function raster({lines}) {
  const tile=bitmap(384), ctx=tile.getContext('2d'), paths=new Map();
  ctx.fillStyle='#d2d9c8';
  ctx.fillRect(0,0,tile.width,tile.height);
  for(const [kind,points] of lines){
    if(!paths.has(kind))paths.set(kind,new Path2D());
    const path=paths.get(kind);
    for(const [i,[x,y]] of points.entries()){
      if(i===0)path.moveTo(x*tile.width,y*tile.height);
      else path.lineTo(x*tile.width,y*tile.height);
    }
  }
  for(const [kind,color,width] of ink){
    const path=paths.get(kind);
    if(!path)continue;
    if(width){ctx.strokeStyle=color;ctx.lineWidth=width;ctx.stroke(path);}
    else {ctx.fillStyle=color;ctx.fill(path,'evenodd');}
  }
  return tile;
}

// Visible instruments share tiles and a fixed number of in-flight requests.
// Ask for missing tiles on the next paint, never queue past aircraft positions.
function tiles(signal,redraw) {
  const cache=new Map(),pending=new Set();
  let revision=0,retry=Infinity;
  async function load(key,z,x,y) {
    pending.add(key);
    try {
      const url=new URL('./earth/map',import.meta.url);
      url.search=new URLSearchParams({z,x,y});
      const response=await fetch(url,{signal});
      if(!response.ok)throw Error(response.statusText);
      const data=await response.json();
      if(!signal.aborted)cache.set(key,{image:raster(data)});
    } catch {
      if(!signal.aborted){
        const next=performance.now()+15000;
        cache.set(key,{retry:next});
        retry=Math.min(retry,next);
      }
    } finally {
      pending.delete(key);
      if(cache.size>48)cache.delete(cache.keys().next().value);
      if(!signal.aborted){revision++;redraw();}
    }
  }
  function get(z,x,y) {
    const key=z+'/'+x+'/'+y;
    const entry=cache.get(key);
    if(entry?.image){
      cache.delete(key);
      cache.set(key,entry);
      return entry.image;
    }
    if(!signal.aborted && pending.size<4 && !pending.has(key) &&
        !(entry?.retry>performance.now()))void load(key,z,x,y);
  }
  signal.addEventListener('abort',()=>cache.clear(),{once:true});
  return {get,get revision(){
    if(performance.now()>=retry){retry=Infinity;revision++;}
    return revision;
  }};
}

function basemap(ctx,source,{u,v,metres},radius,angle) {
  const zoom=Math.max(0,Math.min(14,Math.floor(Math.log2(metres/radius))));
  const n=2**zoom, span=metres/n*center/radius, x=u*n, y=v*n;
  const half=center*(Math.abs(Math.cos(angle))+Math.abs(Math.sin(angle)))/span;
  ctx.fillStyle='#6c8089';
  ctx.fillRect(0,0,size,size);
  ctx.save();
  ctx.translate(center,center);
  ctx.rotate(-angle);
  for(let j=Math.max(0,Math.floor(y-half));j<=Math.min(n-1,Math.floor(y+half));j++){
    for(let i=Math.floor(x-half);i<=Math.floor(x+half);i++){
      const tile=source.get(zoom,wrap(i,n),j);
      if(tile)ctx.drawImage(tile,(i-x)*span-.5,(j-y)*span-.5,span+1,span+1);
    }
  }
  ctx.restore();
}

function paint(screen,source,origin,pose,radius,angle,ownship) {
  const {x,z,heading}=pose, scale=center/radius;
  const stamp=[x,z,radius,angle,ownship&&heading,source.revision].join('/');
  if(screen.stamp===stamp)return;
  const ctx=screen.canvas.getContext('2d');
  const axes=chartRunways(origin.departures,x,z,angle,scale/2);
  basemap(ctx,source,pose,radius,angle);
  ctx.save();
  ctx.scale(2,2);
  paintRunways(ctx,axes,size/2,size/2,[[center/2,center/2]]);
  ctx.restore();
  if(ownship){
    ctx.save();
    ctx.translate(center,center);
    ctx.rotate(heading);
    const marker=new Path2D('M 0 -23 L 16 17 L 0 10 L -16 17 Z');
    ctx.strokeStyle='#fff';ctx.lineWidth=10;ctx.stroke(marker);
    ctx.strokeStyle='#071a25';ctx.lineWidth=5;ctx.stroke(marker);
    ctx.fillStyle='#'+style.position;ctx.fill(marker);
    ctx.restore();
  }
  screen.stamp=stamp;
  screen.revision++;
}

function mapCredit() {
  const credit=document.createElement('small');
  credit.style.cssText='font-size:.73rem;line-height:1.45';
  for(const [name,url] of [['© OpenStreetMap contributors','https://www.openstreetmap.org/copyright'],
    ['OpenFreeMap','https://openfreemap.org/'],['© OpenMapTiles','https://openmaptiles.org/']]){
    const link=document.createElement('a');
    link.href=url;link.target='_blank';link.rel='noopener';link.textContent=name;
    link.style.cssText='display:inline;color:inherit;padding:0;border:0;background:none;text-decoration:underline';
    if(credit.childNodes.length)credit.append(' · ');
    credit.append(link);
  }
  return credit;
}

function panel(overlay,onAction,{canvas,signal,redraw},draw) {
  const panel=document.createElement('section');
  panel.className='session-map';
  panel.hidden=true;
  panel.style.setProperty('--chart-width','min(32rem,55dvh)');
  panel.style.setProperty('--position','#'+style.position);
  const header=document.createElement('header'),readout=document.createElement('output');
  const title=document.createElement('strong');
  title.textContent='OpenStreetMap';
  header.append(title);
  function button(label,text,click) {
    const b=document.createElement('button');
    b.setAttribute('aria-label',label);
    b.textContent=text;
    b.addEventListener('click',()=>{click();canvas.focus({preventScroll:true});},{signal});
    header.append(b);
    return b;
  }
  let steps=0;
  function update(){
    if(!panel.hidden)readout.textContent=draw(4096/2**steps);
  }
  function zoom(delta) {
    steps=MapZoom({prior:steps,delta,limit:style.zoomSteps}).steps;
    less.disabled=steps<=-style.zoomSteps;
    more.disabled=steps>=style.zoomSteps;
    update();
  }
  const less=button(style.zoomOut,'−',()=>zoom(-1));
  const more=button(style.zoomIn,'+',()=>zoom(1));
  const toggle=()=>{onAction('map');update();redraw();};
  button(widgets.close.label,widgets.close.label,toggle);
  overlay.style.cssText='display:block;position:static;width:100%;height:auto;margin-top:.6rem';
  overlay.addEventListener('wheel',event=>{
    event.preventDefault();event.stopPropagation();zoom(-Math.sign(event.deltaY));
  },{signal,passive:false});
  panel.append(header,overlay,readout,mapCredit());
  document.querySelector('main').append(panel);
  signal.addEventListener('abort',()=>panel.remove(),{once:true});
  window.addEventListener('keydown',event=>{
    const close=!panel.hidden && event.key==='Escape';
    if(!close && event.code!=='KeyM')return;
    if(event.repeat||event.isComposing||event.defaultPrevented||event.shiftKey||
        !acceptsSceneKey(event)||document.querySelector('dialog[open]'))return;
    event.preventDefault();
    if(close)event.stopImmediatePropagation();
    toggle();
  },{signal,capture:true});
  return {panel,update,cancel(){}};
}

export function flightMap(options) {
  const {origin,frame,signal,redraw}=options;
  const source=tiles(signal,redraw), screens=new Map();
  let pose;
  function screen(index) {
    if(!screens.has(index))screens.set(index,{canvas:bitmap(size),revision:0});
    return screens.get(index);
  }
  return {
    credit:mapCredit,
    update(x,z,q){
      pose={...chartPoint(origin,x,z),x,z,heading:chartHeading(frame,q)};
    },
    cockpit(enabled,radius,angle,extent,index) {
      if(!enabled){screens.delete(index);return;}
      const display=screen(index);
      if(pose && radius>0 && Number.isFinite(angle))paint(display,source,origin,pose,radius,angle,false);
      return display;
    },
    instrument(onAction) {
      const display=screen('overlay');
      return panel(display.canvas,onAction,options,radius=>{
        if(!pose)return '';
        paint(display,source,origin,pose,radius,0,true);
        const heading=String(Math.round(pose.heading/rad)%360).padStart(3,'0');
        return style.north+' · '+heading+'° · '+pose.latitude.toFixed(5)+', '+
          pose.longitude.toFixed(5)+' · '+2*radius+' '+style.extent;
      });
    },
  };
}
