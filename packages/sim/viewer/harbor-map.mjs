// Modified by Rumoca to draw the current island from its world geometry.
import {pierDecks} from './ocean-pier.mjs';
import {islandPad} from './spawn-sites.mjs';
import {abyssSite} from './harbor-sites.mjs';
import {wreckSites} from './red-sea-sites.mjs';
import {contour} from './cruiser-chart.mjs';
import {raceGateEnds,raceRoute} from './regatta.mjs';
import {geodetic,geodeticText,satelliteImagery,viewTiles} from './geo-origin.mjs';

/** Metres per pixel at which the satellite imagery starts to show under the chart, and at which it is fully shown. */
export const imageryFrom=4,imageryFull=16;
/** The share of the satellite imagery shown at a map scale in pixels per metre. */
export function imageryShare(scale){
  const t=Math.max(0,Math.min(1,(Math.log(1/scale)-Math.log(imageryFrom))/(Math.log(imageryFull)-Math.log(imageryFrom))));
  return t*t*(3-2*t);
}

export function islandChartBounds(coast){
  const points=coast.concat(pierDecks.flatMap(([w,e,s,n])=>[[w,s],[e,n]]));
  const eastings=points.map(([x])=>x),northings=points.map(([,y])=>y);
  return {west:Math.floor(Math.min(...eastings)),east:Math.ceil(Math.max(...eastings)),
    south:Math.floor(Math.min(...northings)),north:Math.ceil(Math.max(...northings))};
}

// Bake the many small crown and rock outlines once in world metres.
function islandSymbols({center,rocks=[],palms=[],shrubs=[]}){
  const layers=new Map();
  function layer(color){
    if(!layers.has(color))layers.set(color,new Path2D());
    return layers.get(color);
  }
  for(const {elements:m} of rocks){
    const r=Math.hypot(m[0],m[1]),x=center[0]+m[12],y=center[1]+m[13];
    const path=layer(m[14]<-.25?'#486a6777':'#746c5d');
    path.moveTo(x,y);
    path.ellipse(x,y,r,.7*r,Math.atan2(m[1],m[0]),0,2*Math.PI);
  }
  for(const [x,y,r] of shrubs){
    const shadow=layer('#435f3fb0'),crown=layer(r>1.5?'#547545':'#68874c');
    shadow.moveTo(x,y);shadow.arc(x+.22,y-.3,r,0,2*Math.PI);
    crown.moveTo(x,y);crown.arc(x,y,r*.9,0,2*Math.PI);
  }
  for(const [x,y,height] of palms){
    for(let i=0;i<12;i++){
      const path=layer(i%2?'#294f3d':'#82a749'),angle=i*2.4+x;
      const r=height*(.28+.08*Math.sin(i*5)),u=r*Math.cos(angle),v=r*Math.sin(angle);
      path.moveTo(x,y);
      path.quadraticCurveTo(x+.7*u-.36*v,y+.7*v+.36*u,x+u,y+v);
      path.quadraticCurveTo(x+.7*u+.05*v,y+.7*v-.05*u,x,y);
    }
  }
  return layers;
}

function drawLandmarks(ctx,terrain,px,py,scale,symbols){
  ctx.save();
  ctx.translate(px(0),py(0));ctx.scale(scale,-scale);
  for(const [color,path] of symbols){ctx.fillStyle=color;ctx.fill(path);}
  ctx.lineJoin='round';ctx.strokeStyle='#53432f';ctx.fillStyle='#d8b581';
  const rect=([w,e,s,n])=>{
    ctx.lineWidth=.11;ctx.fillRect(w,s,e-w,n-s);ctx.strokeRect(w,s,e-w,n-s);
  };
  pierDecks.forEach(rect);
  const walk=terrain.boardwalk;
  if(walk){
    ctx.beginPath();
    for(const [x,y] of walk.centerline)ctx.lineTo(x,y);
    ctx.closePath();ctx.lineWidth=walk.width+.2;ctx.stroke();
    ctx.strokeStyle=ctx.fillStyle;ctx.lineWidth=walk.width;ctx.stroke();ctx.strokeStyle='#53432f';
    if(walk.spur)rect(walk.spur);
    for(const p of walk.paths??[])ctx.fillRect(p.x0,p.y0,p.x1-p.x0,p.y1-p.y0);
    if(walk.station){
      const {porch,north,tower:[x,y],radius}=walk.station;
      ctx.fillStyle='#a85a42';
      rect([porch.west,porch.east,porch.back,north]);
      ctx.beginPath();ctx.arc(x,y,radius,0,2*Math.PI);
      ctx.fillStyle='#f6ead7';ctx.fill();ctx.stroke();
      ctx.beginPath();ctx.arc(x,y,radius*.48,0,2*Math.PI);
      ctx.fillStyle='#473734';ctx.fill();
    }
    const {x,y,roof}=islandPad;
    rect([x-roof.width/2,x+roof.width/2,y-roof.length/2,y+roof.length/2]);
  }
  ctx.restore();
}

export function harborMap(canvas,terrain,race,summary,abyss=abyssSite,signal,course){
  const ctx=canvas.getContext('2d');
  const shores=terrain?[-10,-6,-3,-1,0,1,2].map(level=>contour(terrain,level)):[];
  let width,height,scale,fitScale,east,north,manual=false,lastFrame,pins=[];
  const bounds=islandChartBounds(shores[4]??[]);
  const tiles=[];
  let symbols,vegetation;
  // Satellite tiles by key, loaded when a view first needs them and kept for the page's life (at most 256).
  const imagery=new Map();
  function satelliteTile(tile){
    let entry=imagery.get(tile.key);
    if(!entry){
      if(!canvas.ownerDocument)return;
      if(imagery.size>=256)imagery.delete(imagery.keys().next().value);
      const image=new Image();image.crossOrigin='anonymous';
      entry={image,ready:false};imagery.set(tile.key,entry);
      image.onload=()=>{entry.ready=true;if(!signal?.aborted)redraw();};
      image.onerror=()=>{};
      image.src=tile.url;
    }
    return entry.ready?entry.image:undefined;
  }
  let imageryShown=0;
  // A map overlay of the player's own: an image laid over the given west, east, south and north metres.
  let custom=null;
  async function loadScenery(){
    const manifest=new URL('./assets/chart/harbor.json',import.meta.url);
    manifest.search=new URL(import.meta.url).search;
    const response=await fetch(manifest,{signal});
    if(!response.ok)throw Error('Chart scenery '+response.status);
    const layers=await response.json();
    await Promise.all(layers.map(async (tile,layer)=>{
      // The upstream island photo predates the expanded survey and jetty.
      if(tile.id==='island')return;
      const url=new URL(tile.file,manifest);url.search=manifest.search;
      const image=new Image();image.src=url.href;
      await image.decode();
      if(!signal?.aborted){
        tiles.push({...tile,image,layer});tiles.sort((a,b)=>a.layer-b.layer);redraw();
      }
    }));
  }
  if(canvas.ownerDocument)loadScenery().catch(error=>{
    if(!signal?.aborted)console.warn('Harbor chart scenery unavailable',error);
  });

  function draw(ownEast,ownNorth,spawns=[],selected=null){
    lastFrame=[ownEast,ownNorth,spawns,selected];
    width=canvas.clientWidth??canvas.width;height=canvas.clientHeight??canvas.height;
    if(!width||!height)return;
    const dpr=Math.min(globalThis.devicePixelRatio||1,2);
    if(canvas.width!==Math.round(width*dpr))canvas.width=Math.round(width*dpr);
    if(canvas.height!==Math.round(height*dpr))canvas.height=Math.round(height*dpr);
    ctx.setTransform(dpr,0,0,dpr,0,0);
    const gate=race&&raceGateEnds(race);
    const pin=gate&&[gate[0],gate[1]];
    const committee=gate&&[gate[2],gate[3]];
    const start=race&&pin.map((x,i)=>(x+committee[i])/2);
    const definition=course?.();
    const route=definition&&race&&raceRoute(race,definition);
    const northings=race?.get('markNorth');
    const marks=route?route.buoys.slice(1):race?Array.from(race.get('markEast'),(x,i)=>[x,northings[i]]):[];
    const dive=spawns.some(p=>p.sub);
    const positions=[...(shores[0]??[]),...wreckSites.flatMap(s=>[[s.east-s.halfLength,s.north],[s.east+s.halfLength,s.north]]),
      [abyss.east-abyss.eastRadius,abyss.north-abyss.northRadius],...spawns.map(s=>[s.x,s.y])];
    for(const tile of tiles){
      positions.push([tile.west,tile.south],[tile.east,tile.north]);
    }
    const located=Number.isFinite(ownEast)&&Number.isFinite(ownNorth);
    if(located)positions.push([ownEast,ownNorth]);
    if(race&&!dive)positions.push(pin,committee,...marks);
    const xs=positions.map(p=>p[0]),ys=positions.map(p=>p[1]);
    const left=Math.min(...xs),right=Math.max(...xs),bottom=Math.min(...ys),top=Math.max(...ys);
    fitScale=Math.min(Math.max(60,width-108)/Math.max(55,right-left),Math.max(50,height-72)/Math.max(50,top-bottom));
    if(!manual){east=(left+right)/2;north=(bottom+top)/2;scale=fitScale;}
    else{
      east=Math.max(left-width/(2*scale),Math.min(right+width/(2*scale),east));
      north=Math.max(bottom-height/(2*scale),Math.min(top+height/(2*scale),north));
    }
    const px=x=>width/2+(x-east)*scale,py=y=>height/2-(y-north)*scale;
    function path(points){
      ctx.beginPath();points.forEach(([x,y],i)=>i?ctx.lineTo(px(x),py(y)):ctx.moveTo(px(x),py(y)));
    }
    function dot(x,y,r,fill,stroke){
      ctx.beginPath();ctx.arc(x,y,r,0,Math.PI*2);ctx.fillStyle=fill;ctx.fill();
      if(stroke){ctx.lineWidth=1.5;ctx.strokeStyle=stroke;ctx.stroke();}
    }
    ctx.fillStyle='#234957';ctx.fillRect(0,0,width,height);
    // Zoomed out, the Earth under the world: satellite imagery, with the simulation's own island and harbor drawn over it.
    imageryShown=imageryShare(scale);
    if(imageryShown>0){
      const view={west:east-width/(2*scale),east:east+width/(2*scale),south:north-height/(2*scale),north:north+height/(2*scale)};
      ctx.globalAlpha=imageryShown;
      for(const tile of viewTiles(view,1/scale).tiles){
        const image=satelliteTile(tile);
        if(image)ctx.drawImage(image,px(tile.west),py(tile.north),(tile.east-tile.west)*scale+.5,(tile.north-tile.south)*scale+.5);
      }
      ctx.globalAlpha=1;
    }
    const colors=['#335c63','#426f71','#648d86','#87bab0','#998f80','#85846b','#789659'];
    for(const [i,outline] of shores.entries()){
      path(outline);ctx.closePath();ctx.fillStyle=colors[i];ctx.fill();ctx.lineWidth=.8;ctx.strokeStyle='#c5d3bc55';ctx.stroke();
    }
    if(terrain&&shores[4].length){
      ctx.save();
      path(shores[4]);ctx.closePath();ctx.clip();
      ctx.beginPath();ctx.ellipse(px(98),py(56),12*scale,15*scale,0,0,2*Math.PI);
      ctx.fillStyle='#e8d1a0';ctx.fill();ctx.restore();
    }
    if(terrain&&scale>=.65){
      if(!symbols||vegetation!==terrain.shrubs){
        symbols=islandSymbols(terrain);vegetation=terrain.shrubs;
      }
      drawLandmarks(ctx,terrain,px,py,scale,symbols);
    }
    for(const tile of tiles){
      ctx.drawImage(tile.image,px(tile.west),py(tile.north),(tile.east-tile.west)*scale,(tile.north-tile.south)*scale);
    }
    if(custom){
      ctx.globalAlpha=custom.opacity;
      ctx.drawImage(custom.image,px(custom.west),py(custom.north),(custom.east-custom.west)*scale,(custom.north-custom.south)*scale);
      ctx.globalAlpha=1;
    }
    let grid=5;while(grid*scale<50)grid*=2;
    ctx.strokeStyle='#ccf0ec24';ctx.lineWidth=1;ctx.beginPath();
    for(let x=Math.floor((east-width/(2*scale))/grid)*grid;px(x)<=width;x+=grid){
      ctx.moveTo(px(x),0);ctx.lineTo(px(x),height);
    }
    for(let y=Math.floor((north-height/(2*scale))/grid)*grid;py(y)>=0;y+=grid){
      ctx.moveTo(0,py(y));ctx.lineTo(width,py(y));
    }
    ctx.stroke();
    if(race){
      ctx.strokeStyle=dive?'#d9a38960':'#e2a38c';ctx.lineWidth=1.25;ctx.setLineDash([5,5]);
      path(route?[start,...route.legs,route.finish]:[start,...marks,start]);ctx.stroke();
      ctx.setLineDash([]);path([pin,committee]);ctx.stroke();
      if(route){
        const [ax,ay,bx,by]=race.get('finishGateEnds');
        path([[ax,ay],[bx,by]]);ctx.stroke();
      }
    }
    const occupied=[],places=[];
    const overlaps=(a,b)=>a.x<b.x+b.w&&a.x+a.w>b.x&&a.y<b.y+b.h&&a.y+a.h>b.y;
    function label(text,x,y,primary=false,active=false){
      ctx.font=primary?'600 12px system-ui':'11px system-ui';
      const w=Math.ceil(ctx.measureText(text).width)+10,h=19;
      for(const [dx,dy] of [[12,-h/2],[-12-w,-h/2],[12,-h-10],[-12-w,-h-10],[12,10],[-12-w,10]]){
        const box={x:x+dx,y:y+dy,w,h};
        if(box.x<2||box.y<2||box.x+w>width-2||box.y+h>height-2||occupied.some(b=>overlaps(b,box)))continue;
        occupied.push(box);
        if(primary){
          ctx.fillStyle=active?'#eebc64':'#0c2834ea';ctx.beginPath();ctx.roundRect(box.x,box.y,w,h,4);ctx.fill();
        }
        ctx.fillStyle=active?'#202c2e':primary?'#f2f7f4':'#d0dbda';
        ctx.textBaseline='middle';ctx.fillText(text,box.x+5,box.y+h/2);return box;
      }
    }
    // Spread close pins in screen space and retain a leader to the real site.
    pins=[];
    for(const s of spawns){
      const x=px(s.x),y=py(s.y);
      if(x<0||y<0||x>width||y>height)continue;
      let cx=Math.max(14,Math.min(width-14,x)),cy=Math.max(14,y-15);
      for(const [dx,dy] of [[0,-15],[0,17],[-23,-17],[23,-17],[-28,10],[28,10],[-45,-10],[45,-10]]){
        const a=Math.max(14,Math.min(width-14,x+dx)),b=Math.max(14,Math.min(height-14,y+dy));
        if(pins.every(p=>Math.hypot(a-p.cx,b-p.cy)>=28)){cx=a;cy=b;break;}
      }
      pins.push({id:s.id,text:s.label,x,y,cx,cy,active:s.id===selected});
      occupied.push({x:cx-12,y:cy-12,w:24,h:24});
    }
    for(const p of pins){
      const color=p.active?'#ffc770':'#6dd3bc';
      ctx.beginPath();ctx.moveTo(p.x,p.y);ctx.lineTo(p.cx,p.cy);ctx.strokeStyle=color;ctx.lineWidth=2;ctx.stroke();
      const dx=p.x-p.cx,dy=p.y-p.cy,length=Math.hypot(dx,dy)||1;
      const r=p.active?12:10;
      ctx.beginPath();ctx.moveTo(p.cx-r*dy/length,p.cy+r*dx/length);
      ctx.lineTo(p.x,p.y);ctx.lineTo(p.cx+r*dy/length,p.cy-r*dx/length);
      ctx.fillStyle=color;ctx.fill();
      dot(p.cx,p.cy,r,color,'#102c39');
      dot(p.cx,p.cy,4.5,'#173440');
      dot(p.cx,p.cy,1.8,color);
      p.box=label(p.text,p.cx,p.cy,true,p.active);
    }
    for(const [i,[x,y]] of marks.entries()){
      dot(px(x),py(y),3,'#ecab8a');places.push(['Mark '+(route?definition.buoys[i+1].id:i+1),px(x),py(y)]);
    }
    if(start)places.push([route?'Start':'Start / finish',px(start[0]),py(start[1])]);
    if(route)places.push(['Finish',px(route.finish[0]),py(route.finish[1])]);
    if(!pins.some(pin=>pin.id==='abyss'&&pin.box))places.push(['Abyss',px(abyss.east),py(abyss.north)]);
    if(terrain)places.push(['Island',px(terrain.center[0]),py(terrain.center[1])]);
    for(const site of wreckSites){
      places.push([site.name,px(site.east),py(site.north)]);
    }
    if(located)dot(px(ownEast),py(ownNorth),4.5,'#ffe7a1','#172c37');
    for(const [name,x,y] of places)label(name,x,y);
    ctx.textBaseline='alphabetic';ctx.font='600 11px system-ui';ctx.fillStyle='#e9f3eb';
    ctx.fillText('N',width-22,18);
    ctx.beginPath();ctx.moveTo(width-18,22);ctx.lineTo(width-22,32);ctx.lineTo(width-14,32);ctx.closePath();ctx.fill();
    ctx.fillRect(10,height-9,grid*scale,2);ctx.fillText(grid>=1000?grid/1000+' km':grid+' m',10,height-15);
    if(imageryShown>0){
      ctx.font='9px system-ui';ctx.textAlign='right';ctx.fillStyle='#e9f3ebcc';
      ctx.fillText(satelliteImagery.attribution,width-6,height-4,Math.max(60,width-120));ctx.textAlign='left';
    }
    if(!summary||!located)return;
    const coordinates=Math.round(ownEast)+' E  ·  '+Math.round(ownNorth)+' N  ·  '+geodeticText(geodetic(ownEast,ownNorth));
    if(summary.textContent!==coordinates)summary.textContent=coordinates;
  }
  function redraw(){if(lastFrame)draw(...lastFrame);}
  return {draw,fit(){manual=false;redraw();},
    /** Lay `image` over the given bounds in metres, at `opacity`; nothing removes it. */
    overlay(next){custom=next?{...next}:null;redraw();},
    /** The built-in island chart's bounds, where a new overlay starts. */
    islandBounds:()=>({...bounds}),
    pan(dx,dy){if(!scale)return;manual=true;east-=dx/scale;north+=dy/scale;redraw();},
    zoom(factor,x=width/2,y=height/2){
      if(!scale)return;
      // Out to about 500 m a pixel, so the imagery around the world shows.
      const next=Math.min(fitScale*32,Math.max(Math.min(fitScale*.5,1/500),scale*factor));
      east+=(x-width/2)*(1/scale-1/next);north-=(y-height/2)*(1/scale-1/next);
      manual=true;scale=next;redraw();
    },
    pick(x,y){
      const nearest=pins.reduce((best,p)=>Math.hypot(x-p.cx,y-p.cy)<Math.hypot(x-best.cx,y-best.cy)?p:best,{cx:Infinity,cy:Infinity});
      if(Math.hypot(x-nearest.cx,y-nearest.cy)<=15)return nearest.id;
      const label=pins.find(({box:b})=>b&&x>=b.x&&x<=b.x+b.w&&y>=b.y&&y<=b.y+b.h);
      return label?.id??pins.find(p=>Math.hypot(x-p.x,y-p.y)<=8)?.id;
    }
  };
}
