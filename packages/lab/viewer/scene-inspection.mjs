// Project the same committed body-local rows in every web renderer. Selection
// is keyed by stream and row so it follows the part when the camera moves.
import {enuToScene,sceneKit as T} from './frames.mjs';
import {
  InspectionCycle, InspectionHit, InspectionLegend, InspectionMarker, InspectionPath, InspectionSphere,
  InspectionPoint, InspectionSpace, InspectionStrip, InspectionTag, InspectionTip, InspectionWake, OverlayDensity,
} from './gui-charts.mjs';
import widgets, {inspectionLayers, waveKey, WaveScope} from './gui-actions.mjs';
import {inspectionMode} from './session-controls.mjs';
import {worldInspection} from './world-inspection.mjs';

const rgb = n => '#' + n.toString(16).padStart(6,'0');

function strokes(rows,knots,layout,water=false) {
  const grid=Number(layout==='grid'), vectors=Number(layout==='vectors');
  return Array.from({length:rows},(_,row)=>InspectionStrip({row,rows,knots,grid,vectors,water:Number(water)}));
}

export function inspectionSets(paths) {
  const sets = [];
  let offset = 0;
  for (const s of paths) {
    const {coordinates:size,span,points,cells}=InspectionPath({strips:s.strips,knots:s.knots,
      readings:Number(!!s.readings),anchorGate:Number(!!s.anchorGate)});
    const route=inspectionLayers.get(s.layer);
    if (s.layer && !route) throw new Error('Unknown inspection layer '+s.layer+' in '+s.caption);
    if (route) {
      const lines=strokes(s.strips,s.knots,s.layout);
      const entries=lines.flatMap(({first,stations},row)=>Array.from({length:stations},
        (_,col)=>({row,col,index:first+col,id:s.caption+'/'+(first+col)})));
      sets.push({...s,route,offset,size,points,cells,lines,entries,labels:s.names?.split(','),
        tint:rgb(s.color),stripe:rgb(s.alternate)});
    }
    offset+=span;
  }
  return sets;
}

export function inspectionCaption(s, points, row, col) {
  let name=s.labels?.[row] || s.caption+(s.strips>1 ? ' '+(row+1) : '');
  if(s.lines[row].stations>1) name+=' · '+(col+1);
  if(s.readings && points) {
    const value=points[s.offset+s.size+row];
    name+='  '+(Number.isFinite(value) ? value.toFixed(1)+' '+s.displayUnit : '—');
  }
  return name;
}

export function inspectionOptions(sets) {
  return sets.map(s => ({
    label:s.caption,layer:s.layer,
    entries:s.entries.map(({id,row,col})=>({id,name:inspectionCaption(s,null,row,col)})),
  }));
}

// Cycle through overlapping markers before clearing the pin. A stable order
// matters when neighboring vertices drift by a pixel under sail.
export function pickPart(markers, x, y, previous) {
  const nearby=[];
  let nearest=-1, best=-1;
  for(const {id,x:u,y:v} of markers) {
    const {hit,closer,distance}=InspectionHit({dx:x-u,dy:y-v,best});
    if(!hit) continue;
    if(closer) { nearest=nearby.length; best=distance; }
    nearby.push({id,distance});
  }
  const prior=nearby.findIndex(p=>p.id===previous);
  const priorDistance=nearby[prior]?.distance ?? -1;
  let pending=-1, picked;
  for(const [index,{id,distance}] of nearby.entries()) {
    const {rank,take}=InspectionCycle({best,distance,index,nearest,previous:prior,priorDistance,pending});
    if(take) { picked=id; pending=rank; }
  }
  return picked;
}

export function waterLayers(mode, sets, near=false) {
  const view=widgets.waveLayer.choices.find(c=>c.value===mode);
  const field = name=>Number(!!view?.grid.includes(name));
  const scope = WaveScope({
    showSamples:Number(!!view?.samples), showWind:field('wind'), showSwell:field('swell'),
    showNear:field('near'), showContours:field('contours'), hasWake:Number(near),
    hasHulls:Number(sets.some(s=>inspectionLayers.get(s.layer)?.sampleMode)),
  });
  const grid = view?.grid.filter(name=>scope[name]) ?? [];
  if (scope.surface) grid.push('surface');
  return {grid, pontoons:!!scope.samples};
}

function wakeLegend(ink,width,[low,high],fields) {
  const k=waveKey;
  const bounds=fields.includes('contours') ? [k.trough,k.crest] :
    fields.includes('wind') && fields.includes('swell') ? [k.wind,k.swell,k.near] :
    [k.sink,k.source];
  const key=InspectionLegend({width,index:0,count:bounds.length});
  if(!key.visible) return;
  ink.save();
  ink.fillStyle='#061b28e5';
  ink.beginPath();
  ink.roundRect(key.x,key.y,key.w,key.h,8);
  ink.fill();
  ink.font='600 13px system-ui,sans-serif';
  ink.fillStyle='#f2fbff';
  ink.textAlign='center';
  ink.textBaseline='middle';
  ink.fillText(k.heading+'   '+low.toFixed(2)+' to '+high.toFixed(2)+' '+k.unit,key.center,key.titleY,key.maxText);
  bounds.forEach(({label,color},i)=>{
    ink.fillStyle=color.slice(0,7);
    const {swatch}=InspectionLegend({width,index:i,count:bounds.length});
    ink.fillText(label,swatch,key.swatchY);
  });
  ink.restore();
}

function trace(ink, points, first, step, count, color, width) {
  ink.beginPath();
  let pen = false;
  for (let j=0; j<count; j++) {
    const v = points[first+j*step];
    if (v.visible) {
      if (pen) ink.lineTo(v.x,v.y); else ink.moveTo(v.x,v.y);
    }
    pen = v.visible;
  }
  ink.strokeStyle = color;
  ink.lineWidth = width;
  ink.stroke();
}

function arrow(ink, a, b, color) {
  if (!a.visible || !b.visible) return;
  const head=InspectionTip({ax:a.x,ay:a.y,bx:b.x,by:b.y});
  if(!head.visible) return;
  ink.beginPath();
  ink.moveTo(b.x,b.y);
  ink.lineTo(head.leftX,head.leftY);
  ink.lineTo(head.rightX,head.rightY);
  ink.closePath();
  ink.fillStyle=color;
  ink.fill();
}

function drawLines(ink, vertices, lines, cols, tint, stripe, mesh) {
  const rows=lines.length;
  if (mesh && stripe) {
    ink.fillStyle = tint+'25';
    ink.beginPath();
    for (let i=0;i<rows-1;i++) {
      const {first,last}=lines[i];
      for (let k=first;k<last;k++) {
        const a=vertices[k], b=vertices[k+1], c=vertices[k+cols+1], d=vertices[k+cols];
        if (!a.visible || !b.visible || !c.visible || !d.visible) continue;
        ink.moveTo(a.x,a.y);
        ink.lineTo(b.x,b.y);
        ink.lineTo(c.x,c.y);
        ink.lineTo(d.x,d.y);
        ink.closePath();
      }
    }
    ink.fill();
  }
  if (mesh && rows) for (let j=0;j<cols;j++) trace(ink,vertices,j,cols,rows,tint,lines[0].edge);
  for (const line of lines) {
    const color=line.stripe?stripe:tint;
    trace(ink,vertices,line.first,1,cols,color,line.stroke);
    if (line.arrow) arrow(ink,vertices[line.last-1],vertices[line.last],color);
  }
}

function tag(ink, v, width, height, labels, pinned) {
  const textWidth=ink.measureText(v.caption).width;
  for(let index=0;;index++) {
    const box=InspectionTag({x:v.x,y:v.y,width,height,textWidth,index});
    const {u:x,v:y,w,h}=box;
    if (!box.inside || labels.some(b=>!InspectionSpace({x,y,w,h,u:b.u,v:b.v,a:b.w,b:b.h}).clear)) {
      if (!box.more) return;
      continue;
    }
    labels.push(box);
    ink.strokeStyle=pinned?'#fff':v.color;
    ink.lineWidth=1;
    ink.beginPath();
    ink.moveTo(v.x,v.y);
    ink.lineTo(box.lineX,box.lineY);
    ink.stroke();
    ink.fillStyle='#061b28ef';
    ink.fillRect(x,y,w,h);
    ink.fillStyle=pinned?'#fff':v.color;
    ink.fillRect(x,y,box.bar,h);
    ink.fillStyle='white';
    ink.textAlign='center';
    ink.textBaseline='middle';
    ink.fillText(v.caption,box.centerX,box.centerY);
    break;
  }
}

// The 2D pass is screen-sized even when a low-resolution or ray-traced
// water surface is selected. It deliberately shows obscured sections.
export function inspectionLayer(canvas,body,redraw,signal,axisLength) {
  const overlay = document.createElement('canvas');
  overlay.className = 'scene-inspection';
  overlay.setAttribute('aria-hidden','true');
  overlay.hidden = true;
  canvas.after(overlay);
  // Prefer a CPU backing store for the thin linework. On some Vulkan
  // drivers a GPU-backed 2D canvas above WebGPU presents transparent frames.
  const ink = overlay.getContext('2d',{willReadFrequently:true});
  let enabled = new Set(), waveMode, sets = [], samples, boxes, selected, hover, drag, notify;
  function pin(id) {
    selected=id;
    notify?.(id);
    redraw();
  }
  let width=0, height=0, count=0;
  const screen = [], markers = [], labels = [], waterRows=new Map();
  const matrix=new T.Matrix4(), local=new T.Matrix4();
  const v = new T.Vector3();
  const axes = [0,0,0, axisLength,0,0, 0,axisLength,0, 0,0,axisLength];
  const axisColors = ['#ff5656','#79df57','#539dff'];
  signal.addEventListener('abort',()=>overlay.remove(),{once:true});

  function nearest(e,previous) {
    const box=canvas.getBoundingClientRect();
    return pickPart(markers,e.clientX-box.left,e.clientY-box.top,previous);
  }
  canvas.addEventListener('pointermove',e=>{
    if (overlay.hidden || e.buttons) return;
    const id=nearest(e);
    if (id!==hover) { hover=id; redraw(); }
  },{signal});
  canvas.addEventListener('pointerleave',()=>{ if(hover){hover=undefined;redraw();} },{signal});
  canvas.addEventListener('pointerdown',e=>{ if (!overlay.hidden) drag=[e.clientX,e.clientY]; },{signal});
  canvas.addEventListener('pointerup',e=>{
    if (overlay.hidden || !drag) return;
    if (InspectionHit({dx:e.clientX-drag[0],dy:e.clientY-drag[1],best:-1}).tap) {
      pin(nearest(e,selected));
    }
    drag=undefined;
  },{signal});

  function project(points, start, length, transform) {
    for(let j=0; j<length; j++) {
      const o=start+3*j, p=screen[j]??={};
      enuToScene(points[o],points[o+1],points[o+2],v).applyMatrix4(transform);
      const pt=InspectionPoint({u:v.x,v:v.y,depth:v.z,width,height});
      p.x=pt.x;
      p.y=pt.y;
      p.visible=pt.visible && Number.isFinite(pt.x+pt.y);
      p.pickable=pt.pickable;
    }
  }
  function wakeLines(lines,contours) {
    const palette=contours ? [waveKey.trough,waveKey.crest] : [waveKey.sink,waveKey.source];
    for(let i=0;i<lines.length;i+=7) {
      project(lines,i,2,matrix);
      const [a,b]=screen;
      if (!a.visible || !b.visible) continue;
      const mark=InspectionWake({ax:a.x,ay:a.y,bx:b.x,by:b.y,value:lines[i+6],contours:Number(contours)});
      ink.lineWidth=mark.stroke;
      ink.strokeStyle=palette[mark.positive].color;
      ink.beginPath();
      ink.moveTo(a.x,a.y);
      ink.lineTo(b.x,b.y);
      ink.stroke();
      if (mark.radius) {
        ink.beginPath();
        ink.arc(mark.x,mark.y,mark.radius,0,Math.PI*2);
        ink.fillStyle=ink.strokeStyle;
        ink.fill();
      }
    }
  }
  const rings=[[],[],[]];
  function drawContacts(s) {
    for(const [row,{first}] of s.lines.entries()) {
      const index=s.offset+3*first;
      const [cx,cy,cz,wx,wy,wz]=samples.subarray(index,index+6);
      const gap=samples[s.offset+s.size+row];
      for(const ring of rings) ring.length=0;
      let vertex;
      for(let station=0; !vertex || station<=vertex.count; station++) {
        vertex=InspectionSphere({cx,cy,cz,wx,wy,wz,gap,station});
        rings[0].push(vertex.x1,vertex.y1,vertex.z1);
        rings[1].push(vertex.x2,vertex.y2,vertex.z2);
        rings[2].push(vertex.x3,vertex.y3,vertex.z3);
      }
      for(const ring of rings) {
        project(ring,0,vertex.count+1,local);
        trace(ink,screen,0,1,vertex.count+1,vertex.touching?'#ff8f32':s.tint,1.5);
      }
    }
    overlay.dataset.probes=String(s.strips);
  }
  const inspectWorld=worldInspection();
  function drawBoxes(rows) {
    const counts=inspectWorld(rows,body.position,boxes,(line,color,stroke)=>{
      project(line,0,2,matrix);
      trace(ink,screen,0,1,2,color,stroke);
    });
    overlay.dataset.collisionBoxes=String(counts.active);
    overlay.dataset.nearbyBoxes=String(counts.nearby);
  }
  function drawSet(s) {
    if (s.layer==='collisionShapes') drawContacts(s);
    project(samples,s.offset,s.points,local);
    const mesh=s.layout==='grid';
    drawLines(ink,screen,s.lines,s.knots,s.tint,s.stripe,mesh);
    if (mesh && s.layer==='sailPanels') count+=s.cells;
    for(const {id,index,row,col} of s.entries) {
      const p=screen[index];
      if (!p.pickable) continue;
      const style=InspectionMarker({row,grid:Number(mesh),
        selected:Number(id===selected),hovered:Number(id===hover)});
      const caption=inspectionCaption(s,samples,row,col);
      const color=style.stripe ? s.stripe : s.tint;
      markers.push({x:p.x,y:p.y,id,caption,color,measured:!!s.readings});
      ink.beginPath();
      ink.arc(p.x,p.y,style.radius,0,2*Math.PI);
      ink.fillStyle=style.highlight?'#fff':color;
      ink.fill();
      ink.strokeStyle='#142737';
      ink.lineWidth=style.edge;
      ink.stroke();
    }
  }

  return {
    pin,
    options:()=>inspectionOptions(sets),
    bind(paths,lifetime,onChange) {
      notify=onChange;
      const current=sets=inspectionSets(paths);
      lifetime.addEventListener('abort',()=>{
        if(current!==sets)return;
        samples=boxes=selected=hover=notify=undefined;
        markers.length=0;
        sets=[];
        redraw();
      },{once:true});
      return (points,solids)=>{ if(current===sets) {samples=points;boxes=solids;} };
    },
    configure(active,mode) {
      enabled=active;
      waveMode=mode;
      overlay.hidden=!enabled.has('physics');
      if (overlay.hidden) hover=drag=undefined;
      if (selected && !sets.some(s=>{
        if(!selected.startsWith(s.caption+'/')) return false;
        return inspectionMode(s.route,active,waterLayers(mode,sets).pontoons).visible;
      })) pin(undefined);
    },
    draw(camera,earth,surface,rows) {
      if(overlay.hidden) return;
      width=canvas.clientWidth;
      height=canvas.clientHeight;
      const {ratio,columns:w,rows:h}=OverlayDensity({width,height,density:devicePixelRatio,inspection:1});
      if(w!==overlay.width || h!==overlay.height) {overlay.width=w;overlay.height=h;}
      ink.setTransform(ratio,0,0,ratio,0,0);
      ink.clearRect(0,0,width,height);
      markers.length=labels.length=count=0;
      camera.updateWorldMatrix(true,false);
      matrix.multiplyMatrices(camera.projectionMatrix,camera.matrixWorldInverse);
      delete overlay.dataset.probes;
      delete overlay.dataset.collisionBoxes;
      delete overlay.dataset.nearbyBoxes;
      if(enabled.has('worldCollisionShapes')) drawBoxes(rows);
      const water=enabled.has('waterGrid') && surface.water;
      const fields=waterLayers(waveMode,sets,!!surface?.waterFrame?.wake?.length);
      let measured=0, range, lineCount;
      if(water) for(const field of fields.grid) {
        const patch=earth.inspectWaves(surface.waterFrame,body.position,camera.position,field);
        if(!patch) continue;
        const {side,points}=patch;
        if(field!=='contours') {
          project(points,0,side*side,matrix);
          if(!waterRows.has(side)) waterRows.set(side,strokes(side,side,'grid',true));
          drawLines(ink,screen,waterRows.get(side),side,waveKey[field].color,null,true);
        }
        if(patch.lines) {
          range=patch.range;
          lineCount=patch.lines.length/7;
          wakeLines(patch.lines,field==='contours');
        }
        measured+=side*side;
      }
      const showAxes=enabled.has('bodyAxes');
      if (samples || showAxes) {
        body.updateWorldMatrix(true,false);
        local.multiplyMatrices(matrix,body.matrixWorld);
      }
      if (samples) {
        for (const s of sets) {
          if (!inspectionMode(s.route,enabled,water && fields.pontoons).visible) continue;
          if (s.route.sampleMode) measured+=s.points;
          drawSet(s);
        }
      }
      if (showAxes) {
        project(axes,0,4,local);
        for (const [i,color] of axisColors.entries()) {
          trace(ink,screen,0,i+1,2,color,2.5);
          arrow(ink,screen[0],screen[i+1],color);
        }
      }
      if(water) overlay.dataset.waveSamples=String(measured);
      else delete overlay.dataset.waveSamples;
      overlay.dataset.panels=String(count);
      if(range) {
        overlay.dataset.wakeRange=range.join(',');
        overlay.dataset.wakeLines=String(lineCount);
        wakeLegend(ink,width,range,fields.grid);
      } else {
        delete overlay.dataset.wakeRange;
        delete overlay.dataset.wakeLines;
      }
      ink.font='600 12px system-ui,sans-serif';
      const picked=markers.find(p=>p.id===hover);
      const pinned=markers.find(p=>p.id===selected);
      if(pinned) tag(ink,pinned,width,height,labels,true);
      if(picked && pinned!==picked) tag(ink,picked,width,height,labels,true);
      if(enabled.has('partLabels')) {
        for(const measured of [true,false]) for (const p of markers) {
          if(p!==picked && p!==pinned && p.measured===measured) tag(ink,p,width,height,labels,false);
        }
      }
    }
  };
}
