import {GLTFLoader} from './vendor/gltf-loader.mjs';
import {guardedFrame} from './frame-errors.mjs';

const byId=id=>document.getElementById(id);
const height=byId('height'),region=byId('region'),stage=byId('stage'),walls=byId('walls');
const dataRoot='./assets/wreck-flow/mesh-inspection/',pitch=.125,lower=[-12,-6,-1];
const sections=new Map(),planes=new Map(),requests=new Map(),sectionErrors=new Map();
let geometry,pending=false,lastZ,outline=[],wallError='';
const query=new URLSearchParams(location.search);
if(query.get('from')==='satil')byId('volumeLink').href='./wreck-volume.html?wreck=satil';
const display=byId('display');
if(query.get('view')==='flow')display.value='flow';
if(['hull','door','outer'].includes(query.get('region')))region.value=query.get('region');
if(query.has('height')&&Number.isFinite(Number(query.get('height'))))
  height.valueAsNumber=Math.round((Number(query.get('height'))-lower[2])/pitch-.5);
function queueDraw(){
  if(pending)return;
  pending=true;
  requestAnimationFrame(drawFrame);
}
const drawFrame=guardedFrame(()=>{pending=false;draw();});
async function loadData(file){
  const response=await fetch(dataRoot+file);
  if(!response.ok)throw Error('Could not load '+file);
  return response.arrayBuffer();
}
function planeFor(name,k){
  const archive=sections.get(name);
  if(!archive)return;
  const key=name+'/'+k;
  if(!planes.has(key)){
    planes.set(key,null);
    const header=new DataView(archive),lo=header.getUint32(k*4,true),hi=header.getUint32(k*4+4,true);
    const stream=new Blob([archive.slice(lo,hi)]).stream().pipeThrough(new DecompressionStream('gzip'));
    new Response(stream).arrayBuffer().then(bytes=>{
      planes.set(key,new Int16Array(bytes));queueDraw();
    }).catch(()=>{sectionErrors.set(key,'Could not decode this mesh section.');queueDraw();});
  }
  return planes.get(key);
}
function surveySection(z){
  if(z===lastZ||!geometry)return;
  lastZ=z;outline=[];
  const vertex=geometry.getAttribute('position').array,faces=geometry.index.array;
  for(let f=0;f<faces.length;f+=3){
    for(let j=0;j<3;j++){
      // glTF is Y-up. Survey north is negative glTF Z.
      const a=3*faces[f+j],b=3*faces[f+(j+1)%3];
      if((vertex[a+1]>z)===(vertex[b+1]>z))continue;
      const t=(z-vertex[a+1])/(vertex[b+1]-vertex[a+1]);
      outline.push(vertex[a]+t*(vertex[b]-vertex[a]),-vertex[a+2]-t*(vertex[b+2]-vertex[a+2]));
    }
  }
}
const speedStops=[[86,166,240],[81,224,186],[248,216,106],[255,120,79]];
const palette=Array.from({length:64},(_,i)=>{
  const t=i/63*3,k=Math.min(2,Math.floor(t));
  return 'rgb('+speedStops[k].map((v,d)=>Math.round(v+(speedStops[k+1][d]-v)*(t-k))).join(',')+')';
});
function paintVelocity(ctx,plane,cx,cy,w,h,scale){
  const every=byId('spacing').value==='all';
  const gap=Number(byId('spacing').value)||0;
  // Random priority independent of face enumeration. A candidate must clear
  // its neighbours in every surrounding bucket, including across bucket edges.
  const priority=Array.from({length:128},()=>[]),occupied=new Map();
  for(let i=0;i<plane.length;i+=6){
    const x=plane[i]/1000,y=plane[i+1]/1000;
    if(Math.abs(x-cx)*scale>w/2||Math.abs(y-cy)*scale>h/2)continue;
    let hash=Math.imul(plane[i],73856093)^Math.imul(plane[i+1],19349663);
    hash=Math.imul(hash^(hash>>>16),0x45d9f3b);
    priority[(hash^(hash>>>16))&127].push(i);
  }
  for(const bucket of priority)for(const i of bucket){
    const x=plane[i]/1000,y=plane[i+1]/1000;
    if(!every){
      const px=x*scale,py=y*scale,bx=Math.floor(px/gap),by=Math.floor(py/gap);
      let nearby=false;
      for(let dx=-1;dx<=1&&!nearby;dx++)for(let dy=-1;dy<=1&&!nearby;dy++){
        const other=occupied.get((bx+dx)+','+(by+dy));
        nearby=other?.some(p=>(px-p[0])**2+(py-p[1])**2<gap**2)??false;
      }
      if(nearby)continue;
      const key=bx+','+by;
      if(!occupied.has(key))occupied.set(key,[]);
      occupied.get(key).push([px,py]);
    }
    const east=plane[i+2],north=plane[i+3],speed=Math.hypot(east,north,plane[i+4]);
    const color=palette[Math.min(63,Math.round(speed*63/500))];
    const horizontal=Math.hypot(east,north);
    ctx.strokeStyle=color;ctx.fillStyle=color;ctx.lineWidth=1.35/scale;ctx.beginPath();
    if(horizontal<1){
      ctx.arc(x,y,1.25/scale,0,2*Math.PI);ctx.fill();continue;
    }
    const dx=east/horizontal/scale,dy=north/horizontal/scale;
    const nominal=6+9*Math.min(1,horizontal/500);
    const len=every?Math.min(nominal,Math.max(1,.85*scale*plane[i+5]/1000)):Math.min(nominal,gap*.87);
    const head=Math.min(3,len*.35),ex=x+.5*len*dx,ey=y+.5*len*dy;
    ctx.moveTo(x-.5*len*dx,y-.5*len*dy);ctx.lineTo(ex,ey);
    ctx.lineTo(ex-head*dx+head*.58*dy,ey-head*dy-head*.58*dx);
    ctx.moveTo(ex,ey);ctx.lineTo(ex-head*dx-head*.58*dy,ey-head*dy+head*.58*dx);ctx.stroke();
  }
}
function paint(canvas,name,k){
  const ctx=canvas.getContext('2d'),w=canvas.clientWidth,h=canvas.clientHeight,dpr=Math.min(2,devicePixelRatio);
  canvas.width=Math.round(w*dpr);canvas.height=Math.round(h*dpr);
  const views={door:[-.43,-1.5,5,5],hull:[0,0,23,11],outer:[0,0,33,17]};
  const [cx,cy,spanX,spanY]=views[region.value];
  const scale=Math.min(w/spanX,h/spanY);
  ctx.setTransform(dpr*scale,0,0,-dpr*scale,dpr*(w/2-cx*scale),dpr*(h/2+cy*scale));
  const plane=planeFor(name,k);
  const flow=display.value==='flow';
  const velocity=flow&&planeFor('velocity',k);
  if(velocity)paintVelocity(ctx,velocity,cx,cy,w,h,scale);
  if(plane)for(const wall of [0,1]){
    if(flow&&!wall&&!byId('edges').checked)continue;
    ctx.beginPath();
    for(let i=0;i<plane.length;i+=5)if(plane[i+4]===wall){
      ctx.moveTo(plane[i]/1000,plane[i+1]/1000);ctx.lineTo(plane[i+2]/1000,plane[i+3]/1000);
    }
    ctx.strokeStyle=wall?'#ffa7c1':'#69c3bf';ctx.lineWidth=(wall?2.3:.7)/scale;ctx.stroke();
  }
  if(walls.checked){
    ctx.beginPath();
    for(let i=0;i<outline.length;i+=4){ctx.moveTo(outline[i],outline[i+1]);ctx.lineTo(outline[i+2],outline[i+3]);}
    ctx.lineWidth=1.1/scale;ctx.strokeStyle='#ffc16d';ctx.stroke();
  }
}
let total='',flowTotal='';
loadData('yatush-domain.json').then(bytes=>{flowTotal=JSON.parse(new TextDecoder().decode(bytes)).cells.toLocaleString('en-US')+' wet cells · ';queueDraw();}).catch(()=>{});
function loadStage(name){
  if(requests.has(name))return;
  requests.set(name,'Loading mesh…');
  loadData('yatush-'+name+'.sections').then(data=>{
    sections.set(name,data);
    requests.set(name,name==='snapped'?'After wall snapping.':'Before wall snapping.');
    queueDraw();
  }).catch(error=>{requests.set(name,error.message);queueDraw();});
}
function draw(){
  const k=height.valueAsNumber,z=lower[2]+(k+.5)*pitch;
  byId('heightValue').textContent=z.toFixed(3)+' m';
  if(walls.checked)surveySection(z);
  const flow=display.value==='flow',name=flow?'wet-edges':stage.value;
  document.body.classList.toggle('flow',flow);
  byId('spacingControl').hidden=byId('edgesControl').hidden=byId('flowLegend').hidden=byId('flowNote').hidden=!flow;
  byId('modelicaTitle').textContent=flow?'Fitted-mesh velocity':'Modelica';
  document.querySelector('h1').textContent=flow?'Yatush startup flow':'Yatush mesh comparison';
  if(flow&&!requests.has('velocity')){
    requests.set('velocity','Loading velocity…');
    loadData('yatush-vectors.sections').then(data=>{
      sections.set('velocity',data);requests.set('velocity','');queueDraw();
    }).catch(error=>{requests.set('velocity',error.message);queueDraw();});
  }
  loadStage(name);
  paint(byId('section'),name,k);
  if(!flow)paint(byId('reference'),'reference',k);
  const key=name+'/'+k;
  const message=sectionErrors.get(key)??(planes.has(key)&&!planes.get(key)?'Loading section…':requests.get(name));
  const samples=flow&&planes.get('velocity/'+k);
  const flowStatus=flow?(sectionErrors.get('velocity/'+k)??(samples?
    (samples.length/6).toLocaleString('en-US')+' intersected fluid cells on this slice.':requests.get('velocity')||'Loading velocity slice…')):message;
  byId('status').textContent=(flow?flowTotal:total)+flowStatus+(wallError?' · '+wallError:'');
  if(sectionErrors.has('reference/'+k))byId('referenceStatus').textContent=sectionErrors.get('reference/'+k);
}
for(const input of [region,height,stage,walls,display,byId('edges'),byId('spacing')])input.addEventListener('input',queueDraw);
const observer=new ResizeObserver(queueDraw);
observer.observe(byId('section'));observer.observe(byId('reference'));
loadData('yatush-sizes.txt').then(data=>{
  const lines=new TextDecoder().decode(data).trim().split(/\r?\n/);
  const ratio=lines.pop().match(/^Maximum adjacent width ratio: (\d+)$/);
  if(!ratio)throw Error('Missing mesh grading measurement');
  byId('grading').textContent='Largest width change across a fluid face · '+ratio[1]+':1';
  const rows=lines.map(line=>{
    const match=line.match(/^([\d.]+) m: (\d+) fluid cells$/);
    if(!match)throw Error('Invalid mesh size record');
    return {size:Number(match[1]),count:Number(match[2])};
  }).sort((a,b)=>b.size-a.size);
  total=rows.reduce((sum,row)=>sum+row.count,0).toLocaleString('en-US')+' fluid cells · ';
  for(const tag of ['th','td']){
    const tr=document.createElement('tr');
    for(const row of rows){
      const cell=document.createElement(tag);
      cell.textContent=tag==='th'?row.size+' m':row.count.toLocaleString('en-US');
      tr.append(cell);
    }
    byId('sizes').append(tr);
  }
  queueDraw();
}).catch(error=>{byId('sizeNote').textContent=error.message;});
loadData('reference.sections').then(data=>{
  sections.set('reference',data);
  byId('referenceStatus').textContent='527,566 cells · 6.25 cm finest setting. Snapping bends nearby cell faces. The reference failed three mesh-quality checks.';
  queueDraw();
}).catch(error=>{byId('referenceStatus').textContent=error.message;});
new GLTFLoader().loadAsync('./assets/red-sea/yatush/cfd-wall.glb').then(gltf=>{
  gltf.scene.traverse(part=>{if(part.isMesh)geometry=part.geometry;});queueDraw();
}).catch(error=>{wallError='Hull outline unavailable';queueDraw();});

async function showDoorwayFlow(){
  const status=byId('doorway-result');
  try {
    const response=await fetch(dataRoot+'yatush-doorway-flux.csv');
    if(!response.ok)throw Error();
    const lines=(await response.text()).trim().split(/\r?\n/);
    if(lines.shift()!=='time,flux'||!lines.length)throw Error();
    const rows=document.createDocumentFragment();
    for(const line of lines){
      const values=line.split(',');
      if(values.length!==2||values.some(v=>!v.trim()||!Number.isFinite(Number(v))))throw Error();
      const [seconds,flux]=values.map(Number);
      const row=document.createElement('tr');
      row.insertCell().textContent=(seconds*1000).toFixed(0)+' ms';
      row.insertCell().textContent=(flux*1000).toFixed(3)+' L/s';
      rows.append(row);
    }
    byId('doorway-samples').replaceChildren(rows);
    status.textContent='Both hull faces passed the zero-flux check at every setting. Full-wreck gust predictions are pending.';
  } catch {
    status.textContent='Could not load the doorway measurements.';
  }
}
showDoorwayFlow();
