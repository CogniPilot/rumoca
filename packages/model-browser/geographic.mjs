const node=(tag,props)=>Object.assign(document.createElement(tag),props);

async function query(kind, options, signal) {
  const url=new URL('../sim/earth/'+kind,location.href);
  url.search=new URLSearchParams(options);
  const response=await fetch(url,{signal});
  if(!response.ok)throw Error('Airport data unavailable. Select another result or enter coordinates.');
  return response.json();
}

// Inverse of the local Mercator projection used by the airport importer.
export function threshold({latitude,longitude},{east,north}){
  const deg=180/Math.PI,lat=latitude/deg,scale=6378137*Math.cos(lat);
  return [deg*Math.atan(Math.sinh(Math.asinh(Math.tan(lat))+north/scale)),longitude+deg*east/scale];
}

function runwayDiagram(canvas,rows,selected) {
  const ctx=canvas.getContext('2d');
  const xs=rows.map(row=>row.east),ys=rows.map(row=>row.north);
  const left=Math.min(...xs),top=Math.max(...ys);
  const w=Math.max(...xs)-left,h=top-Math.min(...ys);
  const k=Math.min(520/Math.max(1,w),172/Math.max(1,h));
  const project=row=>[320+(row.east-left-w/2)*k,120+(top-row.north-h/2)*k];
  ctx.clearRect(0,0,640,240);
  ctx.lineCap='round';
  for(let i=0;i+1<rows.length;i+=2){
    const active=selected===i||selected===i+1;
    ctx.strokeStyle=active?'#ffdf57':'#8199af';
    ctx.lineWidth=active?11:6;
    ctx.beginPath();
    ctx.moveTo(...project(rows[i]));
    ctx.lineTo(...project(rows[i+1]));
    ctx.stroke();
  }
  const row=rows[selected], [x,y]=project(row);
  ctx.translate(x,y);
  ctx.rotate(row.heading*Math.PI/180);
  ctx.fillStyle='#ffdf57';
  ctx.strokeStyle='#09131c';
  ctx.lineWidth=3;
  ctx.beginPath();
  ctx.moveTo(0,-22);
  ctx.lineTo(-14,14);
  ctx.lineTo(0,8);
  ctx.lineTo(14,14);
  ctx.closePath();
  ctx.fill();
  ctx.stroke();
  ctx.resetTransform();
  ctx.fillStyle='#ffdf57';
  ctx.font='600 24px system-ui';
  ctx.fillText(row.runway,20,36);
  ctx.fillStyle='#96abbd';
  ctx.font='20px system-ui';
  ctx.fillText('N ↑',581,34);
}

function field(parent,text,element,wide=true){
  const label=node('label',{textContent:text,className:wide?'wide':''});
  label.append(element);
  parent.append(label);
  return element;
}

function globePanel(parent,signal,onSelect) {
  const panel=node('div',{className:'globe-panel'});
  const host=node('div',{className:'earth-globe'});
  const readout=node('output',{className:'globe-readout'});
  const hint=node('small',{textContent:'Drag to rotate · Scroll to zoom · Click to select'});
  const toggle=node('button',{type:'button',className:'globe-mode',textContent:'Local map'});
  const credits=node('div',{className:'globe-credits'});
  for(const [textContent,href] of [
    ['NASA','https://science.nasa.gov/earth/earth-observatory/blue-marble-next-generation/base-topography/'],
    ['OpenFreeMap','https://openfreemap.org/'],['© OpenMapTiles','https://openmaptiles.org/'],
    ['© OpenStreetMap','https://www.openstreetmap.org/copyright']
  ])credits.append(node('a',{textContent,href,target:'_blank',rel:'noopener'}));
  panel.append(host,readout,hint,toggle,credits);
  parent.append(panel);
  let globe,point,local=false;
  function onMode(active){
    local=active;
    toggle.textContent=active?'Globe':'Local map';
    toggle.setAttribute('aria-pressed',String(active));
    hint.textContent=active?'Drag to pan · Scroll to zoom · Click to select':'Drag to rotate · Scroll to zoom · Click to select';
  }
  toggle.onclick=()=>local?globe?.zoomOut():globe?.zoomToPlace();
  import('./earth-globe.mjs').then(({mountGlobe})=>{
    if(signal.aborted)return;
    globe=mountGlobe(host,{onSelect,signal,onMode});
    if(point)globe.flyTo(...point);
  }).catch(()=>{
    toggle.hidden=true;
    hint.textContent='Globe unavailable. Search or enter coordinates to continue.';
  });
  return (lat,lon)=>{
    point=[lat,lon];
    globe?.flyTo(lat,lon);
    readout.textContent=lat.toFixed(6)+'°, '+lon.toFixed(6)+'°';
  };
}

function addResults(select,name,rows) {
  if(!rows.length)return;
  const group=node('optgroup',{label:name});
  for(const row of rows){
    const label=row.code?row.code+' · '+row.name:row.name+', '+row.country;
    const option=new Option(label,row.code??row.latitude+','+row.longitude);
    option.place=row;
    group.append(option);
  }
  select.append(group);
}

function coordinatePair(text){
  const parts=text.trim().split(/\s*,\s*|\s+/);
  if(parts.length!==2||parts.some(value=>!value))return;
  const pair=parts.map(Number);
  if(pair.every(Number.isFinite))return pair;
}

export function geographicForm(parent,world,sim,selected) {
  const params=new URL(location.href).searchParams;
  const life=new AbortController();
  parent.closest('dialog').addEventListener('close',()=>life.abort(),{once:true});
  const flyTo=globePanel(parent,life.signal,(a,b)=>{
    lat.value=a.toFixed(8);
    lon.value=b.toFixed(8);
    mode.value='coordinates';
    refresh();
  });
  const form=node('form',{className:'configuration earth-form'});
  const aircraft=field(form,'Aircraft',node('select',{id:'vehicleType'}));
  for(const [key,choice] of world.choices){
    if(choice.entity && sim.status(choice)==='active')aircraft.add(new Option(choice.label,key));
  }
  if(selected && world.choices.has(selected))aircraft.value=selected;
  const mode=field(form,'Start from',node('select',{id:'locationMode'}));
  mode.add(new Option('Airport or place','search'));
  mode.add(new Option('Latitude and longitude','coordinates'));
  if(params.has('lat'))mode.value='coordinates';
  const search=field(form,'Search',node('input',{
    id:'earthSearch',type:'search',autocomplete:'off',placeholder:'Airport code, name or city',
    value:params.get('airport')??params.get('q')??''
  }));
  const places=field(form,'Location',node('select',{id:'earthAirport'}));
  const runways=field(form,'Departure runway',node('select',{id:'earthRunway'}));
  const diagram=node('canvas',{className:'wide runway-diagram',width:640,height:240});
  form.append(diagram);
  const coordinate=(text,id,min,max)=>field(form,text,node('input',{
    id,type:'number',required:true,step:'any',min,max,value:params.get(id)??''
  }),false);
  const lat=coordinate('Latitude','lat',-84.999999999,84.999999999);
  const lon=coordinate('Longitude','lon',-179.999999999,179.999999999);
  const status=node('output',{className:'wide',id:'scenario-status'});
  status.setAttribute('aria-live','polite');
  const start=node('button',{className:'primary wide',id:'launchFleet',type:'submit',textContent:'Start flight'});
  form.append(status,start);
  parent.append(form);
  let task,timer,airport;
  const coords=()=>mode.value==='coordinates';
  const place=()=>!coords()&&places.selectedOptions[0]?.place;
  const plane=()=>world.choices.get(aircraft.value)?.entity.tags.includes('Aircraft');
  const spawn=()=>plane()?(airport?'runway':'airborne'):'hover';
  const point=()=>coords()?[lat.valueAsNumber,lon.valueAsNumber]:[place()?.latitude,place()?.longitude];
  function update(){
    for(const input of [lat,lon])input.disabled=input.parentElement.hidden=!coords();
    search.disabled=search.parentElement.hidden=coords();
    places.disabled=places.parentElement.hidden=coords()||places.length===0;
    runways.disabled=diagram.hidden=runways.parentElement.hidden=!airport;
    const ready=coords()?lat.validity.valid&&lon.validity.valid:!!place()&&(!place().code||!!airport);
    start.disabled=!ready||!world.choices.get(aircraft.value)?.sessions?.get(spawn())?.hasControls;
    if(airport){
      const row=airport.departures[runways.selectedIndex];
      runwayDiagram(diagram,airport.departures,runways.selectedIndex);
      flyTo(...threshold(airport,row));
    }else if(ready)flyTo(...point());
  }
  function reset(lookup) {
    clearTimeout(timer);
    task?.abort();
    task=new AbortController();
    if(lookup)places.replaceChildren();
    airport=undefined;
    runways.replaceChildren();
    status.textContent='';
    update();
    return task.signal;
  }
  async function choose(signal){
    const row=place();
    if(!row?.code)return;
    flyTo(row.latitude,row.longitude);
    status.textContent='Loading runways…';
    try{
      const origin=await query('origin',{airport:row.code},signal);
      signal.throwIfAborted();
      airport=origin;
      for(const {runway,length,heading} of airport.departures){
        runways.add(new Option(runway+' · '+Math.round(heading)+'° true · '+Math.round(length)+' m',runway));
      }
      if(origin.departures.some(d=>d.runway===params.get('runway')))runways.value=params.get('runway');
      status.textContent='';
    }catch(error){if(!signal.aborted)status.textContent=error.message;}
    if(!signal.aborted)update();
  }
  function refresh(event){
    const signal=reset(true);
    const q=search.value.trim();
    if(coords()||!q)return;
    if(q.length<2)return;
    const pair=coordinatePair(q);
    if(pair){
      // A single longitude digit already forms a valid pair. Only commit
      // immediately when the whole pair arrived together (paste or autofill).
      if(event?.type==='input' && event.inputType!=='insertFromPaste' && event.data?.trim()!==q){
        status.textContent='Press Enter or Tab to use these coordinates.';
        return;
      }
      [lat.value,lon.value]=pair;
      search.value='';
      mode.value='coordinates';
      return update();
    }
    timer=setTimeout(async()=>{
      try{
        status.textContent='Searching…';
        const [fields,towns]=await Promise.all([query('search',{q},signal),query('places',{q},signal).catch(()=>[])]);
        signal.throwIfAborted();
        if(!fields.length&&!towns.length)throw Error('No locations found.');
        const exact=fields.some(r=>[r.iata,r.code].includes(q.toUpperCase()));
        const citiesFirst=!exact&&towns[0]?.name.toLowerCase()===q.toLowerCase();
        if(citiesFirst)addResults(places,'Places',towns);
        addResults(places,'Airports',fields);
        if(!citiesFirst)addResults(places,'Places',towns);
        status.textContent='';
        update();
        await choose(signal);
      }catch(error){if(!signal.aborted)status.textContent=error.message;}
    },320);
  }
  life.signal.addEventListener('abort',()=>{clearTimeout(timer);task?.abort();},{once:true});
  mode.onchange=search.oninput=refresh;
  search.onkeydown=event=>{
    if(event.isComposing||!['Enter','Tab'].includes(event.key)||!coordinatePair(search.value))return;
    event.preventDefault();
    refresh();
    (event.key==='Tab'&&event.shiftKey?mode:lat).focus();
  };
  places.onchange=()=>choose(reset(false));
  lat.oninput=lon.oninput=aircraft.onchange=runways.onchange=update;
  form.onsubmit=event=>{
    event.preventDefault();
    if(start.disabled)return;
    const url=sim.startAddress(world,aircraft.value,spawn(),'three');
    const [lat,lon]=point();
    const options=airport?{airport:place().code,runway:runways.value}:{lat,lon};
    for(const [key,value] of Object.entries(options))url.searchParams.set(key,value);
    url.searchParams.set('camera','chase');
    location.assign(url);
  };
  refresh();
}
