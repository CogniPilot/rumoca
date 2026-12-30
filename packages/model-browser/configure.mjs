import {geographicForm} from './geographic.mjs';
import {browserWidgets as gui, browserChoices} from './gui-browser.mjs';

export const groupNames = new Map(browserChoices.filter(c=>c.owner==='types').map(c=>[c.value,c.label]));
export function typeOf(item) {
  const tag = item.tags.find(t=>groupNames.has(t));
  return groupNames.get(tag) ?? item.tags[0] ?? item.kind;
}

const node = (tag,text='')=>Object.assign(document.createElement(tag),{textContent:text});
const link = (label,url) => Object.assign(node('a',label),{href:url});
const byName = (a,b)=>a.name.localeCompare(b.name);

function field(parent, id, widget) {
  const label=node('label',widget.label);
  const select=Object.assign(node('select'),{id});
  label.append(select);
  parent.append(label);
  return select;
}

function entityOptions(control, world, sim) {
  const groups = new Map();
  control.add(new Option(gui.clearEntity.label, sim.noEntity));
  for (const [key, choice] of world.choices) {
    if (key===sim.noEntity) continue;
    const category=choice.entity ? typeOf(choice.entity) : gui.worlds.label;
    if (!groups.has(category)) groups.set(category,[]);
    groups.get(category).push({name:choice.label,key,choice});
  }
  for (const category of [...groups.keys()].sort()) {
    const group=Object.assign(node('optgroup'),{label:category});
    for (const {name,key,choice} of groups.get(category).sort(byName)) {
      const suffix=sim.status(choice)==='preview'?' · '+gui.preview.label:'';
      group.append(new Option(name+suffix,key));
    }
    control.append(group);
  }
}

function spawnOptions(world, choice, sim) {
  if (!choice.entity || !world.catalog) return world.points.map(p=>new Option(p.label,p.id));
  const groups=[];
  for (const state of ['active','passive','preview']) {
    const group=Object.assign(node('optgroup'),{label:gui[state].label});
    for (const point of world.points) {
      if (sim.status(choice,point.id)===state) group.append(new Option(point.label,point.id));
    }
    if (group.childElementCount) groups.push(group);
  }
  return groups;
}

function placement(world, item, sim) {
  const [key,choice]=[...world.choices].find(([,c])=>c.entity===item) ?? [];
  if (!key) return;
  const point=sim.preferredPoint(world,choice);
  return {id:world.id, name:world.entry.name, world, key, choice,
    score: point ? sim.worldRank(world,choice,point) : -1};
}

function scenarioDetails(form) {
  const section = node('details');
  section.className = 'wide scenario-model';
  const code = node('code');
  const download = link(gui.saveScene.label,'');
  section.append(node('summary',gui.sessionSource.label),code,download);
  form.append(section);
  return (session) => {
    section.hidden=!session?.scene;
    if (!session?.scene) return;
    code.textContent=session.scene;
    download.href='data:text/plain;charset=utf-8,'+encodeURIComponent(session.scene);
    download.download='PlacementScene.mo';
  };
}

export function installedScenario(worlds, source) {
  const normalize = text=>text.replaceAll('\r\n','\n').trim();
  const input=normalize(source);
  for (const world of worlds) {
    for (const [key,choice] of world.choices) {
      for (const [spawn,entry] of choice.sessions ?? []) {
        if (entry.scene && normalize(entry.scene)===input) return {world,key,spawn};
      }
    }
  }
}

function scenarioPicker(parent, worlds, address) {
  const load = node('button',gui.openScene.label);
  load.type='button';
  const input = Object.assign(node('input'),{type:'file',accept:'.mo',hidden:true});
  const status = node('output');
  status.setAttribute('aria-live','polite');
  load.onclick=()=>input.click();
  input.onchange=async()=>{
    const file=input.files[0];
    if (!file) return;
    input.value='';
    const selected=file.size<=1_048_576 && installedScenario(worlds,await file.text());
    if (!selected) {
      status.textContent=gui.openScene.activeLabel;
      return;
    }
    // A file only selects a known placement. Never execute an uploaded model.
    const {world,key,spawn}=selected;
    const url=new URL(address);
    url.searchParams.set('choose',world.id);
    url.searchParams.set('model',world.choices.get(key).entity.id);
    url.searchParams.set('spawn',spawn);
    location.assign(url);
  };
  parent.append(input,load,status);
}

export function buildConfiguration(sim, catalog, address) {
  const worlds=catalog.filter(w=>w.entry && w.points.length);
  const options=new Map();
  for (const world of worlds) {
    options.set(world.entry,[world]);
    for (const {entity} of world.choices.values()) {
      if (!entity) continue;
      if (!options.has(entity)) options.set(entity,[]);
      const choices=options.get(entity);
      if (!choices.some(entry=>entry.world===world)) choices.push(placement(world,entity,sim));
    }
  }
  for (const [item,choices] of options) {
    if (item.kind==='Entities') choices.sort((a,b)=>b.score-a.score || byName(a,b));
  }
  function capability(item) {
    if (!options.has(item)) return;
    if (item.kind==='Worlds') return [...options.get(item)[0].choices.values()].some(c=>sim.status(c)==='active')?'active':'passive';
    return sim.status(options.get(item)[0].choice);
  }
  function mount(parent,item) {
    const available=options.get(item);
    if (!available?.length) return;
    const entityFirst=item.kind==='Entities';
    if(!entityFirst && item.tags.includes('Geographic'))
      return geographicForm(parent,available[0],sim,address.searchParams.get('selected'));
    const controls=sim.launcher;
    const form=node('form');
    form.className='configuration';
    const selector=field(form,entityFirst?'worldType':'vehicleType',entityFirst?controls.world:controls.entity);
    selector.parentElement.className='wide';
    if (entityFirst) {
      for (const {id,name,choice} of available) {
        selector.add(new Option(name+' · '+gui[sim.status(choice)].label,id));
      }
      const requested=address.searchParams.get('choose');
      if (available.some(w=>w.id===requested)) selector.value=requested;
    } else {
      entityOptions(selector,available[0],sim);
      const requested=address.searchParams.get('selected');
      if (available[0].choices.has(requested)) selector.value=requested;
    }
    const spawn=field(form,'entrySpawn',controls.spawn);
    const catalogWorld=available[0].catalog || available[0].world?.catalog;
    const renderer=sim.rendererMenu(field(form,'entryRenderer',controls.renderer),address,catalogWorld ? 'modelica' : undefined);
    if (catalogWorld) {
      spawn.parentElement.className=renderer.parentElement.className='wide';
    }
    const t=sim.hardwareText;
    const build=sim.sessionBuild(address.searchParams);
    const mode=field(form,'executionMode',{label:t.build});
    mode.add(new Option(t.precompiled,'precompiled'));
    mode.add(new Option(t.optimized,'optimize'));
    if(build.optimize)mode.value='optimize';
    const target=field(form,'targetFps',{label:t.target});
    for(const hz of t.targets)target.add(new Option(hz+' '+t.fps,hz));
    target.value=build.targetHz;
    const tip=Object.assign(node('p',t.explain),{id:'buildExplanation',className:'wide'});
    mode.setAttribute('aria-describedby',tip.id);
    form.append(tip);
    let access;
    function withMode(url){
      if(access.showTuning){
        url.searchParams.set('build','optimize');
        url.searchParams.set('target',target.value);
      } else {
        url.searchParams.delete('build');
        url.searchParams.delete('target');
      }
      return url;
    }
    const status=Object.assign(node('output'),{id:'scenario-status',className:'wide'});
    const submit=Object.assign(node('button'),{type:'submit',id:'launchFleet',className:'primary'});
    submit.setAttribute('aria-keyshortcuts',controls.start.key);
    const match=Object.assign(node('a',gui.match.label),{className:'match',id:'watchMatch'});
    const advanced=link(gui.optionsLink.label,'');
    const actions=node('div');
    actions.className='actions wide';
    actions.append(submit,match,advanced);
    form.append(status,actions);
    const source=scenarioDetails(form);
    const selected=()=>entityFirst ? available.find(w=>w.id===selector.value) :
      {world:available[0],key:selector.value,choice:available[0].choices.get(selector.value)};
    function update() {
      const {world,key,choice}=selected();
      const state=sim.status(choice,spawn.value);
      const empty=key===sim.noEntity;
      access=sim.launchForm(world,key,spawn.value,mode.value==='optimize');
      mode.parentElement.hidden=mode.disabled=!access.canBuild;
      tip.hidden=target.parentElement.hidden=!access.showTuning;
      status.textContent=empty?gui.clearEntity.activeLabel:gui[state].label;
      if (!empty && state==='preview' && choice.missing?.length) status.textContent+=' · '+choice.missing.join(', ');
      submit.textContent=empty?gui.configure.activeLabel:access.createCharacter?controls.start.activeLabel:
        access.preview?gui.viewPreview.label:controls.start.label;
      source(choice.sessions?.get(spawn.value));
      advanced.hidden=!access.showAdvanced;
      if (access.showAdvanced) advanced.href=sim.setupAddress('configure',world,key,spawn.value,renderer.value);
      const duel=sim.matchAddress(world,key,renderer.value);
      match.hidden=!duel;
      if (duel) match.href=withMode(duel);
    }
    function setPoints(requested) {
      const {world,choice}=selected();
      spawn.replaceChildren(...spawnOptions(world,choice,sim));
      spawn.value=sim.preferredPoint(world,choice,requested)?.id;
      update();
    }
    selector.onchange=()=>setPoints();
    mode.onchange=target.onchange=renderer.onchange=spawn.onchange=update;
    form.onsubmit=event=>{
      event.preventDefault();
      const {world,key}=selected();
      if(entityFirst && world.entry.tags?.includes('Geographic')){
        const url=new URL(address);
        url.searchParams.set('model',world.entry.id);
        url.searchParams.set('selected',key);
        url.hash='worlds';
        return location.assign(url);
      }
      location.assign(withMode(sim.startAddress(world,key,spawn.value,renderer.value)));
    };
    setPoints(!entityFirst || address.searchParams.get('choose')===selector.value ? address.searchParams.get('spawn') : undefined);
    parent.append(form);
  }
  function shortcuts(parent) {
    const launch=document.getElementById('launch');
    if(address.searchParams.get('sim')==='1') hardwareSetup(parent,sim,address);
    if (worlds.some(w=>w.catalog)) {
      scenarioPicker(parent,worlds,address);
      if (address.searchParams.get('sim')==='1') {
        launch.href='#worlds';
        launch.querySelector('span').textContent=gui.worldPicker.label;
        launch.title=gui.worldPicker.label;
        launch.setAttribute('aria-label',launch.title);
      }
      return;
    }
    const {multiplayer,training}=sim.launcher;
    const train=sim.setupAddress('configure');
    train.searchParams.set('training','choose');
    parent.append(link(multiplayer.label,sim.setupAddress('fleet')),link(training.label,train));
    if (address.searchParams.get('sim')==='1') {
      launch.href=sim.setupAddress('configure');
      launch.title=gui.optionsLink.label;
      launch.setAttribute('aria-label',launch.title);
      launch.querySelector('span').textContent=launch.title;
    }
  }
  return {capability,mount,shortcuts};
}

function measuredRows(title,labels,values) {
  const details=node('details'), table=node('table');
  details.append(node('summary',title),table);
  const header=table.createTHead().insertRow();
  for(const text of labels)header.append(node('th',text));
  const body=table.createTBody();
  for(const valuesRow of values){
    const row=body.insertRow();
    for(const data of valuesRow)row.insertCell().textContent=data;
  }
  return details;
}

function calibrationRows(t,info) {
  const rows=[];
  const size=n=>n<1024 ? n+' B' : n<1048576 ? n/1024+' KiB' : n/1048576+' MiB';
  const time=ms=>ms<.001?(ms*1e6).toFixed(1)+' ns':ms.toFixed(3)+' '+t.units;
  const operation=r=>[({reduce:t.treeReduction,sum:t.orderedSum,atomic:t.atomicReduction,
    map:t.map,stream:t.sequential,chase:t.chase,stride:t.stride,matmul:t.matmul})[r.kind]??r.kind,
    r.kind==='map'?r.depth:'',r.precision?'f'+r.precision:'',r.tile?t.tile+' '+r.tile:''].filter(Boolean).join(' · ');
  if(info.cpu){
    const sets=info.cpu.filter(v=>v.kind==='stream');
    rows.push(measuredRows(t.memoryTime,[t.workingSet,t.sequential,t.stride,t.chase],
      sets.map(({bytes})=>[size(bytes),...['stream','stride','chase'].map(k=>
        info.cpu.find(r=>r.bytes===bytes&&r.kind===k)?.ns.toFixed(2)??'—')])));
    rows.push(measuredRows(t.operations,[t.processor,t.size,t.steps,'ns',t.p95+' (ns)'],
      info.cpu.filter(r=>r.precision && !r.side).map(v=>
        [operation(v),size(v.bytes),v.depth,v.ns.toFixed(2),v.p95_ns.toFixed(2)])));
  }
  if(info.curves){
    const fit=measuredRows(t.modelFit,[t.workloads,t.fit,t.error,t.size,t.prediction],
      info.curves.flatMap(r=>r.estimates.map(e=>[operation(r),r.method,
        r.error_percent==null?'—':r.error_percent.toFixed(1)+'%',size(e.bytes),time(e.sweep_ms)])));
    fit.querySelector('summary').after(node('p',t.precisionHint));
    rows.push(fit);
  }
  if(info.transfers)rows.push(measuredRows(t.transfers,[t.size,t.upload,t.readback],
    info.transfers.map(v=>[size(v.bytes),time(v.upload),time(v.readback)])));
  const devices=info.device??[];
  if(devices.length)rows.push(measuredRows(t.kernels,[t.workloads,t.size,t.layout,t.lanes,t.steps,t.total,t.p95],
    devices.filter(r=>!r.side&&r.threads).map(v=>[operation(v),size(v.bytes),v.threads,v.lanes,
      v.iterations,time(v.ready_ms),time(v.p95_ms)])));
  if(info.cpu)rows.push(measuredRows(t.matmul,[t.device,t.precision,t.size,t.tile,t.total,t.p95],
    [...info.cpu,...devices].filter(v=>v.side).map(v=>[v.threads?t.graphics:t.processor,'f'+v.precision,v.side,
      v.tile||'—',time(v.ready_ms??v.ns*v.accesses/1e6),time(v.p95_ms??v.p95_ns*v.accesses/1e6)])));
  if(info.failure)rows.push(node('p',info.failure));
  return rows;
}

function hardwareInfo(text,info) {
  const grid=node('div');
  grid.className='hardware-grid';
  function card(label,title,subtitle) {
    const panel=node('section');
    panel.append(node('span',label),node('strong',title),node('small',subtitle));
    grid.append(panel);
  }
  const gpu=info.graphics, gl=info.gl;
  card(text.cpu,info.threads ? info.threads+' '+text.logical : text.hiddenName,info.system);
  card(text.gpu,gpu ? gpu.name || text.hiddenName : gl?.renderer || text.unavailable,
    [gpu && 'WebGPU',gl?.version?.split(' (')[0]].filter(Boolean).join(' · '));
  const details=node('details'), data=node('dl');
  const row=(key,value)=>data.append(node('dt',key),node('dd',String(value)));
  details.append(node('summary',text.details),data);
  row(text.system,info.system);
  if(info.memory)row(text.memory,info.memory+' GiB');
  row(text.display,info.screen.slice(0,2).join(' × ')+' · '+info.screen[2]+'×');
  row('WebAssembly SIMD',info.simd?text.supported:text.limited);
  row(text.shared,info.shared?text.supported:text.limited);
  for(const [k,v] of Object.entries(gl??{}))row('WebGL '+k,v);
  for(const item of [gpu,info.low].filter(Boolean)){
    row('WebGPU',item.name||text.hiddenName);
    for(const [k,v] of Object.entries(item.info))row(k,v);
    row(text.features,item.features.join(', '));
    for(const [k,v] of Object.entries(item.limits))row(k,v.toLocaleString());
  }
  const technical=node('details');
  technical.append(node('summary',text.measurements),...calibrationRows(text,info));
  return [grid,technical,details];
}

function timingTable(t,results) {
  const table=node('table');
  const head=table.createTHead().insertRow();
  for(const name of [t.lighting,t.processor,t.graphics])head.append(node('th',name));
  const body=table.createTBody();
  for(const [i,{times}] of results.entries()){
    const row=body.insertRow();
    row.append(node('th',i?t.night:t.day));
    for(const col of [0,2]) {
      const cell=row.insertCell();
      if(times[col]<0)cell.textContent='—';
      else {
        cell.textContent=times[col+1].toFixed(2)+' '+t.units;
        cell.append(node('small',t.host+' '+times[col].toFixed(2)+' '+t.units));
      }
    }
  }
  return table;
}

function hardwareSetup(parent,sim,address) {
  const t=sim.hardwareText;
  const open=node('button',sim.launcher.hardware.label);
  const panel=node('dialog'), heading=node('h2',t.title), info=node('div'), results=node('div');
  const message=node('output'), footer=node('footer');
  const close=node('button',t.close), run=node('button',t.retry), reset=node('button',t.reset);
  panel.className='hardware-panel';
  heading.id='hardwareTitle';
  panel.setAttribute('aria-labelledby',heading.id);
  message.setAttribute('aria-live','polite');
  const download=node('button',t.exportProfile);
  download.title=t.browserPrivacy;
  download.hidden=true;
  footer.append(reset,download,run,close);
  panel.append(heading,node('p',t.intro),info,results,message,footer);
  parent.append(open);
  document.body.append(panel);
  let task;
  async function measure() {
    const {signal}=task=new AbortController();
    download.hidden=true;
    reset.disabled=run.disabled=true;
    heading.textContent=t.title;
    message.textContent=t.measuring;
    results.replaceChildren();
    try {
      const report=await sim.configureHardware(signal,system=>info.replaceChildren(...hardwareInfo(t,system)));
      if(signal.aborted)return;
      heading.textContent=t.ready;
      const why=node('details');
      why.append(node('summary',t.how),node('p',t.help),node('p',t.note));
      const check=node('button',t.heldOut);
      const comparison=node('div');
      check.onclick=async()=>{
        check.disabled=true;
        comparison.textContent=t.measuring;
        try {
          const rows=await sim.checkLighting(signal);
          if(!signal.aborted)comparison.replaceChildren(timingTable(t,rows));
        } catch(error){comparison.textContent=error.message;}
        finally{check.disabled=false;}
      };
      const {profile}=report;
      const counts=[t.processor+' '+profile.processor.length,t.graphics+' '+profile.device.length];
      results.append(node('h3',t.measuredCount+' · '+counts.join(' · ')),node('p',t.readyTip),node('p',t.modelInfo),why);
      why.append(check,comparison);
      download.hidden=false;
      download.onclick=()=>{
        const a=document.createElement('a');
        a.href=URL.createObjectURL(new Blob([JSON.stringify(profile)],{type:'application/json'}));
        a.download='rumoca-hardware.json';
        a.click();
        setTimeout(()=>URL.revokeObjectURL(a.href),1000);
      };
      message.textContent=report.stored?t.saved+' · '+t.local:report.stored===false?t.unsaved:t.measured;
    }catch(error){
      if(!signal.aborted)message.textContent=t.failed+' · '+error.message;
    }finally{
      if(!signal.aborted)reset.disabled=run.disabled=false;
    }
  }
  panel.onclose=()=>task?.abort();
  close.onclick=()=>panel.close();
  open.onclick=()=>{panel.showModal();measure();};
  run.onclick=measure;
  reset.onclick=()=>{
    heading.textContent=t.title;
    download.hidden=true;
    download.onclick=null;
    info.replaceChildren();
    message.textContent=sim.resetHardware()?t.defaultStatus:t.unsaved;
    results.replaceChildren();
  };
  if(address.searchParams.get('hardware')==='1')open.click();
}
