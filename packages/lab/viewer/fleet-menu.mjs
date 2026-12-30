import {catalogSites} from './catalog-placements.mjs';
import {setRenderer} from './renderer-choice.mjs';
import {launcher} from './gui-launcher.mjs';
import {hasEmptyDrive,hasPurdueFlight,launchAddress,modelDisplayName,noEntity,pageWorld,stagedCoastalWorld,worldPicker,worldProtocol,worldRooms,worlds} from './worlds.mjs';
import {createNamedRoom,namedRoomChannel,namedRoomId,observeDirectory,privateRoom,publicRoom,validFleetRoom} from './fleet-directory.mjs';
import {optionalFleetSeat} from './fleet-seat.mjs';
import {fleetNetworkChanges,legacyFleetService,multiplayerUnavailable} from './fleet-network.mjs';
import {bindPlayerName} from './fleet-name.mjs';
import {validRoomName} from './vendor/names.js';

export async function chooseVehicle(url){
  const lobby=()=>legacyFleetService('lobby');
  const $=id=>document.getElementById(id);
  const dialog=$('vehiclePicker'),form=dialog.querySelector('form'),vehicles=$('vehicleType');
  const world=$('worldType'),protocols={},pickers={};
  for(const id of Object.keys(worlds)){if(worldRooms(id))protocols[id]=await worldProtocol(id);pickers[id]=await worldPicker(id);}
  const hasSetup=Boolean($('scenario-status'));
  const singlePlayerWorlds = [];
  if (!hasSetup) {
    const [available, coastal, purdue] = await Promise.all([hasEmptyDrive(), stagedCoastalWorld(), hasPurdueFlight()]);
    const labels = {[noEntity]: 'None'};
    if (available) labels.defender = await modelDisplayName('Entities.' + worlds.empty.entities.defender + '.Plant').catch(() => 'Defender 110');
    singlePlayerWorlds.push({id: 'empty', name: 'Empty World', labels});
    if (coastal) singlePlayerWorlds.push(coastal);
    if (purdue) singlePlayerWorlds.push({id: 'purdue-airport', name: 'Purdue University Airport', labels: {f16: 'F-16'}});
  }
  for(const entry of singlePlayerWorlds){
    if(![...world.options].some(option=>option.value===entry.id))world.add(new Option(entry.name,entry.id));
  }
  if(!hasSetup){
    const worldLabel=dialog.querySelector('label[for="worldType"]');
    dialog.querySelector('label[for="vehicleType"]').before(worldLabel,world);
  }
  const localVehicles=[...vehicles.options];
  let singlePlayerSelection = false;
  function switchVehicles(){
    if(hasSetup)return;
    const entry = singlePlayerWorlds.find(entry=>entry.id===world.value);
    if(entry)vehicles.replaceChildren(...Object.entries(entry.labels).map(([id,label])=>new Option(label,id)));
    else if(singlePlayerSelection)vehicles.replaceChildren(...localVehicles);
    singlePlayerSelection = Boolean(entry);
  }
  const protocol=()=>protocols[world.value],rooms=()=>Object.hasOwn(worlds,world.value)&&worldRooms(world.value)&&!vehicles.selectedOptions[0]?.dataset.solo,
    elsewhere=()=>pageWorld()!==world.value;
  const spawn=$('entrySpawn'),mapButton=$('entryMapOpen'),mapDialog=$('entryMap');
  const canvas=$('entryMapCanvas'),mapChoice=$('entryMapChoice');
  const mapLifetime=new AbortController();
  let map,observer,mapped=[];
  function listSpawns(){
    const points=catalogSites.get(vehicles.selectedOptions[0])??pickers[world.value]?.spawnPoints?.(vehicles.value,multi)??[];
    const previous=spawn.value;
    mapped=points.filter(p=>Number.isFinite(p.x)&&Number.isFinite(p.y));
    const options=points.map(p=>new Option(p.label,p.id));
    spawn.replaceChildren(...options);
    if(options.some(o=>o.value===previous))spawn.value=previous;
    mapChoice.replaceChildren(...mapped.map(p=>new Option(p.label,p.id)));
  }
  function drawMap(){
    if(map&&mapDialog.open)map.draw(null,null,mapped,mapChoice.value);
  }
  mapButton.onclick=()=>{
    if(!mapped.length)return;
    mapChoice.value=mapped.some(p=>p.id===spawn.value)?spawn.value:mapped[0].id;
    mapDialog.showModal();
    if(!map){
      map=pickers[world.value].map(canvas,id=>{mapChoice.value=id;drawMap();},mapLifetime.signal);
      observer=new ResizeObserver(drawMap);observer.observe(canvas);
    }
    map.fit();drawMap();
  };
  mapChoice.onchange=drawMap;
  $('entryMapFit').onclick=()=>map.fit();
  $('entryMapIn').onclick=()=>map.zoom(1.5);
  $('entryMapOut').onclick=()=>map.zoom(1/1.5);
  $('entryMapBack').onclick=()=>mapDialog.close();
  $('entryMapUse').onclick=()=>{
    if(mapped.some(p=>p.id===mapChoice.value))spawn.value=mapChoice.value;
    mapDialog.close();
  };
  mapDialog.onclose=()=>mapButton.focus({preventScroll:true});
  const browser=$('fleetBrowser'),list=$('publicFleets'),launch=$('launchFleet'),status=$('fleetLaunchStatus');
  const moreOptions=$('entryOptions');
  const playerName=$('entryPlayerName'),savePlayerName=bindPlayerName(playerName);
  const nameField=$('fleetName'),access=$('fleetAccess'),password=$('fleetPassword'),sort=$('fleetSort');
  const invited=url.searchParams.get('join')==='1',room=url.searchParams.get('room')?.trim()||publicRoom;
  const number=Number(url.searchParams.get('fleet'))||1;
  const validInvite=validFleetRoom(url.searchParams.get('room')?.trim()??'')&&Number.isSafeInteger(number)&&number>0&&number<=1000000;
  const inviteName=url.searchParams.get('fleetName');
  let multi,discovery,rows=[],busy=false,inviteFull=false;
  let finish;
  const chosen=new Promise(resolve=>{finish=resolve;});
  const invitedFleet=$('inviteChoice');
  if(invited&&validInvite){
    invitedFleet.hidden=false;
    invitedFleet.querySelector('span').textContent='Invited fleet · '+(namedRoomId(room)?
      (validRoomName(inviteName)?inviteName:'Named server'):room+' · '+number);
    invitedFleet.querySelector('input').checked=true;
  }
  const choice=()=>browser.querySelector('input:checked')?.value??'any';
  function selection(){
    const option=choice(),invite=option==='invite';
    const named=invite&&namedRoomId(room)?{id:room,name:validRoomName(inviteName)?inviteName:'Named server'}:
      rows.find(row=>row.id===option);
    if(named)return {room:named.id,fleet:1,exact:true,named};
    const fleet=invite?number:Number(option)||rows.find(row=>!row.id&&row.protocol===protocol()&&row.count<10)?.fleet||nextFleet();
    return {room:invite?room:publicRoom,fleet,exact:option!=='any'};
  }
  function nextFleet(){
    const existing=new Set(rows.map(row=>row.fleet));let n=1;while(existing.has(n))n++;return n;
  }
  function update(){
    const target=selection();
    const host=choice()==='host',locked=!elsewhere()&&(host?access.value==='private':privateRoom(target.room));
    const count=host?undefined:target.named?rows.find(row=>row.id===target.room)?.count:
      target.room===publicRoom?rows.find(row=>row.fleet===target.fleet)?.count:undefined;
    const listed=target.named?rows.find(row=>row.id===target.room):
      target.room===publicRoom?rows.find(row=>!row.id&&row.fleet===target.fleet):undefined;
    const differentVersion=!host&&listed&&listed.protocol!==protocol();
    const full=count>=10||(choice()==='invite'&&inviteFull);
    // One line names the fleet or the world that the folded choices have set.
    const fleetName=!multi?null:host?'Host a server':choice()==='invite'?invitedFleet.querySelector('span').textContent:
      choice()==='any'?'First available public fleet':target.named?.name??'Regatta '+target.fleet;
    $('entryChoice').textContent=fleetName??world.selectedOptions[0]?.textContent??'';
    $('fleetHostFields').hidden=!host;
    $('fleetPasswordLabel').hidden=!locked;
    password.disabled=busy||!locked;
    launch.disabled=busy||(multi&&(full||differentVersion));
    if(multi){
      launch.textContent=host?'Host server':differentVersion?'Different version':full?'Fleet full':choice()==='invite'?'Join this fleet':'Join fleet';
      if(count!==undefined)launch.textContent+=' · '+count+'/10';
    }else launch.textContent=vehicles.selectedOptions[0]?.hasAttribute('data-editor')?launcher.start.activeLabel:launcher.start.label;
    const chooseSpawn=spawn.options.length>0;
    mapButton.hidden=!mapped.length;
    $('entrySpawnFields').hidden=!chooseSpawn;
    spawn.disabled=mapButton.disabled=busy||!chooseSpawn;
    vehicles.disabled=busy;
    world.disabled=browser.disabled=$('pickSolo').disabled=busy;
    $('pickFleet').disabled=busy||!rooms();
  }
  let directoryRows=[],serviceRows=[],directoryStatus='';
  function display(){
    const name=row=>row.name??'Regatta '+row.fleet;
    const fleetRows=[...directoryRows,...serviceRows.filter(service=>!directoryRows.some(row=>!row.id&&row.fleet===service.fleet))];
    const fleetsNow=fleetRows.filter(row=>(namedRoomId(row.id)?validRoomName(row.name):Number.isSafeInteger(row.fleet)&&row.fleet>0)&&
      Number.isInteger(row.count)&&row.count>0&&row.count<=10).sort((a,b)=>{
      const byName=name(a).localeCompare(name(b),undefined,{numeric:true});
      if(sort.value==='name')return byName;
      if(sort.value==='players')return b.count-a.count||byName;
      const accessOrder=Number(privateRoom(a.id))-Number(privateRoom(b.id));
      return (sort.value==='private'?-accessOrder:accessOrder)||b.count-a.count||byName;
    });
    if(fleetsNow.length!==rows.length||fleetsNow.some((r,i)=>r.id!==rows[i].id||r.name!==rows[i].name||r.fleet!==rows[i].fleet||r.count!==rows[i].count||r.protocol!==rows[i].protocol)){
      const previous=choice(),focused=list.contains(document.activeElement);
      rows=fleetsNow;
      const entries=rows.map(entry=>{
        const {id,fleet,count}=entry;
        const row=document.createElement('tr'),label=document.createElement('label'),radio=document.createElement('input');
        radio.type='radio';radio.name='fleetChoice';radio.value=id??String(fleet);
        radio.disabled=count===10||entry.protocol!==protocol();radio.checked=previous===radio.value;
        label.append(radio,name(entry));row.insertCell().append(label);
        row.insertCell().textContent=count+'/10';
        row.insertCell().textContent=entry.protocol!==protocol()?'Different version':privateRoom(id)?'Password required':'Public';
        return row;
      });
      list.replaceChildren(...entries);
      if(!browser.querySelector('input:checked'))browser.querySelector('[value="any"]').checked=true;
      if(focused)browser.querySelector('input:checked:not(:disabled)')?.focus();
    }
    $('fleetDirectoryStatus').textContent=rows.length?rows.length+' online':directoryStatus||'No servers listed yet';
    update();
  }
  function startDirectory(){
    discovery=new AbortController();
    const {signal}=discovery;
    observeDirectory({signal,world:world.value,onList:entries=>{directoryRows=entries;display();},onStatus:message=>{directoryStatus=message;display();}});
    const endpoint=lobby();
    if(!endpoint)return;
    async function poll(){
      try{
        const response=await fetch(endpoint,{method:'POST',headers:{'Content-Type':'application/json'},
          body:'{"action":"list"}',cache:'no-store',signal:AbortSignal.any([signal,AbortSignal.timeout(5000)])});
        if(!response.ok)throw Error();
        const data=await response.json();
        if(!signal.aborted&&Array.isArray(data.fleets)){serviceRows=data.fleets;display();}
      }catch{if(!signal.aborted){serviceRows=[];display();}}
      if(!signal.aborted)timer=setTimeout(poll,10000);
    }
    let timer;signal.addEventListener('abort',()=>clearTimeout(timer),{once:true});void poll();
  }
  function mode(requested){
    discovery?.abort();multi=requested&&rooms();listSpawns();
    $('pickSolo').setAttribute('aria-pressed',String(!multi));$('pickFleet').setAttribute('aria-pressed',String(multi));
    browser.hidden=!multi;
    $('entryPlayerNameLabel').hidden=playerName.disabled=!multi;
    status.textContent=multi&&invited&&!validInvite?'Invalid room name in invite. Choose a public fleet.':'';
    // A visitor who must pick a server sees the list. One with a usable invitation, or alone, does not need it.
    if(multi&&!(invited&&validInvite))moreOptions.open=true;
    if(multi){display();startDirectory();}else update();
  }
  fleetNetworkChanges.addEventListener('change',()=>{directoryRows=[];serviceRows=[];mode(multi);},{signal:mapLifetime.signal});
  $('pickSolo').onclick=()=>mode(false);$('pickFleet').onclick=()=>mode(true);
  world.onchange=()=>{switchVehicles();directoryRows=[];serviceRows=[];mode(multi);};
  vehicles.onchange=()=>{
    if(multi&&!rooms()){mode(false);return;}
    listSpawns();update();
  };
  list.onclick=event=>{
    const radio=event.target.closest('tr')?.querySelector('input');
    if(radio&&!radio.disabled&&!browser.disabled&&!event.target.closest('label'))radio.click();
  };
  password.oninput=()=>{status.textContent='';};
  browser.onchange=event=>{
    if(event.target.name==='fleetChoice'||event.target===access)password.value='';
    status.textContent='';
    if(multi&&choice()!=='invite'&&(!discovery||discovery.signal.aborted))startDirectory();
    if(event.target===sort)display();else update();
  };
  form.onsubmit=async event=>{
    event.preventDefault();
    if(busy||launch.disabled)return;
    const vehicle=vehicles.value;
    const renderer=$('entryRenderer');
    if(renderer)setRenderer(url,renderer.value);
    if(!multi){
      const destination=launchAddress(world.value,vehicle,spawn.value,null,url.href);
      if(destination){location.assign(destination);return;}
      dialog.close();finish({world:world.value,vehicle,spawnPoint:spawn.value});return;
    }
    if(!savePlayerName())return;
    const unavailable=multiplayerUnavailable();
    if(unavailable){status.textContent=unavailable;return;}
    const target=selection(),spawnPoint=spawn.value,host=choice()==='host';
    if(host){
      const name=nameField.value.trim();
      if(!validRoomName(name)){status.textContent='Choose a different server name.';nameField.focus();return;}
      const id=createNamedRoom(access.value==='private');
      Object.assign(target,{room:id,fleet:1,exact:true,named:{id,name,host:true}});
    }
    if(elsewhere()){
      location.assign(launchAddress(world.value,vehicle,spawnPoint,{room:target.room,fleet:target.fleet,name:target.named?.name,host:target.named?.host},url.href));
      return;
    }
    if(privateRoom(target.room)&&!password.value){status.textContent='Enter the server password.';password.focus();return;}
    busy=true;update();status.textContent='Joining fleet…';
    try{
      if(target.named)target.named={...target.named,channel:await namedRoomChannel(target.room,password.value)};
      const seat=!target.named?await optionalFleetSeat(lobby(),target.room,target.fleet,target.exact):null;
      password.value='';
      dialog.close();finish({vehicle,spawnPoint,...target,fleet:seat?.fleet??target.fleet,seat});
    }catch(error){
      if(error.message==='Fleet full'&&choice()==='invite'){inviteFull=true;moreOptions.open=true;}
      status.textContent=error.message==='Fleet full'?'That fleet is full. Choose the first available public fleet.':'Could not join the room. Try again.';
    }finally{busy=false;update();}
  };
  dialog.oncancel=e=>e.preventDefault();
  const chosenWorld = url.searchParams.get('choose');
  if(singlePlayerWorlds.some(entry=>entry.id===chosenWorld))world.value=chosenWorld;
  switchVehicles();
  mode(invited||url.searchParams.get('menu')==='fleet');
  dialog.showModal();
  if(url.searchParams.get('training')==='choose'){
    url.searchParams.delete('training');
    history.replaceState(history.state,'',url);
    $('entryModelTraining').click();
  }
  // Enter joins straight from an invitation.
  if(multi&&invited&&validInvite)launch.focus();
  const result=await chosen;
  observer?.disconnect();mapLifetime.abort();
  discovery?.abort();
  return result;
}
