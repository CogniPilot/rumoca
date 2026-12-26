import actions from './gui-actions.json' with {type:'json'};

const panelNames={
  subSensors:'Imaging sonar',subOptical:'Optical camera',cruiserSonarPanel:'Imaging sonar and chart',
  cruiserCameras:'Underwater cameras',fishFinder:'Fish finder',racePanel:'Race clock and results',
  fleetRoster:'Players and NPCs',crewTrim:'Crew & trim',roomChat:'Room chat'
};
const collapsiblePanels=new Set(['racePanel','fleetRoster','crewTrim']);

const shortcuts={play:"Pause or resume",sound:"Mute audio",hudMusic:"Radio",resetSimulation:"Respawn",fleetButton:"Fleet",openChat:"Chat",mainMenu:"Main menu"};

export function harborHud(signal,role){
  const byId=id=>document.getElementById(id);
  const key='ocean-hud-v1-'+(matchMedia('(pointer: coarse)').matches?'touch':'desktop');
  const compactLayout=matchMedia('(max-width: 650px), (max-height: 520px) and (pointer: coarse)');
  let compact=compactLayout.matches,sailing=role==='boat'||role==='sloop';
  let preferences={};
  try{const stored=JSON.parse(localStorage.getItem(key));if(stored && typeof stored==='object')preferences=stored;}catch{}
  if(typeof preferences.racePanel!=='boolean'){
    try{
      const legacy=localStorage.getItem('ocean.racePanel.open');
      if(legacy==='true'||legacy==='false')preferences.racePanel=legacy==='true';
    }catch{}
  }
  function save(id,value){
    preferences[id]=value;
    try{localStorage.setItem(key,JSON.stringify(preferences));}catch{}
  }
  // On a small screen the header's one line has the race clock, and the list of players is put away
  // until the Players button asks for it.
  const enabled=(id,initial=id==='crewTrim'||(id==='fleetRoster'||id==='racePanel')&&!compact)=>
    typeof preferences[id]==='boolean'?preferences[id]:initial;
  const hudMinimize=byId('hudMinimize'),hudReadouts=byId('hudReadouts');
  function header(){
    for(const name of ['telemetry','performance','fpv'])document.body.dataset['hud'+name[0].toUpperCase()+name.slice(1)]=String(enabled(name,name==='fpv'||name==='performance'&&!compact));
    const expanded=enabled('headerExpanded',!compact),label=expanded?'Minimize instruments':'Expand instruments';
    hudReadouts.hidden=!expanded;
    hudMinimize.setAttribute('aria-expanded',String(expanded));
    hudMinimize.setAttribute('aria-label',label);
    hudMinimize.title=label;
  }
  hudMinimize.addEventListener('click',()=>{save('headerExpanded',hudReadouts.hidden);header();},{signal});
  // On a small screen the closed header is one line, and a tap on the line opens it too.
  const compactReadout=byId('hudCompactReadout');
  compactReadout.addEventListener('click',()=>hudMinimize.click(),{signal});
  compactReadout.addEventListener('keydown',event=>{
    if(event.key!=='Enter'&&event.key!==' ')return;
    event.preventDefault();hudMinimize.click();
  },{signal});
  const compassDefault=role==='boat'||role==='drone';
  const audioShortcuts=new Set(['sound','hudMusic']);
  const pinned=id=>enabled('pin-'+id,audioShortcuts.has(id));
  function placeShortcuts(){
    const actions=byId('hudActions'),bar=byId('hudMore').parentElement;
    for(const id of Object.keys(shortcuts)){
      if(pinned(id)&&audioShortcuts.has(id))byId('showPlayerNames').before(byId(id));
      else if(pinned(id))bar.insertBefore(byId(id),byId('hudMore'));
      else if(id==='mainMenu')actions.prepend(byId(id));
      else byId('wreckFlowLink').before(byId(id));
    }
  }
  const heading=document.querySelector('body > header');
  const size=new ResizeObserver(()=>document.body.style.setProperty('--hud-header-bottom',heading.getBoundingClientRect().bottom+'px'));
  size.observe(heading);
  signal.addEventListener('abort',()=>size.disconnect(),{once:true});
  const panelInputs=new Map();
  const trim=byId('crewTrim'),trimButton=byId('hobieTrimButton'),quickTrim=byId('hobieQuickTrim');
  const mainsheet=byId('mainsheetControl'),trimGrid=mainsheet.parentElement;
  const roster=byId('fleetRoster'),playersButton=byId('hudPlayers'),racePanel=byId('racePanel'),raceClock=byId('hudRaceClock'),raceDetail=byId('raceDetail');
  function panelFocus(id){
    const input=panelInputs.get(id);
    const control=input&&selected==='instruments'?input:id==='crewTrim'&&compact?trimButton:id==='fleetRoster'?playersButton:
      id==='racePanel'&&compact&&!raceClock.hidden&&hudReadouts.hidden?raceClock:
      compact?byId('hudMore'):byId('hudInstruments');
    control.focus({preventScroll:true});
  }
  function setPanelVisible(id,visible){
    const details=byId(id);
    const collapsible=collapsiblePanels.has(id);
    if(collapsible)details.dataset.hudDismissed=String(!visible);
    const expanded=!(compact&&(id==='racePanel'||id==='crewTrim'));
    details.open=visible&&(!collapsible||enabled(id+'Expanded',expanded));
    if(id==='crewTrim')trimButton.setAttribute('aria-expanded',String(details.open));
    if(id==='fleetRoster')playersButton.setAttribute('aria-expanded',String(details.open));
    if(id==='racePanel')raceClock.setAttribute('aria-expanded',String(details.open));
  }
  const panelVisible=id=>collapsiblePanels.has(id)?enabled(id):byId(id).open;
  for(const [id,label] of Object.entries(panelNames)){
    const details=byId(id);
    setPanelVisible(id,enabled(id));
    let returnFocus=false;
    details.querySelector('summary').addEventListener('click',event=>{
      if(event.defaultPrevented)return;
      if(collapsiblePanels.has(id)){
        save(id+'Expanded',!details.open);
        return;
      }
      returnFocus=details.open;
      save(id,!details.open);
    },{signal});
    details.addEventListener('toggle',()=>{
      if(id==='crewTrim')trimButton.setAttribute('aria-expanded',String(details.open));
      if(id==='fleetRoster')playersButton.setAttribute('aria-expanded',String(details.open));
      if(id==='racePanel')raceClock.setAttribute('aria-expanded',String(details.open));
      const input=panelInputs.get(id);
      if(input)input.checked=panelVisible(id);
      if(returnFocus&&!details.open)panelFocus(id);
      returnFocus=false;
    },{signal});
    if(id==='roomChat')continue;
    details.classList.add('hud-instrument-panel');
    const close=document.createElement('button');
    close.type='button';close.className='hud-instrument-close';close.textContent='Close';
    close.setAttribute('aria-label','Close '+label);
    details.querySelector('summary').after(close);
    function dismiss(){
      save(id,false);setPanelVisible(id,false);
      const input=panelInputs.get(id);
      if(input)input.checked=false;
      panelFocus(id);
    }
    close.addEventListener('click',dismiss,{signal});
    details.addEventListener('keydown',event=>{
      if(event.key==='Escape'&&!event.defaultPrevented&&!event.isComposing){
        event.preventDefault();dismiss();
      }
    },{signal});
    signal.addEventListener('abort',()=>close.remove(),{once:true});
  }
  function check(label,value,onChange){
    const row=document.createElement('label'),input=document.createElement('input');
    input.type='checkbox';input.checked=value;
    input.addEventListener('change',()=>onChange(input.checked));
    row.append(input,document.createTextNode(label));
    return row;
  }
  function available(details){
    // The exterior view may hide the entire closed panel through CSS. Inspect
    // role selection and connection state rather than its visible rectangle.
    return !details.closest('[hidden]');
  }
  function instruments(){
    const fields=byId('hudWidgets');
    fields.replaceChildren(
      check('Detailed telemetry',enabled('telemetry'),v=>{save('telemetry',v);header();}),
      check('Frame rate and simulation speed',enabled('performance',!compact),v=>{save('performance',v);header();})
    );
    if(['drone','sub'].includes(byId('controlTarget').value)){
      fields.append(check('First-person attitude and heading',enabled('fpv',true),v=>{save('fpv',v);header();}));
    }
    const pins=byId('hudShortcutOptions');pins.replaceChildren();
    for(const [id,label] of Object.entries(shortcuts)){
      pins.append(check(label,pinned(id),value=>{save('pin-'+id,value);placeShortcuts();}));
    }
    const panels=byId('hudPanels');panels.replaceChildren();panelInputs.clear();
    for(const [id,label] of Object.entries(panelNames)){
      const details=byId(id);
      if(!available(details))continue;
      const row=check(label,panelVisible(id),v=>{save(id,v);setPanelVisible(id,v);});
      const input=row.querySelector('input');input.setAttribute('aria-controls',id);
      panelInputs.set(id,input);panels.append(row);
    }
    panels.parentElement.hidden=!panels.childElementCount&&byId('mastCapture').hidden;
  }
  const drawer=byId('vehiclePanel'),closeButton=byId('hudDone');
  const pages={
    controls:[byId('collapsePanel'),byId('vehicleControls')],
    instruments:[byId('hudInstruments'),byId('hudCustomize')],
    settings:[byId('settings'),byId('setup')],
    menu:[byId('hudMore'),byId('hudActions')]
  };
  for(const [id,[tab]] of Object.entries(pages)){
    const label=actions[id].label;
    if(tab.childElementCount===0)tab.textContent=label;
    tab.setAttribute('aria-label',label);
  }
  closeButton.textContent=actions.close.label;
  const motion=matchMedia('(prefers-reduced-motion:no-preference)');
  let selected=null,exitAnimation;
  const secondaryPage=page=>page==='instruments'||page==='settings';
  const opener=page=>compact&&secondaryPage(page)?pages.menu[0]:pages[page][0];
  function layout(){
    document.body.dataset.hudCompact=String(compact);
    const actions=pages.menu[1],menuButton=pages.menu[0];
    const secondary=[pages.instruments[0],pages.settings[0]];
    if(compact)actions.prepend(...secondary);
    else menuButton.before(...secondary);
    if(compact)quickTrim.append(mainsheet);
    else trimGrid.prepend(mainsheet);
    quickTrim.hidden=trimButton.hidden=!compact;
    header();placeShortcuts();
    for(const id of ['racePanel','crewTrim','fleetRoster'])setPanelVisible(id,enabled(id));
    // On a small screen the race panel is asked for, so it opens with its lists showing. On a large one it is
    // always there, and its lists open on a click.
    if(raceDetail.dataset.compact!==String(compact)){raceDetail.dataset.compact=String(compact);raceDetail.open=compact;}
    playersButton.hidden=!available(roster);
    if(selected==='instruments')instruments();
  }
  function hideDrawer(){
    drawer.hidden=true;
    for(const [,content] of Object.values(pages))content.hidden=true;
  }
  function openPanel(page,focus=false){
    if(!page&&!selected&&exitAnimation)return;
    const previous=selected;
    selected=page;
    if(exitAnimation){exitAnimation.cancel();exitAnimation=undefined;}
    for(const [key,[button]] of Object.entries(pages)){
      button.setAttribute('aria-expanded',String(key===page));
    }
    if(!page){
      if(previous&&drawer.contains(document.activeElement))opener(previous).focus({preventScroll:true});
      drawer.inert=true;
      if(previous&&motion.matches&&drawer.animate&&!drawer.hidden){
        const animation=drawer.animate([
          {opacity:1,transform:'translateY(0)'},
          {opacity:0,transform:'translateY(16px)'}
        ],{duration:120,easing:'ease-in'});
        exitAnimation=animation;
        animation.onfinish=()=>{
          if(exitAnimation===animation){exitAnimation=undefined;hideDrawer();}
        };
      }else hideDrawer();
      return;
    }
    drawer.inert=false;
    drawer.hidden=false;
    for(const [key,[,content]] of Object.entries(pages))content.hidden=key!==page;
    const [button]=pages[page];
    byId('hudMenuTitle').textContent=button.textContent;
    closeButton.setAttribute('aria-label','Close '+button.textContent);
    if(page==='instruments')instruments();
    drawer.scrollTop=0;
    if(focus)closeButton.focus({preventScroll:true});
  }
  function closePanel(){
    if(!selected)return;
    const button=opener(selected);
    if(selected==='controls')save('controls',false);
    button.focus({preventScroll:true});
    openPanel(null);
  }
  for(const [page,[button]] of Object.entries(pages)){
    button.addEventListener('click',()=>{
      if(selected===page){closePanel();return;}
      if(page==='controls')save('controls',true);
      openPanel(page,true);
    },{signal});
  }
  closeButton.addEventListener('click',closePanel,{signal});
  trimButton.addEventListener('click',()=>{
    const expanded=!trim.open;
    save('crewTrim',true);save('crewTrimExpanded',expanded);
    setPanelVisible('crewTrim',true);
  },{signal});
  // One tap on the bottom bar opens the list of players and NPCs, and the next puts it away.
  playersButton.addEventListener('click',()=>{
    const show=!(panelVisible('fleetRoster')&&roster.open);
    save('fleetRoster',show);
    if(show)save('fleetRosterExpanded',true);
    setPanelVisible('fleetRoster',show);
    const input=panelInputs.get('fleetRoster');
    if(input)input.checked=show;
  },{signal});
  // The time to the start in the closed header opens the race panel with all of it showing, and the next tap puts it away.
  raceClock.addEventListener('click',()=>{
    const show=!(panelVisible('racePanel')&&racePanel.open);
    save('racePanel',show);
    if(show)save('racePanelExpanded',true);
    setPanelVisible('racePanel',show);
    const input=panelInputs.get('racePanel');
    if(input)input.checked=show;
  },{signal});
  const headcount=new MutationObserver(()=>{
    const count=byId('fleetCount').textContent;
    byId('hudPlayersCount').textContent=count?' '+count:'';
    playersButton.hidden=!available(roster);
  });
  headcount.observe(byId('fleetCount'),{childList:true,characterData:true,subtree:true});
  signal.addEventListener('abort',()=>headcount.disconnect(),{once:true});
  compactLayout.addEventListener('change',event=>{compact=event.matches;layout();},{signal});
  drawer.addEventListener('keydown',event=>{
    if(event.key==='Escape')return;
    if(event.target.closest('.hud-drawer-head,#hudActions,#hudCustomize')||
      (event.target.closest('summary')&&['Enter',' '].includes(event.key)))event.stopPropagation();
  },{signal});
  document.addEventListener('keydown',event=>{
    if(event.key!=='Escape'||!selected||event.defaultPrevented||event.isComposing||
      document.querySelector('dialog[open]')||byId('roomChat').contains(event.target))return;
    event.preventDefault();closePanel();
  },{signal});
  // Dismiss before a menu action opens another dialog or focuses chat.
  byId('hudActions').addEventListener('click',event=>{
    const button=event.target.closest('button');
    if(button&&button!==pages.instruments[0]&&button!==pages.settings[0])closePanel();
  },{capture:true,signal});
  layout();
  openPanel(enabled('controls')?'controls':null);
  byId('hudReset').addEventListener('click',()=>{
    try{localStorage.removeItem('ocean.racePanel.open');}catch{}
    for(const field of ['telemetry','performance','fpv','headerExpanded','racePanelExpanded','fleetRosterExpanded','crewTrimExpanded',...Object.keys(panelNames),'compass-'+role,'mastPanel',...Object.keys(shortcuts).map(id=>'pin-'+id)]){
      delete preferences[field];
    }
    for(const id of Object.keys(panelNames))setPanelVisible(id,enabled(id));
    const compass=byId('showCompass');
    if(!compass.hidden && (compass.getAttribute('aria-pressed')==='true')!==compassDefault)compass.click();
    if(!byId('mastPanel').hidden)byId('mastCapture').click();
    placeShortcuts();header();instruments();
    try{localStorage.setItem(key,JSON.stringify(preferences));}catch{}
  },{signal});
  function section(page, title, ...nodes) {
    if (!Object.hasOwn(pages,page)) throw new Error('Unknown HUD page '+page);
    const panel=document.createElement('section');
    panel.className='control-fields';
    const heading=document.createElement('h3');
    heading.textContent=title;
    panel.append(heading,...nodes);
    pages[page][1].append(panel);
    signal.addEventListener('abort',()=>panel.remove(),{once:true});
    return panel;
  }
  return {enabled,save,openPanel,section,get activePanel(){return selected;},get compact(){return compact;},
    setSailing(active){
      if(sailing===active)return;
      sailing=active;
      if(compact)setPanelVisible('racePanel',enabled('racePanel'));
    }
  };
}
