import {radioSpectrum} from './radio-spectrum.mjs';
const tracks=[
  {title:'Pirate Theme',file:'Pirate1_Theme1.mp3',artist:'Olivier Bérubé'},
  {title:'Tiki Bar Mixer',file:'tiki-bar-mixer.mp3',isrc:'USUAN2000006'},
  {title:'Moonlight Beach',file:'moonlight-beach.mp3',isrc:'USUAN2000005'},
  {title:'Thief in the Night',file:'thief-in-the-night.mp3',isrc:'USUAN1600019'},
  {title:'Maccary Bay',file:'maccary-bay.mp3',isrc:'USUAN1500019'},
  {title:'Mandeville',file:'mandeville.mp3',isrc:'USUAN1100809'},
  {title:'Secret of Tiki Island',file:'secret-of-tiki-island.mp3',isrc:'USUAN1600037',artist:'Kevin MacLeod & Bryan Teoh'},
  {title:'Vibing Over Venus',file:'vibing-over-venus.mp3',isrc:'USUAN2300005'},
  {title:'Wholesome',file:'wholesome.mp3',isrc:'USUAN1900022'}
];
const panelMarkup=`<section id="musicRadio" aria-labelledby="musicRadioTitle" hidden>
  <div class="radio-heading"><h2 id="musicRadioTitle">Radio</h2><button id="musicRadioClose" type="button">Close</button></div>
  <output id="musicTrack" aria-live="polite"></output>
  <span id="musicCredit" hidden><a id="musicSource" target="_blank" rel="noopener">Incompetech</a> · <a href="https://creativecommons.org/licenses/by/4.0/" target="_blank" rel="noopener">CC BY 4.0</a></span>
  <div class="radio-transport">
    <button id="musicPrevious" type="button">Previous</button>
    <button id="music" type="button" aria-pressed="false">Play music</button>
    <button id="musicNext" type="button">Next</button>
    <label><input id="musicShuffle" type="checkbox"> Shuffle</label>
  </div>
  <div class="radio-volume"><label for="musicVolume">Music volume</label><output id="musicVolumeText">100%</output></div>
  <input id="musicVolume" type="range" min="0" max="100" value="100">
</section>`;

export function createMusicRadio(media){
  const volumeKey='ocean_web.musicVolume',shuffleKey='ocean_web.musicShuffle';
  const muteKey='ocean_web.audioMuted';
  let track=tracks[Math.floor(Math.random()*tracks.length)],order=tracks;
  let volume=100,shuffled=false,selected=false,open=false,muted=false,revision=0;
  let priorityAudio=false;
  let context,gain,render,effects,measure;
  try{
    const preference=localStorage.getItem(volumeKey);
    if(/^\d{1,3}$/.test(preference)&&Number(preference)<=100)volume=Number(preference);
    shuffled=localStorage.getItem(shuffleKey)==='on';
    muted=localStorage.getItem(muteKey)==='on';
  }catch{}

  function orderTracks(){
    if(!shuffled){order=tracks;return;}
    order=tracks.filter(item=>item!==track);
    for(let i=order.length-1;i>0;i--){
      const j=Math.floor(Math.random()*(i+1));
      [order[i],order[j]]=[order[j],order[i]];
    }
    order.unshift(track);
  }
  function selectTrack(next){
    track=next;
    // The library publishes the same recordings, so /sim does not publish them again. One track is only here.
    media.src=new URL((track.file==='Pirate1_Theme1.mp3'?'./assets/audio/':'../library/audio/Music/')+track.file,import.meta.url).href;
    render?.();
  }
  orderTracks();
  selectTrack(track);

  async function applyPlayback(){
    const request=++revision;
    try{
      if(!selected||document.hidden){
        media.pause();
        await context?.suspend();
        return;
      }
      if(!context){
        const output=new AudioContext();
        const level=output.createGain();
        level.gain.value=outputVolume();
        try{output.createMediaElementSource(media).connect(level).connect(output.destination);}
        catch(error){void output.close().catch(()=>{});throw error;}
        context=output;
        gain=level;
      }
      await Promise.all([context.resume(),media.play()]);
    }catch(error){
      if(request!==revision||error.name==='AbortError')return;
      selected=false;
      media.pause();
      if(context?.state==='running')void context.suspend().catch(()=>{});
      render?.();
      if(error.name!=='NotAllowedError')console.warn('Music radio playback unavailable',error);
    }
  }
  function skip(direction){
    if(direction>0&&shuffled&&track===order.at(-1))orderTracks();
    selectTrack(order[(order.indexOf(track)+direction+order.length)%order.length]);
    if(selected)void applyPlayback();
  }
  media.addEventListener('ended',()=>skip(1));
  document.addEventListener('visibilitychange',()=>{if(selected)void applyPlayback();});

  function outputVolume(){return muted ? 0 : volume/100*(priorityAudio ? .16 : 1);}
  function applyVolume(ramp=.025){gain?.gain.setTargetAtTime(outputVolume(),context.currentTime,ramp);}
  function connectEffects(listener,signal){
    effects=listener;
    listener(muted);
    signal.addEventListener('abort',()=>{if(effects===listener)effects=undefined;},{once:true});
  }

  function mount(signal){
    const byId=id=>document.getElementById(id);
    document.body.insertAdjacentHTML('beforeend',panelMarkup);
    const panel=byId('musicRadio'),settingsButton=byId('musicRadioOpen');
    const shortcut=byId('hudMusic'),close=byId('musicRadioClose'),play=byId('music'),muteButton=byId('sound');
    const shuffle=byId('musicShuffle'),volumeSlider=byId('musicVolume');
    const title=byId('musicTrack'),credit=byId('musicCredit'),source=byId('musicSource'),volumeText=byId('musicVolumeText');
    const on=(target,type,callback)=>target?.addEventListener(type,callback,{signal});
    let opener;
    function draw(){
      panel.hidden=!open;
      settingsButton?.setAttribute('aria-expanded',String(open));
      shortcut.setAttribute('aria-expanded',String(open));
      muteButton.setAttribute('aria-pressed',String(muted));
      muteButton.title=muted?'Unmute audio':'Mute audio';
      muteButton.firstElementChild.textContent=muted?'🔇':'🔊';
      const label=track.title+' · '+(track.artist??'Kevin MacLeod');
      play.textContent=selected?'Pause music':'Play music';
      play.title=play.textContent+' · '+label;
      play.setAttribute('aria-pressed',String(selected));
      title.value=label;
      credit.hidden=!track.isrc;
      if(track.isrc)source.href='https://incompetech.com/music/royalty-free/index.html?isrc='+track.isrc;
      shuffle.checked=shuffled;
      volumeSlider.value=volume;
      volumeText.value=volume+'%';
    }
    function closePanel(){
      open=false;
      draw();
      (opener??shortcut).focus({preventScroll:true});
    }
    function openPanel(event){
      opener=event.currentTarget;
      open=true;
      draw();
      close.focus({preventScroll:true});
    }
    on(settingsButton,'click',openPanel);
    on(shortcut,'click',openPanel);
    on(close,'click',closePanel);
    on(panel,'keydown',event=>{
      if(event.key!=='Escape'||event.isComposing||event.defaultPrevented)return;
      event.preventDefault();
      event.stopPropagation();
      closePanel();
    });
    on(play,'click',()=>{
      selected=!selected;
      draw();
      void applyPlayback();
    });
    on(muteButton,'click',()=>{
      muted=!muted;
      applyVolume();
      effects?.(muted);
      draw();
      try{localStorage.setItem(muteKey,muted?'on':'off');}catch{}
    });
    on(byId('musicNext'),'click',()=>skip(1));
    on(byId('musicPrevious'),'click',()=>skip(-1));
    on(shuffle,'change',()=>{
      shuffled=shuffle.checked;
      orderTracks();
      try{localStorage.setItem(shuffleKey,shuffled?'on':'off');}catch{}
    });
    on(volumeSlider,'input',()=>{
      volume=volumeSlider.valueAsNumber;
      volumeText.value=volume+'%';
      applyVolume();
      try{localStorage.setItem(volumeKey,volumeSlider.value);}catch{}
    });
    signal?.addEventListener('abort',()=>{if(render===draw)render=undefined;},{once:true});
    render=draw;
    draw();
  }
  return {mount,connectEffects,setPriorityAudio(value){
    priorityAudio=value;
    applyVolume(value ? .035 : .22);
  },spectrum(){
    if(!context||context.state!=='running'||!selected||muted||media.paused||volume<=0)return;
    measure??=radioSpectrum(context,gain);return {...measure(),source:track.file};
  },get muted(){return muted;},
    timing(){return {state:context?.state??'inactive',audible:selected&&!muted&&!media.paused&&volume>0,
      baseMs:Number.isFinite(context?.baseLatency)?context.baseLatency*1000:undefined,
      outputMs:Number.isFinite(context?.outputLatency)?context.outputLatency*1000:undefined};}};
}
