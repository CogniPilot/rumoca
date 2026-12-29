import {radioSpectrum} from './radio-spectrum.mjs';
import {bindMusic,musicChoices,musicCredit,musicIndex} from './session-radio.mjs';
import widgets from './gui-actions.mjs';

// The cabin has its own spatial player and must start within the button gesture.
export function cabinRadioSource(localUrl){
  return localUrl??new URL('Music/spanish-ladies-radio.opus',musicIndex).href;
}

const panelMarkup=`<section id="musicRadio" aria-labelledby="musicRadioTitle" hidden>
  <div class="radio-heading"><h2 id="musicRadioTitle">Radio</h2><button id="musicRadioClose" type="button">Close</button></div>
  <label class="radio-volume"><span id="musicGenreLabel"></span><select id="musicGenre"></select></label>
  <label class="radio-volume"><span id="musicTrackLabel"></span><select id="musicTrack" aria-live="polite"></select></label>
  <output id="musicStatus" aria-live="polite"></output>
  <span id="musicCredit" hidden><a id="musicSource" target="_blank" rel="noopener"></a> · <a id="musicLicense" target="_blank" rel="noopener"></a></span>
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
  const lifetime=new AbortController();
  let volume=100,open=false,muted=false,priorityAudio=false;
  let context,gain,render,effects,measure,sourceFile,failure='';
  function read(key){
    try{return localStorage.getItem(key);}catch{return null;}
  }
  function save(key,value){
    try{localStorage.setItem(key,value);}catch{}
  }
  const preference=read(volumeKey);
  if(/^\d{1,3}$/.test(preference)&&Number(preference)<=100)volume=Number(preference);
  muted=read(muteKey)==='on';

  function outputVolume(){return muted ? 0 : radio.player.gain(volume,priorityAudio);}
  function play(){
    if(!context){
      const output=new AudioContext();
      const level=output.createGain();
      level.gain.value=outputVolume();
      try{output.createMediaElementSource(media).connect(level).connect(output.destination);}
      catch(error){void output.close().catch(()=>{});throw error;}
      context=output;
      gain=level;
    }
    return Promise.all([context.resume(),media.play()]);
  }

  const radio=bindMusic({media,signal:lifetime.signal,play,
    suspend(){if(context?.state==='running')void context.suspend().catch(()=>{});},
    restore(player){
      player.restore(read('ocean_web.musicGenre'),read('ocean_web.musicTrack'),read(shuffleKey)==='on');
    },
    render(player){
      failure='';
      sourceFile=player.current.file;
      save('ocean_web.musicGenre',player.genre);
      save('ocean_web.musicTrack',sourceFile);
      save(shuffleKey,player.shuffled?'on':'off');
      render?.();
    },
    failed(error,playback){
      failure=playback?'Playback failed. Select a track and press Play to retry.':'Radio library unavailable.';
      if(error.name!=='NotAllowedError')console.warn('Music radio',error);
      render?.();
    },
  });
  window.addEventListener('pagehide',event=>{
    if(!event.persisted){
      lifetime.abort();
      if(context)void context.close().catch(()=>{});
    }
  },{signal:lifetime.signal});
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
    const genre=byId('musicGenre'),track=byId('musicTrack'),volumeText=byId('musicVolumeText');
    const credit=byId('musicCredit'),source=byId('musicSource'),license=byId('musicLicense');
    const status=byId('musicStatus'),next=byId('musicNext'),previous=byId('musicPrevious');
    byId('musicGenreLabel').textContent=widgets.radioGenre.label;
    byId('musicTrackLabel').textContent=widgets.radioTrack.label;
    const on=(target,type,callback)=>target?.addEventListener(type,callback,{signal});
    let opener;
    function draw(){
      panel.hidden=!open;
      settingsButton?.setAttribute('aria-expanded',String(open));
      shortcut.setAttribute('aria-expanded',String(open));
      muteButton.setAttribute('aria-pressed',String(muted));
      muteButton.title=muted?'Unmute audio':'Mute audio';
      muteButton.firstElementChild.textContent=muted?'🔇':'🔊';
      const player=radio.player;
      for(const control of [play,genre,track,shuffle,next,previous])control.disabled=!player;
      status.value=failure;
      status.hidden=!failure;
      credit.hidden=!player;
      if(player){
        musicChoices(player,genre,track);
        const t=player.current;
        play.textContent=player.playing?widgets.radioPlay.activeLabel:widgets.radioPlay.label;
        play.title=play.textContent+' · '+t.title+' · '+t.artist;
        play.setAttribute('aria-pressed',String(player.playing));
        musicCredit(t,source,license);
        shuffle.checked=player.shuffled;
      }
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
    on(play,'click',()=>radio.action('radioPlay'));
    on(genre,'change',()=>radio.action('radioGenre',genre.value));
    on(track,'change',()=>radio.action('radioTrack',track.value));
    on(muteButton,'click',()=>{
      muted=!muted;
      applyVolume();
      effects?.(muted);
      draw();
      save(muteKey,muted?'on':'off');
    });
    on(next,'click',()=>radio.action('nextTrack'));
    on(previous,'click',()=>radio.action('previousTrack'));
    on(shuffle,'change',()=>radio.action('shuffle'));
    on(volumeSlider,'input',()=>{
      volume=volumeSlider.valueAsNumber;
      volumeText.value=volume+'%';
      applyVolume();
      save(volumeKey,volumeSlider.value);
    });
    signal?.addEventListener('abort',()=>{panel.remove();if(render===draw)render=undefined;},{once:true});
    render=draw;
    draw();
  }
  return {mount,connectEffects,setPriorityAudio(value){
    priorityAudio=value;
    applyVolume(value ? .035 : .22);
  },spectrum(){
    if(!context||context.state!=='running'||!radio.player?.playing||muted||media.paused||volume<=0)return;
    measure??=radioSpectrum(context,gain);return {...measure(),source:sourceFile};
  },get muted(){return muted;},
    timing(){return {state:context?.state??'inactive',audible:!!radio.player?.playing&&!muted&&!media.paused&&volume>0,
      baseMs:Number.isFinite(context?.baseLatency)?context.baseLatency*1000:undefined,
      outputMs:Number.isFinite(context?.outputLatency)?context.outputLatency*1000:undefined};}};
}
