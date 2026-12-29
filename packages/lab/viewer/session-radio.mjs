import {labRuntime} from './modelica-gltf.mjs';
import {radioGenres} from './gui-charts.mjs';
import widgets from './gui-actions.mjs';
import {preferenceStore} from './session-controls.mjs';

export const musicIndex = new URL('../library/audio/index.json', import.meta.url);

function radioWidget({actions,panel,signal,prefs,main,canvas},mix) {
  const trigger=actions.get('radio');
  const make=(type,text='')=>Object.assign(document.createElement(type),{textContent:text});
  const header=make('header'), body=make('div'), transport=make('div');
  const title=make('strong'), credit=make('div'), artist=make('a'), license=make('a');
  const fold=make('button'), close=make('button',widgets.close.label);
  const heading=make('h2',widgets.radio.label);
  for(const link of [license,artist]){
    link.target='_blank';
    link.rel='noopener';
  }
  credit.append(artist,' · ',license);
  credit.className='radio-credit';
  header.append(heading,fold,close);
  panel.className='hud-panel session-radio';
  panel.hidden=true;
  body.id='session-radio-controls';
  fold.setAttribute('aria-controls',body.id);
  const slider=make('input'), level=make('output'), volume=actions.get('musicVolume');
  slider.type='range';
  slider.min='0';
  slider.max=String(widgets.musicVolume.sliderMaximum);
  slider.dataset.action='musicVolume';
  slider.addEventListener('input',()=>{
    prefs.select('musicVolume',slider.value);
    mix();
  },{signal});
  volume.querySelector('select').replaceWith(slider,level);
  transport.className='radio-transport';
  transport.append(...['previousTrack','radioPlay','nextTrack','shuffle'].map(k=>actions.get(k)));
  body.append(actions.get('radioGenre'),actions.get('radioTrack'),transport,volume);
  const byline=make('div');
  byline.className='radio-byline';
  byline.append(title,credit);
  panel.replaceChildren(header,byline,body);
  main.append(panel);
  function visible(show){
    trigger.setAttribute('aria-expanded',String(show));
    panel.hidden=!show;
    if(!show) canvas.focus({preventScroll:true});
  }
  function expand(open){
    body.hidden=!open;
    panel.classList.toggle('folded',!open);
    heading.hidden=!open;
    close.textContent=open?widgets.close.label:'×';
    close.setAttribute('aria-label',widgets.close.label+' '+widgets.radio.label);
    close.title=widgets.close.label;
    fold.title=open?widgets.minimize.label:widgets.minimize.activeLabel;
    fold.setAttribute('aria-label',fold.title+' '+widgets.radio.label);
    fold.setAttribute('aria-expanded',String(open));
    fold.textContent=open?widgets.minimize.label:'⌃';
  }
  fold.addEventListener('click',()=>expand(body.hidden),{signal});
  close.addEventListener('click',()=>visible(false),{signal});
  signal.addEventListener('abort',()=>panel.remove(),{once:true});
  expand(true);
  visible(false);
  return {
    toggle(){visible(panel.hidden);},
    open(){expand(true);visible(true);},
    volume(amount){
      slider.value=amount;
      level.value=amount+'%';
    },
    describe(t,on){
      panel.setAttribute('aria-label',widgets.radio.label+(on?' · Playing':' · Paused'));
      title.textContent=t.title;
      musicCredit(t,artist,license);
    }
  };
}

const licenses={
  'CC-BY-4.0':'https://creativecommons.org/licenses/by/4.0/',
  'Apache-2.0':'https://www.apache.org/licenses/LICENSE-2.0'
};

export function musicCredit(track,artist,license) {
  artist.textContent=track.artist;
  artist.title=track.changes;
  if(track.source.startsWith('https://'))artist.href=track.source;
  else artist.removeAttribute('href');
  license.textContent=track.license;
  const url=licenses[track.license];
  if(url)license.href=url;
  else license.removeAttribute('href');
}

export function musicChoices(player,genre,track) {
  if(!genre.options.length){
    genre.replaceChildren(new Option('All genres',''),...player.genres.map(g=>new Option(g,g)));
  }
  genre.value=player.genre;
  track.replaceChildren(...player.list.map(t=>new Option(t.title,t.file)));
  track.value=player.current.file;
}

// Both page layouts share the same device adapter. Rust owns the library,
// choices, transport, seek revisions and gain. The browser owns the clock.
export function bindMusic({media,signal,model='',restore,render,ready,failed,play,suspend}) {
  let player, revision, request=0, changedAt=0, paused=false;
  media.preload='none';
  function stop(){
    media.pause();
    suspend?.();
  }
  async function sync(){
    const nonce=++request;
    if(!player?.playing||paused||document.hidden||signal.aborted){
      stop();
      return;
    }
    try{
      await (play ? play() : media.play());
    }catch(error){
      if(nonce!==request||signal.aborted)return;
      player.fail();
      stop();
      render(player);
      failed(error,true);
    }
  }
  function update(key){
    if(revision!==player.revision){
      revision=player.revision;
      const url=new URL(player.current.file,musicIndex).href;
      if(media.src!==url)media.src=url;
      else if(media.currentTime)media.currentTime=0;
    }
    if(key)changedAt=performance.now();
    render(player);
    void sync();
    return true;
  }
  function action(id,value){
    if(!player?.action(id,value))return false;
    return update(id==='previousTrack'||id==='nextTrack'||id==='radioPlay');
  }
  media.addEventListener('ended',()=>action('nextTrack'),{signal});
  document.addEventListener('visibilitychange',sync,{signal});
  signal.addEventListener('abort',()=>{
    request++;
    stop();
    media.removeAttribute('src');
    media.load();
    player?.free();
    player=undefined;
  },{once:true});
  async function load(){
    const [api,response]=await Promise.all([labRuntime(),fetch(musicIndex,{signal})]);
    if(!response.ok)throw Error('Music library HTTP '+response.status);
    const index=await response.text();
    if(signal.aborted)return;
    const seed=crypto.getRandomValues(new Uint32Array(1))[0];
    player=new api.MusicTransport(index,model,seed);
    restore(player);
    update(false);
    ready?.();
  }
  load().catch(error=>{if(!signal.aborted)failed(error,false);});
  return {
    get player(){return player;},
    action,
    transport(button){if(player?.transport(button))update(true);},
    defaults(){if(player){player.reset();update(true);}},
    pause(on){paused=on;void sync();},
    motion(){
      const running=!!player?.playing&&!media.paused&&!media.ended&&!media.error;
      return [media.currentTime,media.duration,Number(running),player?.button??0,(performance.now()-changedAt)/1000];
    },
  };
}

export function sessionRadio(options) {
  const {actions,panel,signal,set,prefs,storage,ready,world}=options;
  const widget=radioWidget(options,mix);
  const model=world.environment??world.model??'';
  const station=preferenceStore(storage,'rumoca.sim.radio'+(radioGenres[model]?'.'+model:''));
  const saved=preferenceStore(storage,'rumoca.sim.radio');
  const genre=actions.get('radioGenre').querySelector('select');
  const track=actions.get('radioTrack').querySelector('select');
  const status=document.createElement('output');
  status.setAttribute('aria-live','polite');
  panel.append(status);
  const media=new Audio();
  let ducked=false;
  function mix(){
    const volume=prefs.value('musicVolume');
    widget.volume(volume);
    if(radio.player)media.volume=radio.player.gain(Number(volume),ducked);
  }
  const radio=bindMusic({media,signal,model,ready,
    restore(player){player.restore(station.get('genre'),station.get('track'),saved.flag('shuffle',false));},
    render(player){
      status.textContent='';
      station.set('genre',player.genre);
      station.set('track',player.current.file);
      saved.set('shuffle',player.shuffled);
      musicChoices(player,genre,track);
      widget.describe(player.current,player.playing);
      set('shuffle',player.shuffled);
      set('radioPlay',player.playing);
      mix();
      options.redraw?.();
    },
    failed(error,playback){
      status.textContent=playback?'Playback failed. Select a track and press Play to retry.':'Radio library unavailable.';
      console.warn('Radio',error);
    },
  });
  return {
    action:radio.action, mix, toggle:widget.toggle, motion:radio.motion,
    defaults:radio.defaults, pause:radio.pause,
    transport(button){
      if(!button||!radio.player){options.closeDrawer?.();widget.open();}
      else radio.transport(button);
    },
    setPriorityAudio(on){ducked=on;mix();},
  };
}
