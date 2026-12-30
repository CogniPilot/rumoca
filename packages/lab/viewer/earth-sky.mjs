import widgets,{CloudTravel,Season,SurfaceStore,conditions,graphicsProfile} from './gui-actions.mjs';
import {cloudQuality,cloudVolume,cloudLayer} from './earth-clouds.mjs';
import {illumination,loadWeatherModel,skyChoice} from './weather-model.mjs';
import {mountAstronomy} from './earth-astronomy.mjs';
import {sceneKit as T,useThree} from './frames.mjs';
import {reflectionKey,sunShadow} from './generated/scene-projections.mjs';

import {siteAt,windSettings} from './weather-timeline.mjs';
import {mountWeatherSettings} from './weather-settings.mjs';
import {loadStartupWeather} from './weather-provider.mjs';

const loadThreePasses=()=>Promise.all([
  import('./earth-dome.mjs'),import('./earth-flare.mjs'),import('./opaque-depth.mjs'),
  import('./worlds/city/daylight.mjs'),
]);
const passes=useThree ? await loadThreePasses() : null;

function skyInputs(uniforms,{signal,redraw}) {
  const astronomy=mountAstronomy(null,uniforms);
  uniforms.vaporField={value:{image:cloudVolume()}};
  signal.addEventListener('abort',astronomy.dispose,{once:true});
  return (camera,frame)=>astronomy.update(frame.observer,frame.simulationTime,camera.position.y,redraw);
}

function threeSky(T,[dome,lens,depth,lights],scene,renderer,uniforms,{signal,reflect,redraw,survey}) {
  const daylight=survey && lights.mountDaylight(scene,renderer);
  if(daylight)signal.addEventListener('abort',daylight.dispose,{once:true});
  const fog=new T.Fog(0xc1cfdc,1200,12500);
  uniforms.mist={value:fog.color};
  const banks=cloudLayer(scene,renderer,uniforms,signal,T,depth);
  const sky=dome.skyDome(T,scene,uniforms,signal,reflect);
  const flare=lens.solarLens(T,scene,signal);
  return (camera,frame)=>{
    const {observer,sun,visibility:range,weather,simulationTime:time,quality}=frame;
    if(!observer)return;
    if(daylight){
      const {x,y,z}=survey.focus;
      const {terrainTop,sceneryRevision}=frame;
      daylight.setLighting(frame.light,frame.shadows,Number.isFinite(terrainTop) && {
        eye:camera.position.y,subject:y,terrainTop,sceneryRevision,time
      });
      daylight.follow(x,y,z);
    }
    const {low,middle,high}=weather, storm=observer.stormStrength;
    scene.fog=fog;
    fog.color.setRGB(.55,.67,.8).multiplyScalar(frame.skyStyle.fogGain);
    fog.near=frame.skyStyle.fogNear;
    fog.far=frame.skyStyle.fogFar;
    sky.dome.position.copy(camera.position);
    sky.astronomy.update(observer,time,camera.position.y,redraw);
    camera.updateWorldMatrix(true,false);
    banks(camera,quality,storm,weather,frame.shelters);
    if(sky.water){
      const key=reflectionKey(sun.x,sun.y,sun.z,low,middle,high,storm,range);
      sky.water.update(renderer,time,Object.values(key).join(':'),camera);
    }
    flare(renderer,camera,sun);
  };
}

export function mountEarthSky(scene, renderer, daylight, select, signal, quality, shadow, site={}, redraw, reflect=true, survey) {
  const uniforms = {
    sunDir: {value: new T.Vector3()},
    moonDir: {value: new T.Vector3()},
    cloudTravel: {value: new T.Vector2()},
    depositState: {value: new T.Vector4()},
    seasonState: {value: new T.Vector4()},
    lightning: {value: new T.Vector2()},
    tm: {value: 0},
    storm: {value: 0},
    mist: {value:scene.fog?.color},
    cloudLimits:{value:new T.Vector2(site.cloudBase??1050,site.cloudTop??2300)},
    layers:{value:new T.Vector3()},
    lunarGain:{value:0}, opticalRange:{value:24000},
  };
  const options={signal,reflect,redraw,survey};
  const paint=passes ? threeSky(T,passes,scene,renderer,uniforms,options) : skyInputs(uniforms,options);
  const frame={sun:uniforms.sunDir.value,sunLight:scene.children.find(light=>light.isDirectionalLight),
    yUp:true,earth:true,site,shadows:survey?.shadows,astronomy:uniforms,
    clouds:{limits:uniforms.cloudLimits.value,volume:uniforms.vaporField.value,travel:uniforms.cloudTravel.value}};
  // A renderer selected mid-flight shares the clock, observer and moving field.
  // GPU textures and depth targets belong to the newly projected scene.
  if(!passes)frame.mountThree=async (api,target,gl,lifetime=signal)=>{
    const modules=await loadThreePasses();
    lifetime.throwIfAborted();
    const projected={...uniforms};
    const draw=threeSky(api,modules,target,gl,projected,{...options,signal:lifetime});
    return camera=>{
      draw(camera,frame);
      return projected.skyMap?.value;
    };
  };
  scene.userData.cloudLight={sun:frame.sun,moon:uniforms.moonDir.value,clouds:frame.clouds};
  signal.addEventListener('abort',()=>{delete scene.userData.cloudLight;},{once:true});
  let last, drySeconds=0;
  const draw=(camera, time, weather, height, paused) => {
    const {values,derived}=weather;
    if (!derived) return;
    const storm=derived.stormStrength;
    const range=derived.opticalRange;
    frame.weather=values;
    frame.utc=weather.utc;
    frame.observer=derived;
    frame.visibility=range;
    uniforms.opticalRange.value=range;
    frame.clouds.cover=values.low;
    frame.clouds.strength=storm;
    uniforms.layers.value.set(values.low,values.middle,values.high);
    const light=illumination(select.value,time,derived);
    frame.light=light;
    frame.skyStyle=light.style;
    uniforms.sunDir.value.set(...light.sun).normalize();
    uniforms.moonDir.value.fromArray(light.moon).multiplyScalar(light.moon[3]);
    uniforms.tm.value = time;
    const travel=uniforms.cloudTravel.value;
    const motion=CloudTravel({seconds:time,previous:last??time,priorEast:travel.x,priorNorth:travel.y,
      east:values.east,north:values.north,storm});
    const deposit=uniforms.depositState.value;
    const colors=Season({utc:weather.utc,latitude:site?.latitude??0,choice:select.season??0,
      kelvin:values.kelvin,altitudeDatum:site?.altitudeDatum??0,
      winterSnowline:site?.winterSnowline??0});
    uniforms.seasonState.value.set(colors.spring,colors.autumn,colors.winter,colors.snowline);
    const film=SurfaceStore({seconds:time,previous:last??-1,rain:values.rain??0,snow:values.snow??0,
      priorWater:deposit.x,priorSnow:deposit.y,priorDry:drySeconds});
    deposit.set(film.water,film.pack,film.impact,time);
    drySeconds=film.drySeconds;
    last=time;
    travel.set(motion.driftEast,motion.driftNorth);
    uniforms.lightning.value.set(motion.strikeBearing,motion.flash);
    daylight?.setLighting(light);
    frame.clouds.storm=Boolean(motion.stormy);
    frame.clouds.detail=cloudQuality(quality.value);
    frame.quality=quality.value;
    if(survey){
      const span=survey.shadows.span;
      const size=graphicsProfile(quality.value).shadow;
      frame.shadows={span,size,fit:sunShadow(span,size,uniforms.sunDir.value.z)};
    }
    frame.simulationTime=frame.waveTime=time;
    frame.moonlight=light.moonlight;
    frame.eyeHeight=camera.position.y;
    paint(camera,frame);
    shadow?.draw(uniforms.sunDir.value,height);
  };
  draw.frame=frame;
  draw.sun=uniforms.sunDir.value;
  return draw;
}

export async function catalogSky({scene,renderer,geographic,signal,redraw,value,clock,surface,shadows,focus}) {
  let weather;
  const {values:clearWeather}=siteAt(0,0,{east:geographic.east,north:geographic.north,
    low:geographic.cover,visibility:geographic.visibility,altitudeDatum:geographic.altitudeDatum});
  const address=new URL(location.href);
  const [model,pinned]=await Promise.all([loadWeatherModel(signal,redraw),loadStartupWeather(address,signal)]);
  const select = {
    get value(){return value('sky');},
    get season(){return widgets.season.choices.findIndex(item=>item.value===value('season'));},
  };
  const drawSky=mountEarthSky(scene,renderer,undefined,select,signal,
    {get value(){return value('quality');}},undefined,geographic,redraw,surface?.needsSkyMap,
    shadows && {shadows,focus});
  function mount(root,parent) {
    const controls=document.createElement('div');
    controls.className='weather-controls';
    root.append(controls);
    weather=mountWeatherSettings(root,{
      origin:geographic,signal,clock,model,
      overrides:values=>({...windSettings(values,value('wind'),value('windFrom')),...conditions[value('conditions')]}),
      preset:()=>clearWeather,
      redraw,night:()=>skyChoice(select.value).stars,
      onClock:()=>{
        const menu=parent.querySelector('select[data-action="sky"]');
        if (menu) {
          menu.value='clock';
          menu.dispatchEvent(new Event('change',{bubbles:true}));
        }
        redraw();
      },
    });
    if (pinned) weather.loadPinned(pinned);
    else if (address.searchParams.get('weather')==='live') weather.setMode('live');
    controls.addEventListener('change',redraw,{signal});
    controls.addEventListener('click',redraw,{signal});
  }
  return {
    frame:drawSky.frame,
    inspectWaves:model.inspectWaves,
    mount,
    draw(camera,time,paused) {
      const eye=[camera.position.x,-camera.position.z];
      const sample=weather?.applyAt(time,undefined,eye) ??
        {values:clearWeather, utc:time, derived:model(clearWeather,time,geographic,false,eye)};
      drawSky(camera,time,sample,camera.position.y,paused);
      surface.setWeather(drawSky.frame);
    }
  };
}
