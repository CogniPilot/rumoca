import {oceanLighting} from '../../ocean-lighting.mjs';
import {oceanSurface} from '../../ocean-surface.mjs';
import * as T from '../../vendor/three.module.mjs';

import {cloudLayer} from './airfield-clouds.mjs';
import {airfieldGround} from './airfield-ground.mjs';

export function mountAirfieldSky(scene, renderer, daylight, select, signal, quality, shadow) {
  scene.fog = new T.Fog(0xc1cfdc,1200,12500);
  const uniforms = {
    sunDir: {value: new T.Vector3()},
    moonDir: {value: new T.Vector3()},
    cloudTravel: {value: new T.Vector2()},
    lightning: {value: new T.Vector2()},
    tm: {value: 0},
    storm: {value: 0},
    mist: {value:scene.fog.color},
  };
  const clouds = `uniform float oceanDetail;
    vec4 fairWeather(vec3 d,vec3 sky,vec3 light,float day){
      vec2 p=d.xy/(max(0.,d.z)+.11)-cloudTravel*.00024;
      float veil=cloud(vec2(p.x+.33*p.y,p.y*5.));
      return vec4(mix(sky,light,.24*smoothstep(.45,.83,veil)*smoothstep(.04,.38,d.z)),1.);
    }`;
  const {cloudField, createOceanSky} = oceanSurface;
  const sky = createOceanSky(T, scene, uniforms, {clouds, cloudField, yUp: true, radius: 16000});
  sky.dome.layers.enable(9);
  sky.resize(1024,384);
  uniforms.oceanDetail.value = 2;
  signal.addEventListener('abort', sky.dispose, {once: true});
  const banks=cloudLayer(scene,renderer,uniforms,signal);
  const frame={sun:uniforms.sunDir.value,sunLight:scene.children.find(light=>light.isDirectionalLight),
    yUp:true,clouds:{volume:uniforms.vaporField.value,travel:uniforms.cloudTravel.value}};
  const draw=(camera, time, weather, height, paused) => {
    const rain = weather.values.rain;
    const storm = Math.min(1, rain / 18);
    const light = oceanLighting(select.value, time, storm > 0.3, weather.derived?.sun);
    sky.dome.position.copy(camera.position);
    uniforms.sunDir.value.set(...light.sun).normalize();
    uniforms.moonDir.value.copy(uniforms.sunDir.value).multiplyScalar(-light.moonlight);
    uniforms.tm.value = time;
    scene.fog.color.setRGB(.55,.67,.8).multiplyScalar(.012+T.MathUtils.smoothstep(light.altitudeSine,-.12,.18));
    scene.fog.far=12500-storm*7100;
    uniforms.cloudTravel.value.set(2.5 * time, 0.6 * time);
    const key=select.value + ':' + storm + ':' + light.sun.map(value => value.toFixed(3)).join(',');
    sky.updateSky(renderer,time,key);
    banks(camera,time,key,quality.value,storm,paused);
    daylight.setLighting(light);
    frame.clouds.storm=storm>.3;
    frame.clouds.detail=uniforms.detail.value;
    frame.quality=quality.value;
    frame.simulationTime=frame.waveTime=time;
    frame.moonlight=light.moonlight;
    frame.eyeHeight=camera.position.y;
    shadow?.draw(uniforms.sunDir.value,height);
  };
  draw.frame=frame;
  draw.sun=uniforms.sunDir.value;
  draw.applyTile=airfieldGround(scene,uniforms,signal,shadow);
  return draw;
}
