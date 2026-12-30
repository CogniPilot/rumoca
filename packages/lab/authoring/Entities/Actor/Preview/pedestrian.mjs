import {portraitViewer} from './actor-portrait.mjs';
// A presentation host for the City walking example. Collision, gait and world poses come from its FMU.
import * as T from './vendor/three.module.mjs';
import {GLTFLoader} from './vendor/gltf-loader.mjs';
import {loadFmuIndex} from './fmu-session.mjs';
import {cityPopulation} from './population.mjs';
import {actorControls} from './actor-controls.mjs';
import {spawnEditor} from './spawn-person.mjs';
import {cityInteriors} from './city-interiors.mjs';
import {cityTreeWind} from './city-tree-wind.mjs';
import {citySky} from './city-sky.mjs';
import {setStreetlights} from './street-lighting.mjs';

const help = document.getElementById('help');

async function start() {
  const base = new URL('pedestrian/',location.href);
  const manifest = await (await fetch(new URL('manifest.json',base))).json();
  const index = await loadFmuIndex(new URL(manifest.index,base),manifest.sha256);
  const loader = new GLTFLoader();
  const city = await loader.loadAsync('City.glb');
  cityInteriors(city.scene);
  setStreetlights(city.scene, false);
  const windTrees=cityTreeWind(city.scene);
  const scene = new T.Scene();
  scene.background = new T.Color(0xb4cfdf);
  scene.fog = new T.FogExp2(0xb4cfdf,.009);
  scene.add(citySky());
  scene.add(city.scene,new T.HemisphereLight(0xfffff1,0x88796b,2.2));
  city.scene.traverse(obj => { if (obj.isMesh) obj.receiveShadow=true; });
  const sun = new T.DirectionalLight(0xffefce,2.5);
  sun.castShadow=true;
  sun.shadow.mapSize.set(2048,2048);
  Object.assign(sun.shadow.camera,{left:-22,right:22,top:22,bottom:-22,far:68});
  sun.shadow.camera.updateProjectionMatrix();
  sun.shadow.bias=-.0003;
  scene.add(sun,sun.target);
  const renderer = new T.WebGLRenderer({antialias:true});
  renderer.setPixelRatio(Math.min(devicePixelRatio,2));
  renderer.shadowMap.enabled=true;
  renderer.shadowMap.type=T.PCFSoftShadowMap;
  document.body.append(renderer.domElement);
  const camera=new T.PerspectiveCamera(43,1,.05,250);
  const resize=()=>{
    renderer.setSize(innerWidth,innerHeight);
    camera.aspect=innerWidth/innerHeight;
    camera.updateProjectionMatrix();
  };
  resize();
  window.addEventListener('resize',resize);
  const population = cityPopulation(index,base,loader,scene,document.querySelector('#people'));
  const cameraButton = document.querySelector('#camera');
  const controls = actorControls(renderer.domElement,cameraButton);
  const firstBody = new URL(location.href).searchParams.get('character') === 'female' ? 2 : 1;
  await population.spawn({body:firstBody,seed:1,outfit:1,hair:1});
  await spawnEditor(config=>{controls.clear();return population.spawn(config);},portraitViewer(index,base,loader,document.querySelector('#portrait')));
  document.querySelector('#new-person').disabled=false;
  cameraButton.disabled=false;
  if(new URL(location.href).searchParams.get('create')==='1')document.querySelector('#new-person').click();
  controls.place(camera,population.root);
  await renderer.compileAsync(scene,camera);
  let last=performance.now(),carry=0;
  help.textContent='W/S walk · A/D turn · Q/E strafe · Drag to look · V camera';
  renderer.setAnimationLoop(now=>{
    const seconds = Math.min(.08,Math.max(0,(now-last)/1000));
    carry += seconds;
    last=now;
    const editing = document.querySelector('dialog').open;
    if (editing) controls.clear();
    windTrees(now/1000);
    while(carry>=.02){population.step(controls.move(.02));carry-=.02;}
    population.update(seconds);
    const root=population.root;
    controls.place(camera,root);
    sun.target.position.copy(root.position);
    sun.position.copy(root.position).add(sunOffset);
    renderer.render(scene,camera);
  });
  window.addEventListener('pagehide',()=>{renderer.setAnimationLoop(null);population.free();},{once:true});
}
const sunOffset = new T.Vector3(10,20,9);
start().catch(error=>{help.textContent=error.message;console.error(error);});
