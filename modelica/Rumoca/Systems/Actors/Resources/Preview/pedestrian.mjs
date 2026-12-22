// A presentation host for the City walking example. Collision, gait and world poses come from its FMU.
import * as T from './vendor/three.module.mjs';
import {GLTFLoader} from './vendor/gltf-loader.mjs';
import {openFmuSession,loadFmuIndex} from './fmu-session.mjs';
import {renderedLayout,entityPose} from './rendered.mjs';
import {animationFields,createActorVisual} from './actor-visual.mjs';

const help = document.getElementById('help');
function walkingKeys() {
  const pressed = new Set();
  const keys = ['w','a','s','d','arrowup','arrowdown','arrowleft','arrowright'];
  window.addEventListener('keydown', e => {
    const key = e.key.toLowerCase();
    if (keys.includes(key)) { pressed.add(key); e.preventDefault(); }
  });
  window.addEventListener('keyup', e => pressed.delete(e.key.toLowerCase()));
  window.addEventListener('blur', () => pressed.clear());
  const down = (a,b) => Number(pressed.has(a) || pressed.has(b));
  return () => {
    const x = down('d','arrowright') - down('a','arrowleft');
    const y = down('w','arrowup') - down('s','arrowdown');
    const scale = 1.6 / Math.max(1,Math.hypot(x,y));
    return JSON.stringify([['velocityENU[1]',x*scale],['velocityENU[2]',y*scale]]);
  };
}

async function start() {
  const base = new URL('pedestrian/',location.href);
  const manifest = await (await fetch(new URL('manifest.json',base))).json();
  const index = await loadFmuIndex(new URL(manifest.index,base),manifest.sha256);
  const loader = new GLTFLoader();
  const variant = new URL(location.href).searchParams.get('character') === 'female' ? 'Female' : 'Male';
  const [person,city,sim] = await Promise.all([loader.loadAsync('Person'+variant+'.glb'),
    loader.loadAsync('City.glb'),openFmuSession({index,base})]);
  const scene = new T.Scene();
  scene.background = new T.Color(0xb4cfdf);
  scene.fog = new T.FogExp2(0xb4cfdf,.009);
  scene.add(city.scene,new T.HemisphereLight(0xfffff1,0x88796b,2.2));
  city.scene.traverse(obj => { if (obj.isMesh) obj.receiveShadow=true; });
  const sun = new T.DirectionalLight(0xffefce,2.5);
  sun.castShadow=true;
  sun.shadow.mapSize.set(1024,1024);
  Object.assign(sun.shadow.camera,{left:-5,right:5,top:5,bottom:-5});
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
  const layout=renderedLayout(index.variables);
  const actor = createActorVisual(person);
  scene.add(actor.root);
  const read = sim.bind_outputs(JSON.stringify([...layout.names, ...animationFields.map(key => 'animation.'+key)]));
  const initial = sim.read_bound(read);
  const pose = entityPose(layout,initial,0);
  actor.update(pose,initial.slice(layout.names.length),0);
  camera.position.set(pose.r[0],pose.r[2]+3.15,4.7-pose.r[1]);
  camera.lookAt(pose.r[0],pose.r[2]+.95,-pose.r[1]);
  await renderer.compileAsync(scene,camera);
  const command=walkingKeys();
  let last=performance.now(),carry=0,held='';
  help.textContent='Walk with WASD or the arrow keys';
  renderer.setAnimationLoop(now=>{
    const input=command();
    if(input!==held){sim.set_inputs(input);held=input;}
    const seconds = Math.min(.08,Math.max(0,(now-last)/1000));
    carry += seconds;
    last=now;
    while(carry>=.02){sim.step(.02);carry-=.02;}
    const values=sim.read_bound(read);
    const pose = entityPose(layout,values,0);
    actor.update(pose, values.slice(layout.names.length), seconds);
    const [east,north,up] = pose.r;
    camera.position.set(east,up+3.15,4.7-north);
    camera.lookAt(east,up+.95,-north);
    sun.target.position.set(east,up,-north);
    sun.position.set(east+10,up+20,9-north);
    renderer.render(scene,camera);
  });
  window.addEventListener('pagehide',()=>{renderer.setAnimationLoop(null);sim.free();},{once:true});
}
start().catch(error=>{help.textContent=error.message;console.error(error);});
