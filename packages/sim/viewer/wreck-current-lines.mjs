import {fieldBytes,readTraces,createTracers} from './wreck-volume-traces.mjs';
import {sternRoute,satilRoute} from './wreck-cabin-route.mjs';
import {wreckStreamlineLayer} from './render-layers.mjs';
import {loadHarborCurrent} from './harbor-current.mjs';

export async function currentLines(T,scene,signal){
  const harbor=await loadHarborCurrent(),layer=new T.Group();
  const palette=[0x56a6f0,0x51e0ba,0xf8d86a,0xff784f].map(c=>new T.Color(c));
  let disposed=false;
  function dispose(){
    disposed=true;
    scene.remove(layer);
    layer.traverse(obj=>{obj.geometry?.dispose();obj.material?.map?.dispose();obj.material?.dispose();});
  }
  try{
    if(!harbor.wreckSites?.length)throw Error('No recorded streamlines for the active harbor current');
    await Promise.all(harbor.wreckSites.map(async site=>{
      const descriptor=await fetch(new URL('./assets/wreck-flow/mesh-inspection/'+site+'-game.json',import.meta.url),{signal});
      if(!descriptor.ok)throw Error('Missing recorded flow for '+site);
      const meta=await descriptor.json();
      if(meta.harborField!==harbor.key)throw Error('Wreck recording differs from the active current');
      const [traces,bytes]=await Promise.all([fieldBytes(site+'-streamlines.bin.gz'),fieldBytes(meta.velocityFile)]);
      if(signal.aborted||disposed)return;
      const velocity=new Int16Array(bytes),group=new T.Group();
      group.position.fromArray(meta.origin);
      layer.add(group);
      const paths=readTraces(traces,velocity,site==='yatush'?sternRoute:satilRoute,9);
      createTracers(group).setPaths(paths,{planes:[],near:false,budget:220,showLines:true,showParticles:false,
        paint(cell,color){
          const i=cell*6+3,mix=Math.min(3,3*Math.hypot(velocity[i],velocity[i+1],velocity[i+2])/500),k=Math.min(2,Math.floor(mix));
          color.copy(palette[k]).lerp(palette[k+1],mix-k);
        }});
    }));
    if(signal.aborted){dispose();return layer;}
    layer.traverse(object=>object.layers.set(wreckStreamlineLayer));scene.add(layer);
    signal.addEventListener('abort',dispose,{once:true});
    return layer;
  }catch(error){dispose();throw error;}
}
