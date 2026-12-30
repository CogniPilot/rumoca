import {momentumVisual} from './momentum-visual.mjs';

export const cells=(name,length)=>Array.from({length},(_,i)=>name+'['+(i+1)+']');
export const angleNames=Array.from({length:14},(_,i)=>[1,2].map(j=>'jointAngles['+(i+1)+','+j+']')).flat();

export async function actorInstance(sim,loader,options){
  const names=[...cells('look',12),'stature','garmentEase',...cells('proportions',4),...cells('shapeWeights',117)];
  const frame=sim.read_values(JSON.stringify(names));
  const look=frame.slice(0,12),height=frame[12];
  const asset=await loader.loadAsync(new URL('Momentum/Person.glb', import.meta.url).href);
  return momentumVisual(asset,{look,height,ease:frame[13],proportions:frame.slice(14,18),weights:frame.slice(18)},options);
}
