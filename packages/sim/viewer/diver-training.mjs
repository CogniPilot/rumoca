// Adapt the diver's full skeletal frames to the common model training view.
import {trainingPlaybackView} from './training-replay.mjs';

export const diverTask={id:'diver',label:'Scuba diver',plant:'ScubaDiverOpenWater',policyShape:[8,15],
  async pretrained(){
    const response=await fetch(new URL('./assets/diver-policy/swim-pretrained.json',import.meta.url));
    if(!response.ok)throw Error('Cannot load the initial diver policy.');
    return (await response.json()).weights;
  },
  async createRollout(options){
    const {createDiverRollout}=await import('./diver-training-rollout.mjs');
    return createDiverRollout(options);
  },
  summary:'Train the swimmer to follow translation and attitude commands while maintaining trim.'};

export async function diverTrainingView(canvas,signal,onStatus){
  const {trainingView,diverOverviewLanes}=await import('./diver-training-view.mjs');
  if(signal.aborted)return;
  const view=await trainingView(globalThis.THREE,canvas,signal,onStatus);
  if(!view||signal.aborted)return;
  const playback=document.getElementById('trainingPlayback');
  return trainingPlaybackView({...view,frames:data=>view.frames(data.frames)},playback,signal,diverOverviewLanes);
}
