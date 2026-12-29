import {reflectionLabels} from './gui-actions.mjs';
import {reflectionFrame,reflectionPreset,reflectionTier} from './generated/earth-materials.mjs';

export const waterReflectionTiers=reflectionLabels.tiers.map((label,index)=>{
  const {captures,compact,refraction,scale}=reflectionTier(index,0);
  return {label,captures:!!captures,compact:!!compact,refraction:!!refraction,scale};
});
const flag=value=>Number(Boolean(value));
const reasons=[undefined,reflectionLabels.deadlines,reflectionLabels.headroom];

export class WaterReflectionBudget {
  constructor(frameBudgetMs){
    this.frameBudgetMs=frameBudgetMs;
    this.reset(0);
  }

  reset(level,minimum=0){
    this.minimum=minimum;
    this.level=reflectionTier(level,minimum).level;
    this.pause();
  }

  configure(crowded,profile){
    const preset=reflectionPreset(flag(crowded),flag(profile.skipCaptures),flag(profile.refraction),this.level);
    this.reset(preset.requested,preset.minimum);
  }

  fleet(crowded){
    const preset=reflectionPreset(flag(crowded),0,1,this.level);
    if(!preset.change)return;
    this.reset(preset.requested,this.minimum);
    return reflectionLabels.crowded;
  }

  pause(){
    this.window=undefined;
  }

  sample({endMs,gapMs,previousDrawMs,missedSlots,time},trackPhysics){
    const w=this.window;
    this.window=reflectionFrame(this.frameBudgetMs,this.minimum,this.level,flag(w),
      w?.startMs??0,w?.startTime??0,w?.trackPhysics??0,w?.steadyWindows??0,
      w?.frames??0,w?.drawTotal??0,w?.lateFrames??0,w?.overBudgetDraws??0,
      endMs,gapMs,previousDrawMs??0,flag(missedSlots),time,flag(trackPhysics));
    this.level=this.window.level;
    return reasons[this.window.reason];
  }
}
