export const waterReflectionTiers=[
  {label:'Full',captures:true,compact:false,refraction:true},
  {label:'Compact',captures:true,compact:true,refraction:true},
  {label:'Reflection only',captures:true,compact:true,refraction:false},
  {label:'Sky only',captures:false,compact:false,refraction:false},
];

export class WaterReflectionBudget {
  constructor(frameBudgetMs){
    this.frameBudgetMs=frameBudgetMs;
    this.reset(0);
  }

  reset(level,minimum=0){
    this.minimum=minimum;
    this.level=Math.max(minimum,level);
    this.pause();
  }

  pause(){
    this.start=undefined;
    this.steadyWindows=0;
  }

  sample({endMs,gapMs,previousDrawMs,missedSlots,time},trackPhysics){
    if(this.start===undefined||trackPhysics!==this.trackPhysics||time<this.simStart){
      this.steadyWindows=0;
      this.startWindow(endMs,time,trackPhysics);
      return;
    }
    const budget=this.frameBudgetMs,drawMs=previousDrawMs??0;
    this.frames++;
    this.drawTotal+=drawMs;
    if(missedSlots||gapMs>=1.4*budget)this.lateFrames++;
    if(drawMs>budget)this.overBudgetDraws++;
    const elapsed=endMs-this.start;
    if(elapsed<1000)return;

    const frameRate=this.frames*budget/elapsed;
    const physicsRate=(time-this.simStart)*1000/elapsed;
    const missed=this.overBudgetDraws>=3||(this.lateFrames>=3&&frameRate<.94);
    const steady=frameRate>=.95&&this.overBudgetDraws<=1&&this.drawTotal/this.frames<.8*budget&&
      (!trackPhysics||physicsRate>=.94);
    this.steadyWindows=steady?this.steadyWindows+1:0;
    this.startWindow(endMs,time,trackPhysics);

    if(missed&&this.level<waterReflectionTiers.length-1){
      this.level++;
      this.steadyWindows=0;
      return 'frame deadlines';
    }
    if(this.steadyWindows>=4&&this.level>this.minimum){
      this.level--;
      this.steadyWindows=0;
      return 'steady headroom';
    }
  }

  startWindow(now,simTime,trackPhysics){
    this.start=now;
    this.simStart=simTime;
    this.trackPhysics=trackPhysics;
    this.frames=this.drawTotal=this.lateFrames=this.overBudgetDraws=0;
  }
}
