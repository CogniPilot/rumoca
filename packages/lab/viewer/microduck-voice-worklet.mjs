import {MicroduckSynth} from './microduck-synth.mjs';

class MicroduckVoice extends AudioWorkletProcessor {
  constructor({processorOptions:{module}}){
    super();
    this.synth=new MicroduckSynth(module);this.rmsAt=0;
    this.port.onmessage=({data})=>{
      if(data===null)this.done=true;else this.synth.set(data);
    };
  }
  process(_,outputs){
    if(this.done)return false;
    const rms=this.synth.render(outputs[0][0],currentTime,sampleRate);
    if(currentTime>=this.rmsAt){
      this.port.postMessage(rms);this.rmsAt=currentTime+.05;
    }
    return true;
  }
}
registerProcessor('microduck-voice',MicroduckVoice);
