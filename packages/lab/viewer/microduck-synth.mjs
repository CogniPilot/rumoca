// Each duck owns an independent sounds::Stream. Keep the generator at its native
// 48 kHz while the listener's device chooses its own sampling rate.
export class MicroduckSynth {
  constructor(module){
    this.wasm=new WebAssembly.Instance(module).exports;
    this.pcm=new Float32Array(256);
    this.read=0;this.available=0;this.fraction=0;
  }
  set(data){
    const {seed,piece,part,solo,pitch}=data;
    const key=[seed,piece,part,solo,!!pitch].join('/');
    if(this.key!==key){
      this.wasm.voice_start(seed,piece??2,part??3,solo||!!pitch);
      this.read=0;this.available=0;this.fraction=0;this.key=key;
    }
    this.data=data;
  }
  render(out,time,rate){
    if(!this.data)return 0;
    const {origin,period,pitch}=this.data,step=48000/rate;
    let sum=0;
    for(let i=0;i<out.length;i++){
      if(this.available<Math.ceil(step)+2){
        this.pcm.copyWithin(0,this.read,this.read+this.available);this.read=0;
        const ptr=pitch?this.wasm.voice_pitch_block(pitch.midi,pitch.level,pitch.open,pitch.formant??0,128):
          this.wasm.voice_block((time+i/rate+(this.available-this.fraction)/48000-origin)/period,128);
        this.pcm.set(new Float32Array(this.wasm.memory.buffer,ptr,128),this.available);this.available+=128;
      }
      const x=this.pcm[this.read]+(this.pcm[this.read+1]-this.pcm[this.read])*this.fraction;
      out[i]=x;sum+=x*x;
      this.fraction+=step;
      const used=Math.floor(this.fraction);this.fraction-=used;this.available-=used;this.read+=used;
    }
    return Math.sqrt(sum/out.length);
  }
}
