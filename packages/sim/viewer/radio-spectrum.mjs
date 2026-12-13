// The microphone adapter returns linear semitone amplitudes and the RMS of
// the most recent 32 ms. Both come from the music actually being played.
export function radioSpectrum(context,source){
  const analyser=context.createAnalyser();
  analyser.fftSize=8192;analyser.smoothingTimeConstant=0;
  source.connect(analyser);
  const spectrum=new Float32Array(analyser.frequencyBinCount);
  const samples=new Float32Array(analyser.fftSize),bands=new Float64Array(60);
  const binHz=context.sampleRate/analyser.fftSize;
  return function measure(){
    analyser.getFloatFrequencyData(spectrum);analyser.getFloatTimeDomainData(samples);
    const count=Math.min(samples.length,Math.round(context.sampleRate*.032));
    let power=0;
    for(let i=samples.length-count;i<samples.length;i++)power+=samples[i]**2;
    bands.fill(0);
    for(let i=Math.max(1,Math.floor(62/binHz));i<Math.min(spectrum.length-1,2050/binHz);i++){
      const peak=spectrum[i],left=spectrum[i-1],right=spectrum[i+1];
      if(peak < -80||peak<left||peak<=right)continue;
      const shift=.5*(left-right)/(left-2*peak+right);
      const midi=Math.round(69+12*Math.log2((i+(Number.isFinite(shift)?shift:0))*binHz/440));
      if(midi>=36&&midi<=95)bands[midi-36]+=10**(peak/20);
    }
    return {bands,rms:Math.sqrt(power/count)};
  };
}
