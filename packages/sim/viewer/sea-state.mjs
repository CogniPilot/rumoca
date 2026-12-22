// WMO sea state codes. At a shared boundary use the lower code.
export const seaStates=[
  [0,'Calm (glassy)'],[.1,'Calm (rippled)'],[.5,'Smooth'],[1.25,'Slight'],
  [2.5,'Moderate'],[4,'Rough'],[6,'Very rough'],[9,'High'],[14,'Very high'],[Infinity,'Phenomenal']
];
export function seaCode(height){
  if(!Number.isFinite(height)||height<0)return undefined;
  return seaStates.findIndex(([limit])=>height<=limit);
}

// Spatial estimate of Hm0 = 4 sqrt(m0). The long sinusoid is independent of
// the periodic wind field. Exclude the tide, swimmer disturbances and wakes.
export function significantHeight(tile,amplitude){
  if(!tile?.length||!Number.isFinite(amplitude))return;
  let sum=0,sumSquares=0;
  for(const z of tile){sum+=z;sumSquares+=z*z;}
  const variance=Math.max(0,sumSquares/tile.length-(sum/tile.length)**2);
  return 4*Math.sqrt(variance+amplitude**2/2);
}

export function seaReport(panel){
  const scale=panel.querySelector('dl'),summary=panel.querySelector('summary');
  const rows=seaStates.map(([limit,name],code)=>{
    const term=document.createElement('dt'),value=document.createElement('dd');
    term.textContent=code+' · '+name;
    value.textContent=(code===0?'0':code===9?'> 14':seaStates[code-1][0]+'–'+limit)+' m';
    scale.append(term,value);
    return [term,value];
  });
  let previous;
  return (tile,swell)=>{
    const hs=significantHeight(tile,swell.x);
    const code=seaCode(hs);
    if(code===undefined)return;
    const text='Sea state '+code+' · '+seaStates[code][1]+' · Hm0 ≈ '+hs.toFixed(2)+' m';
    if(text!==summary.textContent)summary.textContent=text;
    if(code!==previous){
      rows.forEach((row,i)=>row.forEach(el=>el.classList.toggle('selected',i===code)));
      previous=code;
    }
    const wave=panel.querySelector('span'),k=Math.hypot(swell.z,swell.w);
    const description=swell.x&&k?'Swell · '+(2*swell.x).toFixed(2)+' m crest to trough · '+(2*Math.PI/k).toFixed(1)+' m wavelength':'No regular swell';
    if(wave.textContent!==description)wave.textContent=description;
  };
}
