import {motion} from './shore-motion.mjs';

// Interpolate the Blender control strip once. Adjacent texels store the
// displacement and the unit tangent through the returning face of the curl.
const stations=motion[0].length-1;
const samples=stations*4+1;
function crossSection(row,t){
  const i=Math.floor(t),u=t-i;
  return [0,1].map(axis=>{
    const at=j=>row[Math.max(0,Math.min(stations,j))][axis];
    const a=at(i-1),b=at(i),c=at(i+1),d=at(i+2);
    return b+.5*u*(c-a+u*(2*a-5*b+4*c-d+u*(3*(b-c)+d-a)));
  });
}

export function motionTexture(T){
  const data=new Uint16Array(samples*motion.length*4);
  for(const [j,row] of motion.entries()){
    // Extend the jet only while the tip projects past the returning face.
    // Form the tangents afterwards so the light turns with the overhang.
    const overhang=Math.max(0,row[8][0]-row[12][0]);
    const points=Array.from({length:samples},(_,i)=>{
      const [x,z]=crossSection(row,i/4);
      const jet=Math.max(0,1-((i/(samples-1)-.49)/.235)**2)**2;
      const thickness=jet*overhang*Math.sin((.52-i/(samples-1))*16);
      return [x+.61*overhang*jet,z+.11*thickness];
    });
    for(const [i,[x,z]] of points.entries()){
      const [a,b]=points[Math.max(0,i-1)],[c,d]=points[Math.min(samples-1,i+1)];
      const length=Math.max(.0001,Math.hypot(c-a,d-b));
      data.set([x,z,(c-a)/length,(d-b)/length].map(T.DataUtils.toHalfFloat),4*(j*samples+i));
    }
  }
  const map=new T.DataTexture(data,samples,motion.length,T.RGBAFormat,T.HalfFloatType);
  map.magFilter=map.minFilter=T.LinearFilter;
  map.needsUpdate=true;
  return map;
}

export const motionDimensions = [samples, motion.length];
export {stations};
