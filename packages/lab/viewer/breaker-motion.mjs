import motion from './generated/shore-motion.json' with {type:'json'};

export const {dimensions:motionDimensions,stations} = motion;

export function motionTexture(T){
  const data=Uint16Array.from(motion.data,T.DataUtils.toHalfFloat);
  const map=new T.DataTexture(data,...motionDimensions,T.RGBAFormat,T.HalfFloatType);
  map.magFilter=map.minFilter=T.LinearFilter;
  map.needsUpdate=true;
  return map;
}
