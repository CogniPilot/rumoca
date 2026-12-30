// The mast and sails that a sailing player's boat shows to the others. The solver gives the mast
// stations, the gooseneck and the mainsheet blocks, and the cloth of both sails, all in the boat's
// frame. The pose packet carries none of that, so a copy drawn from the pose alone has a different
// rig from the boat it stands for. This shape travels beside the pose at a lower rate. The mast and
// its fittings are 16-bit integers at the scale the sail contact packet uses. The cloth is one byte
// a coordinate inside each sail's own bounds, which the packet states: the sails move faster than a
// packet can follow, so a finer cloth would not be a truer one.
import {geometryScale} from './sail-contact-data.mjs';

/** Values in each part: mast stations, gooseneck, mainsheet blocks, mainsail cloth, jib cloth. */
export const sailViewParts=[24,3,6,120,72];
const rigParts=3,rigValues=sailViewParts.slice(0,rigParts).reduce((sum,count)=>sum+count,0);
const clothValues=sailViewParts.slice(rigParts).reduce((sum,count)=>sum+count,0);
// Sender time, the rig, then for each sail its least and greatest x, y and z followed by its cloth.
export const sailViewBytes=4+2*rigValues+(sailViewParts.length-rigParts)*12+clothValues;
/** Milliseconds between two shapes from one boat to a boat within `sailViewNear` metres, and to one farther off. */
export const sailViewPeriod=200,sailViewFarPeriod=1000,sailViewNear=40;

const fits=scaled=>Math.abs(scaled)<=32767;

/**
 * Pack the solver's `rig` and `cloth` arrays with the sender's pose stamp. Returns nothing when a
 * part is missing, has another length, or holds a value that does not fit.
 */
export function packSailView(stamp,rig,cloth){
  const parts=[...(rig??[]),...(cloth??[])];
  if(parts.length!==sailViewParts.length||parts.some((part,index)=>part?.length!==sailViewParts[index]))return;
  const bytes=new Uint8Array(sailViewBytes),view=new DataView(bytes.buffer);
  view.setFloat32(0,stamp,true);
  let at=4;
  for(const part of parts.slice(0,rigParts))for(const value of part){
    const scaled=Math.round(value*geometryScale);
    if(!fits(scaled))return;
    view.setInt16(at,scaled,true);at+=2;
  }
  for(const part of parts.slice(rigParts)){
    // The bounds are rounded outward on the 16-bit scale, so every point is inside them.
    const low=[Infinity,Infinity,Infinity],high=[-Infinity,-Infinity,-Infinity];
    for(let i=0;i<part.length;i++){
      const scaled=part[i]*geometryScale;
      if(!fits(Math.round(scaled)))return;
      low[i%3]=Math.min(low[i%3],Math.floor(scaled));high[i%3]=Math.max(high[i%3],Math.ceil(scaled));
    }
    if(![...low,...high].every(fits))return;
    for(const bound of [...low,...high]){view.setInt16(at,bound,true);at+=2;}
    for(let i=0;i<part.length;i++){
      const span=high[i%3]-low[i%3];
      bytes[at++]=span?Math.round(255*(part[i]*geometryScale-low[i%3])/span):0;
    }
  }
  return bytes;
}

/** The shape in a packet, as `{stamp, rig, cloth}` ready to pass to the boat mesh, or nothing. */
export function unpackSailView(bytes){
  if(!(bytes instanceof Uint8Array)||bytes.byteLength!==sailViewBytes)return;
  const view=new DataView(bytes.buffer,bytes.byteOffset,bytes.byteLength),stamp=view.getFloat32(0,true);
  if(!Number.isFinite(stamp))return;
  let at=4;
  const rig=sailViewParts.slice(0,rigParts).map(count=>{
    const part=new Float32Array(count);
    for(let i=0;i<count;i++,at+=2)part[i]=view.getInt16(at,true)/geometryScale;
    return part;
  });
  const cloth=[];
  for(const count of sailViewParts.slice(rigParts)){
    const bounds=Array.from({length:6},()=>{const bound=view.getInt16(at,true);at+=2;return bound;});
    if([0,1,2].some(axis=>bounds[axis+3]<bounds[axis]))return;
    const part=new Float32Array(count);
    for(let i=0;i<count;i++)part[i]=(bounds[i%3]+(bounds[i%3+3]-bounds[i%3])*bytes[at++]/255)/geometryScale;
    cloth.push(part);
  }
  return {stamp,rig,cloth};
}

/** Move `shown` to the shape `blend` of the way from `before` to `after`, and return it. */
export function blendSailView(before,after,blend,shown){
  const t=before?Math.max(0,Math.min(1,blend)):1;
  shown??={rig:after.rig.map(part=>new Float32Array(part.length)),cloth:after.cloth.map(part=>new Float32Array(part.length))};
  for(const name of ['rig','cloth'])for(const [index,part] of after[name].entries()){
    const from=before?.[name][index]??part,out=shown[name][index];
    for(let i=0;i<part.length;i++)out[i]=from[i]+t*(part[i]-from[i]);
  }
  return shown;
}
