import {
  basinAxis,basinMode,basinShift,basinHarmonic,basinRowTerm,
  basinSurvey,basinFace,basinTexel
} from './generated/scene-projections.mjs';

// Translate each snapshot into hull-relative coordinates before the GPU interpolates it.
export function createWakeDisplayGrid(size,period) {
  const temp=new Float64Array(size*size);
  const weightsX=new Float64Array(size),weightsY=new Float64Array(size);
  const modes=Float64Array.from({length:size/2+1},(_,k)=>basinMode(size,k).gain);
  function weights(position,out) {
    const {first,fraction}=basinAxis(position,size,period);
    for(let j=0;j<size;j++){
      const {index,angle,weight}=basinShift(size,first,fraction,j,modes[size/2]);
      let sum=weight;
      for(let k=1;k<size/2;k++)sum=basinHarmonic(size,angle,k,modes[k],sum).weight;
      out[index]=sum;
    }
  }
  // The wake solver's power-of-two tile lets each row wrap by masking.
  // Transpose on write so both separable passes traverse contiguous rows.
  function shiftRows(input,w,output){
    for(let row=0;row<size;row++){
      const start=row*size;
      for(let col=0;col<size;col++){
        let sum=0;
        for(let j=0;j<size;j++)sum=basinRowTerm(sum,input[start+j],w[(j-col)&(size-1)]).value;
        output[col*size+row]=sum;
      }
    }
  }
  return (tile,east,north)=>{
    weights(east,weightsX);weights(north,weightsY);
    const display=new Float32Array(tile.length);
    shiftRows(tile,weightsX,temp);shiftRows(temp,weightsY,display);
    return display;
  };
}

export function createDeckHeightMap(T,geometry){
  geometry.computeBoundingBox();
  const {min,max}=geometry.boundingBox;
  const {width,height,sx,sz,scaleX,scaleZ}=basinSurvey(min.x,min.z,max.x,max.z);
  const data=new Uint8Array(width*height),p=geometry.getAttribute('position');
  const a=new T.Vector3(),b=new T.Vector3(),c=new T.Vector3();
  for(let i=0;i<p.count;i+=3){
    a.fromBufferAttribute(p,i);b.fromBufferAttribute(p,i+1);c.fromBufferAttribute(p,i+2);
    const face=basinFace(a.x,a.y,a.z,b.x,b.y,b.z,c.x,c.y,c.z,min.x,min.z,sx,sz);
    if(!face.active)continue;
    const {ux,uy,uz,vx,vy,vz,ny,x0,x1,z0,z1}=face;
    for(let j=z0;j<=z1;j++)for(let k=x0;k<=x1;k++){
      const idx=j*width+k;
      data[idx]=basinTexel(min.x,min.z,sx,sz,k,j,a.x,a.y,a.z,ux,uy,uz,vx,vy,vz,ny,max.y,data[idx]).value;
    }
  }
  const texture=new T.DataTexture(data,width,height,T.RedFormat);
  texture.needsUpdate=true;
  return {texture,scale:max.y,uv:new T.Vector4(min.x,min.z,scaleX,scaleZ)};
}
