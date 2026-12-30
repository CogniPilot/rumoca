import {swashBank,swashProbe,swashBracket,swashSample} from './generated/scene-projections.mjs';

// Trace the same survey triangles up to the high water contour. Precompute
// each transect on a tide change so the GPU only moves the water and foam.
export function fitSwash(mesh,line,terrain,tide,steps){
  const {position,shore}=mesh.attributes,[cx,cy]=terrain.center;
  const widths=new Float32Array(line.length+1);
  for(let i=0;i<=line.length;i++){
    const [x,y]=line[i%line.length];
    const {dx,dy,radius,limit,stride,iterations,high}=swashBank(x,y,cx,cy,tide);
    const probe=d=>swashProbe(dx,dy,radius,x,y,d);
    function contour(level){
      let lo=0,hi=limit;
      function narrow(d){
        const {u,v}=probe(d);
        const bracket=swashBracket(lo,hi,d,terrain.height(u,v),level);
        lo=bracket.lower;
        hi=bracket.upper;
        return bracket.above;
      }
      for(let d=stride;d<hi;d+=stride)if(narrow(d))break;
      for(let j=0;j<iterations;j++)narrow(swashSample(lo,hi,0,steps).mid);
      return hi;
    }
    const hi=contour(high);
    widths[i]=contour(tide);
    for(let j=0;j<=steps;j++){
      const k=i*(steps+1)+j,{d}=swashSample(0,hi,j,steps);
      const {east,north,u,v}=probe(d);
      position.setXYZ(k,east,north,terrain.height(u,v));
      shore.setXYZW(k,x,y,d,hi);
    }
  }
  position.needsUpdate=shore.needsUpdate=true;
  return widths;
}
