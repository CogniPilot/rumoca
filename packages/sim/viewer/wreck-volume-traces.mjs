// Visualization of pretraced segments from a stationary field, in survey ENU.
import {flowParticleMaterial} from './wreck-particle-material.mjs';
import T from './vendor/three-browser.mjs';
import {nearCabinRoute} from './wreck-cabin-route.mjs';

export {fieldBytes} from './wreck-field-bytes.mjs';

export function readTraces(bytes,velocity,route,stride=1){
  const view=new DataView(bytes),paths=[];
  for(let at=0,pathIndex=0;at<view.byteLength;pathIndex++){
    const count=view.getUint16(at,true),seed=view.getUint16(at+2,true);at+=4;
    if(count<2||count>841||seed>=count||at+count*10>view.byteLength)throw Error('Invalid fitted-mesh trace');
    if(pathIndex%stride){at+=count*10;continue;}
    const xyz=new Float32Array(count*3),cells=new Uint32Array(count),time=new Float32Array(count);
    for(let j=0;j<count;j++,at+=10){
      for(let d=0;d<3;d++)xyz[j*3+d]=view.getInt16(at+2*d,true)/1000;
      cells[j]=view.getUint32(at+6,true);
      if(cells[j]>=velocity.length/6)throw Error('Invalid trace cell');
      if(j){
        const i=6*cells[j-1];
        const speed=Math.hypot(velocity[i+3],velocity[i+4],velocity[i+5])*.001;
        const dx=xyz[3*j]-xyz[3*j-3],dy=xyz[3*j+1]-xyz[3*j-2],dz=xyz[3*j+2]-xyz[3*j-1];
        time[j]=time[j-1]+Math.hypot(dx,dy,dz)/Math.max(.001,speed);
      }
    }
    if(time[count-1]>0){
      const passage=nearCabinRoute(xyz[3*seed],xyz[3*seed+1],xyz[3*seed+2],route,.85);
      paths.push({xyz,cells,time,passage});
    }
  }
  return paths;
}

export function createTracers(scene){
  const lines=new T.LineSegments(new T.BufferGeometry(),new T.LineBasicMaterial({vertexColors:true,transparent:true,opacity:.76,depthWrite:false}));
  const dots=new T.Points(new T.BufferGeometry(),flowParticleMaterial({size:.055,vertexColors:true}));
  scene.add(lines,dots);
  let trajectories=[],drawColor,clock=0;
  const color=new T.Color();
  function setPaths(paths,options){
    const {planes,near,budget,paint,showLines,showParticles}=options;
    lines.visible=showLines;dots.visible=showParticles;dots.material.size=near?.025:.095;
    lines.material.clippingPlanes=planes;dots.material.clippingPlanes=planes;
    drawColor=paint;
    trajectories=[];
    for(const path of paths){
      if(!showLines&&!showParticles)break;
      // Select paths with at least one waypoint inside the current view.
      const {xyz,cells}=path;let visible=false;
      for(let j=0;j<cells.length&&!visible;j++){
        visible=planes.every(p=>p.normal.x*xyz[3*j]+p.normal.y*xyz[3*j+1]+p.normal.z*xyz[3*j+2]+p.constant>=0);
      }
      if(visible)trajectories.push(path);
    }
    const passage=trajectories.filter(p=>p.passage),outer=trajectories.filter(p=>!p.passage);
    const interiorCount=Math.min(passage.length,Math.max(budget-outer.length,Math.ceil(.6*budget)));
    function distribute(list,n){
      return Array.from({length:n},(_,i)=>list[Math.floor((i+.5)*list.length/n)]);
    }
    trajectories=[...distribute(passage,interiorCount),...distribute(outer,Math.min(outer.length,budget-interiorCount))];
    const segments=showLines?trajectories.reduce((sum,p)=>sum+p.cells.length-1,0):0;
    const pos=new Float32Array(6*segments),rgb=new Float32Array(pos.length);
    let at=0;
    if(showLines)for(const {xyz,cells} of trajectories){
      for(let j=0;j<cells.length-1;j++){
        paint(cells[j],color);
        for(let k=j;k<=j+1;k++){
          for(let d=0;d<3;d++)pos[at+d]=xyz[k*3+d];
          color.toArray(rgb,at);at+=3;
        }
      }
    }
    const geometry=new T.BufferGeometry();
    geometry.setAttribute('position',new T.BufferAttribute(pos,3));
    geometry.setAttribute('color',new T.BufferAttribute(rgb,3));
    lines.geometry.dispose();lines.geometry=geometry;
    dots.geometry.dispose();dots.geometry=new T.BufferGeometry();dots.frustumCulled=false;
    for(const name of ['position','color'])dots.geometry.setAttribute(name,
      new T.BufferAttribute(new Float32Array(trajectories.length*3*3),3).setUsage(T.DynamicDrawUsage));
    update(0);
    return trajectories.length;
  }
  function update(dt){
    if(!dots.visible||!trajectories.length)return false;
    clock+=dt;
    const pos=dots.geometry.attributes.position,rgb=dots.geometry.attributes.color;
    trajectories.forEach(({xyz,time,cells},p)=>{
      for(let n=0;n<3;n++){
        const t=(clock+time.at(-1)*((p*.61803398875+n/3)%1))%time.at(-1);
        let lo=0,hi=time.length-1;
        while(hi-lo>1){const mid=(hi+lo)>>1;if(time[mid]<=t)lo=mid;else hi=mid;}
        const a=(t-time[lo])/(time[hi]-time[lo]||1),i=3*lo,j=3*hi;
        pos.setXYZ(3*p+n,xyz[i]+a*(xyz[j]-xyz[i]),xyz[i+1]+a*(xyz[j+1]-xyz[i+1]),xyz[i+2]+a*(xyz[j+2]-xyz[i+2]));
        drawColor(cells[lo],color);rgb.setXYZ(3*p+n,color.r,color.g,color.b);
      }
    });
    pos.needsUpdate=rgb.needsUpdate=true;return true;
  }
  return {setPaths,update};
}
