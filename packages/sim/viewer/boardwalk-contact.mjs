import {beginWorkerJob} from './worker-profile.mjs';
import {loadInstance} from './fmi3/instance.mjs';

const outputs=['position','quaternion','liquidFraction','spill','puddle','pieces'];
let model,origin,lip,armed=false;

// Use the same eight support points and board height as the glass contact solver.
function rimHit({position,quaternion},floor){
  const [w,x,y,z]=quaternion,up=1-2*(x*x+y*y);
  if(up>.85)armed=true;
  if(!armed||up>.55)return false;
  const zx=2*(x*z-w*y),zy=2*(y*z+w*x);
  for(let i=0;i<lip.length;i+=3){
    const rim=position[2]+zx*lip[i]+zy*lip[i+1]+up*lip[i+2];
    if(rim<=floor+.001){
      armed=false;
      return true;
    }
  }
  return false;
}

function readFrame(){
  const [position,quaternion,liquidFraction,spill,puddle,pieces]=model.getMany(outputs);
  for(const values of [position,spill,puddle])for(let i=0;i<3;i++)values[i]+=origin[i];
  for(let row=0;row<pieces.length;row+=7)for(let i=0;i<3;i++)pieces[row+i]+=origin[i];
  return {position,quaternion,liquidFraction,spill,puddle,pieces};
}

self.onmessage=async({data})=>{
  const job=beginWorkerJob(data.anchor?'Initialize boardwalk glass':'Advance boardwalk glass',1000*data.dt);
  try{
    let shapes;
    if(data.anchor){
      origin=data.anchor;
      model=await loadInstance('MicroduckCocktail',{});
      const [capsules,foot,lip,pieces]=model.getMany(['glassCapsules','glassFoot','glassLip','pieceRadii']);
      shapes={capsules,foot,lip,pieces};
      armed=true;
    }else{
      if(data.spheres)model.set('duckSpheres',data.spheres);
      model.set('floor',data.floor);
      job?.phase('Contact inputs', 'input');
      model.advance(data.dt);
      job?.phase('FMI solve', 'solve');
    }
    if(shapes)lip=shapes.lip;
    const frame=readFrame();
    const impact=!!data.floor&&rimHit(frame,origin[2]+data.floor[0]);
    self.postMessage({frame,shapes,impact});
    job?.phase(data.anchor?'Load glass model':'Pose readback', data.anchor?'input':'io');
  }catch(error){self.postMessage({error:error.message});}finally{job?.finish();}
};
