import {worldContactCapsules} from './model-contacts.mjs';
import {createProfiledWorker} from './worker-profile.mjs';
const inputsPerSphere=7,sphereCount=52;

// Scale the 164 mm reference tumbler to a one-foot rim height.
export const cocktailScale=.3048/.164;

export function loadCocktail(anchor,surfaceHeight,onImpact){
  const port=createProfiledWorker(new URL('./boardwalk-contact.mjs',import.meta.url),'Boardwalk cocktail','Boardwalk cocktail');
  const spheres=new Float64Array(sphereCount*inputsPerSphere);
  const history=new WeakMap(),floor=new Float64Array(6);
  let frame,shapes,lastTime,hadContacts=false,pending=true,failed=false;
  function fail(message){
    failed=true;

    port.terminate();
    console.warn('Island cocktail physics unavailable',message);
  }
  port.onmessage=({data})=>{
    if(data.error){fail(data.error);return;}
    pending=false;frame=data.frame;shapes??=data.shapes;
    if(data.impact)onImpact?.(frame.position);
  };
  port.onerror=event=>fail(event.message);
  port.onmessageerror=()=>fail("Invalid contact frame");
  port.postMessage({anchor,scale:cocktailScale});

  function setColliders(neighbors,time){
    if(!neighbors.size&&!hadContacts)return false;
    hadContacts=neighbors.size>0;
    spheres.fill(0);
    const candidates=[];
    for(const [body,source] of neighbors){
      const stamp=source.time?.()??time,previous=history.get(body);
      let sample=previous;
      if(stamp!==previous?.stamp){
        const rows=worldContactCapsules(source,true),points=[];
        const dt=stamp-previous?.stamp;
        function add(x,y,z,r){
          const prior=previous?.points[points.length];
          const track=prior&&prior[3]===r&&dt>0&&dt<.2;
          points.push([x,y,z,r,track?(x-prior[0])/dt:0,track?(y-prior[1])/dt:0,track?(z-prior[2])/dt:0]);
        }
        for(let i=0;i<rows.length;i+=7){
          const [x,y,z,X,Y,Z,r]=rows.slice(i,i+7);
          add((x+X)/2,(y+Y)/2,(z+Z)/2,r);
          if(x!==X||y!==Y||z!==Z){add(x,y,z,r);add(X,Y,Z,r);}
        }
        sample={stamp,points};history.set(body,sample);
      }
      for(const point of sample.points){
        const gap=Math.hypot(point[0]-frame.position[0],point[1]-frame.position[1],point[2]-frame.position[2]) - point[3];
        candidates.push({point,gap});
      }
    }
    candidates.sort((a,b)=>a.gap-b.gap);
    for(let i=0;i<Math.min(candidates.length,sphereCount);i++){
      const offset=i*inputsPerSphere,{point}=candidates[i];
      spheres.set(point,offset);
      for(let axis=0;axis<3;axis++)spheres[offset+axis]-=anchor[axis];
    }
    return true;
  }

  function floorAt(values,offset=0){
    return surfaceHeight(values[offset],values[offset+1])-anchor[2];
  }

  return {
    get shapes(){return shapes;},
    advance(time,neighbors){
      if(pending||failed)return frame;
      const elapsed=time-lastTime;
      lastTime=time;
      if(!(elapsed>0))return frame;
      floor[0]=floorAt(frame.position);
      for(let i=0;i<4;i++)floor[i+1]=floorAt(frame.pieces,i*7);
      floor[5]=frame.puddle[3]>.0001?floorAt(frame.puddle):floor[0];
      pending=true;
      port.postMessage({dt:Math.min(.08,elapsed),floor,spheres:setColliders(neighbors,time)?spheres:undefined});
      return frame;
    },
    close(){port.terminate();}
  };
}
