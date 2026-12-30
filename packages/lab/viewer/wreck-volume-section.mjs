import {createProfiledWorker} from './worker-profile.mjs';
import T from './vendor/three-browser.mjs';

export function sectionLayer(scene,onReady,site){
  const surface=new T.Mesh(new T.BufferGeometry(),new T.MeshBasicMaterial({side:T.DoubleSide,vertexColors:true}));
  surface.visible=false;scene.add(surface);
  let worker,busy=false,wanted=null,received='',sample=null,paintKey='';
  function request(){
    if(!wanted||busy||received===wanted.key)return;
    if(!worker){
      worker=createProfiledWorker(new URL('./wreck-section-worker.mjs',import.meta.url),"Wreck section");
      worker.onmessage=({data})=>{
        busy=false;
        if(wanted?.key===data.key){
          received=data.key;sample=data;paintKey='';onReady();
        }else request();
      };
      worker.onerror=e=>{busy=false;received=wanted?.key;sample={error:e.message};onReady();};
    }
    busy=true;worker.postMessage(wanted);
  }
  return {
    set(normal,height,active){
      if(!active){wanted=null;surface.visible=false;return null;}
      const key=[...normal,height].join('/');
      wanted={key,normal,height,site};request();surface.visible=received===key&&!sample?.error;
      return received===key?sample:null;
    },
    paint(sample,key,paint,planes){
      surface.material.clippingPlanes=planes;
      if(!sample||sample.error||paintKey===key)return;
      const {positions,ids}=sample,color=new T.Color(),rgb=new Float32Array(positions.length);
      let last=-1;
      for(let t=0;t<ids.length;t++){
        if(ids[t]!==last){last=ids[t];paint(last,color);}
        for(let j=0;j<3;j++)color.toArray(rgb,9*t+3*j);
      }
      const g=new T.BufferGeometry();
      g.setAttribute('position',new T.BufferAttribute(positions,3));g.setAttribute('color',new T.BufferAttribute(rgb,3));
      surface.geometry.dispose();surface.geometry=g;paintKey=key;
    },
  };
}
