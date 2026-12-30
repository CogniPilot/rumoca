// SPDX-License-Identifier: Apache-2.0
import {mountActivity,release} from './worlds/city/districts.mjs';
import {loadModel} from './library-model.mjs';
import {modelAssetUrl} from './worlds.mjs';

// Reuse rigs for the flight. Cursors, fitted garments and skeletons live only
// as long as the street mesh, including any overlap during an LOD handoff.
export function roadActivity({chart,url},surface,signal,redraw){
  const pages=new Map(), rigs=new Map();
  function rig(name,address){
    if(!rigs.has(name)){
      const pending=loadModel(address,undefined,{signal}).then(({scene})=>{
        if(signal.aborted)release(scene);
        else signal.addEventListener('abort',()=>release(scene),{once:true});
        return scene;
      }).catch(error=>{rigs.delete(name);throw error;});
      rigs.set(name,pending);
    }
    return rigs.get(name);
  }
  async function start(page,item){
    const scope=item.controller.signal;
    const response=await fetch(url('activity',page.tile),{signal:scope});
    if(!response.ok)throw Error('Street routes returned '+response.status);
    const {routes}=await response.json();
    if(!routes.length)return;
    const [walker,fleet]=await Promise.all([
      routes.some(r=>r.walk)&&rig('walker',modelAssetUrl('Entities.Actor.Walker','Momentum/Person.glb')),
      routes.some(r=>!r.walk)&&rig('cars',url('fleet')),
    ]);
    scope.throwIfAborted();
    item.update=mountActivity(chart,routes,walker,fleet,scope,redraw,mesh=>surface.apply(mesh),undefined,false);
    item.count=routes.length;
    redraw();
  }
  return {
    add(page){
      const item={controller:new AbortController(),count:0};
      pages.set(page,item);
      start(page,item).catch(error=>{
        if(!item.controller.signal.aborted)console.warn('Street activity',page.tile.id,error);
      });
    },
    update({x,z},y,seconds,sunUp){
      let count=0;
      for(const item of pages.values()){
        item.update?.({x,y,z},seconds,sunUp);
        count+=item.count;
      }
      return count;
    },
    remove(page){
      pages.get(page)?.controller.abort();
      pages.delete(page);
    }
  };
}
