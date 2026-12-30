// SPDX-License-Identifier: Apache-2.0
import {sceneKit as T} from './frames.mjs';
import {labRuntime} from './modelica-gltf.mjs';
import {cell} from './earth-grid.mjs';
import {mountTurf} from './scenery-turf.mjs';
import {release} from './worlds/city/districts.mjs';
import {streamTiles} from './world-tile-streaming.mjs';

async function fetchPage(url,signal) {
  const response=await fetch(url,{signal});
  if(!response.ok)throw Error('Unable to fetch '+url.pathname+' ('+response.status+')');
  return response;
}

// Modelica tree LOD and wind use the camera's local scene frame. Bake the
// chart transform into the instance buffers, including the departure datum.
export function stand(templates,trees,frame) {
  const group=new T.Group(), matrix=new T.Object3D(), tint=new T.Color();
  const shapes=new Map();
  for(const tree of trees){
    const variant=tree[5];
    if(!shapes.has(variant))shapes.set(variant,[]);
    shapes.get(variant).push(tree);
  }
  templates.traverse(source=>{
    if(!source.isInstancedMesh)return;
    const rows=shapes.get(Number(source.name.split('-').at(-1)));
    if(!rows)return;
    const instances=new T.InstancedMesh(source.geometry,source.material,rows.length);
    instances.name=source.name;
    instances.receiveShadow=instances.castShadow=true;
    instances.userData.sceneryDetail=true;
    rows.forEach(([east,up,south,radius,height,,turn,hue],i)=>{
      const [e,n]=frame.local(east/100,south/100);
      matrix.position.set(e,up/100-frame.base,-n);
      matrix.rotation.y=turn*2*Math.PI/255+frame.angle;
      matrix.scale.set(radius/100,height/100,radius/100);
      matrix.updateMatrix();
      instances.setMatrixAt(i,matrix.matrix);
      if(source.instanceColor){
        const f=hue/255;
        instances.setColorAt(i,tint.setRGB(.5+.5*f,.75+.19*f,1-.54*f));
      }
    });
    group.add(instances);
  });
  return group;
}

// Clip the compressed row runs to a few metres around the camera. Grass
// cell diagonals follow the same NW-SE split as the physical terrain.
export function lawnSurface(state,grids,pages,x,z,range) {
  const {frame,origin:{blockSpan,groundSpan}}=state;
  const vertices=[],indices=[];
  function vertex(east,south) {
    const [e,n]=frame.local(east,south);
    const grid=grids.get(cell(east,south,groundSpan).id);
    const plane=grid && frame.plane(grid,east,south);
    if(!plane)return false;
    const [ox,oy,h,dx,dy]=plane.patch;
    vertices.push(e,h+dx*(e-ox)+dy*(n-oy),-n);
    return true;
  }
  for(const {tile,rows,side} of pages.values()){
    if(tile.minX>x+range||tile.minZ>z+range||tile.maxX<x-range||tile.maxZ<z-range)continue;
    const step=blockSpan/side;
    for(let j=Math.max(0,Math.floor((z-range-tile.minZ)/step));j<=Math.min(side-1,(z+range-tile.minZ)/step);j++){
      for(const [first,end] of rows[j]??[]){
        const south=tile.minZ+j*step;
        for(let i=Math.max(first,Math.floor((x-range-tile.minX)/step));i<Math.min(end,(x+range-tile.minX)/step);i++){
          const east=tile.minX+i*step, v=vertices.length/3;
          if(vertex(east,south)&&vertex(east+step,south)&&vertex(east+step,south+step)&&vertex(east,south+step)){
            indices.push(v,v+2,v+1,v,v+3,v+2);
          } else vertices.length=v*3;
        }
      }
    }
  }
  if(!indices.length)return;
  const geometry=new T.BufferGeometry();
  geometry.setAttribute('position',new T.BufferAttribute(new Float32Array(vertices),3));
  geometry.setIndex(new T.BufferAttribute(new Uint32Array(indices),1));
  return new T.Mesh(geometry,new T.MeshBasicMaterial({name:'Lawn'}));
}

export function treeContacts(frame,pages,focus) {
  const boxes=[];
  // One neighbouring cell in each direction keeps trunks in the contact
  // set before the vehicle crosses a cell boundary.
  const span=focus.maxX-focus.minX;
  const loX=focus.minX-span,hiX=focus.maxX+span;
  const loZ=focus.minZ-span,hiZ=focus.maxZ+span;
  for(const {tile,trees,envelope} of pages.values()){
    if(tile.minX>hiX||tile.minZ>hiZ||tile.maxX<loX||tile.maxZ<loZ)continue;
    for(const [east,up,south,radius,height] of trees){
      const x=east/100,z=south/100;
      if(x<loX||x>=hiX||z<loZ||z>=hiZ)continue;
      for(const [level,width,halfHeight] of envelope){
        const r=radius*width/100;
        boxes.push(...frame.box([x,-z,(up+level*height)/100,r,r,halfHeight*height/100,0]));
      }
    }
  }
  return boxes;
}

export function mountGreenery({state,signal,surface,redraw,grids,tiles,policy,obstacles,invalidate}) {
  const {chart,frame,url,decode}=state;
  const pages=new Map();
  let source,templates,turf,patch,stamp,contactCell;
  async function forms() {
    if(!source)source=fetchPage(url('saplings'),signal)
      .then(response=>response.arrayBuffer()).then(decode).then(root=>{
        if(signal.aborted){release(root);signal.throwIfAborted();}
        return templates=root;
      }).catch(error=>{source=undefined;throw error;});
    return source;
  }
  const stream=streamTiles(tiles,{
    near:policy.roadDetail,far:policy.roadDetail*2,concurrency:2,revision:()=>0,
    async load(tile,_,scope) {
      const {trees,lawn,side,envelope,grid}=await (await fetchPage(url('greenery',tile),scope)).json();
      const runtime=T.native ?? await labRuntime();
      scope.throwIfAborted();
      turf??=mountTurf(chart.parent,runtime.Turf,mesh=>surface.apply(mesh,true));
      const rows=[];
      for(const [j,first,end] of lawn)(rows[j]??=[]).push([first,end]);
      const [models,bytes]=await Promise.all([
        trees.length && forms(),
        grid && lawn.length && state.build(new TextEncoder().encode(JSON.stringify({grid,lawn,side})),'lawn',scope)
      ]);
      scope.throwIfAborted();
      const ground=bytes?.byteLength ? await decode(bytes) : null;
      const scene=models ? stand(models,trees,frame) : new T.Group();
      return {tile,scene,ground,rows,side,trees,envelope};
    },
    mount(payload){
      surface.apply(payload.scene,true);
      chart.parent.add(payload.scene);
      if(payload.ground){
        payload.ground.traverse(mesh=>{
          if(!mesh.isMesh)return;
          mesh.receiveShadow=true;
          mesh.castShadow=false;
        });
        surface.apply(payload.ground,true);
        chart.add(payload.ground);
      }
      pages.set(payload.tile.id,payload);
      stamp=contactCell=undefined;
      redraw();
    },
    release(payload){
      if(pages.get(payload.tile.id)===payload){
        pages.delete(payload.tile.id);
        stamp=contactCell=undefined;
      }
      payload.scene.removeFromParent();
      if(payload.ground)release(payload.ground);
      for(const mesh of payload.scene.children)mesh.dispose();
    },
    onError(error,tile){console.warn('Retrying planting page',tile.id,error);},
  });
  function clear(){
    if(!patch)return;
    turf.remove(patch);
    patch.geometry.dispose();
    patch.material.dispose();
    patch=undefined;
  }
  signal.addEventListener('abort',()=>{
    stream.close();
    obstacles?.delete('trees/near');
    clear();
    turf?.dispose();
    if(templates)release(templates);
  },{once:true});
  return {
    update(x,z,eye,position,ahead) {
      stream.update(x,z,eye.x,eye.z,ahead,{high:true,visible:()=>true});
      if(!turf)return;
      const contact=cell(x,z,128);
      if(obstacles && contactCell!==contact.id){
        obstacles.set('trees/near',treeContacts(frame,pages,contact));
        invalidate();
        contactCell=contact.id;
      }
      const focus=cell(eye.x,eye.z,16);
      const key=focus.id+':'+grids.size;
      if(stamp!==key){
        clear();
        stamp=key;
        patch=lawnSurface(state,grids,pages,focus.minX+8,focus.minZ+8,24);
        if(patch)turf.add(patch);
      }
      turf.update(position);
    }
  };
}
