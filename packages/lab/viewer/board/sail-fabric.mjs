import {sailSleeve} from '../generated/scene-projections.mjs';

// The fabric is shared by all Hobies with the same flat cut. Bake once in
// sail UVs so stitches stay on the cloth through trim, reefing and luffing.
const layouts=new Map();
let images;
function load(name){
  const image=new Image();
  image.src=new URL(name,import.meta.url).href;
  return image.decode().then(()=>image);
}

function finish(ctx,pockets,sail,sleeve){
  const w=ctx.canvas.width,h=ctx.canvas.height;
  // Use the uninterrupted weave above the pocket on the taut panels.
  ctx.globalAlpha=.30;
  ctx.drawImage(sleeve,0,0,sleeve.width,.34*sleeve.height,0,0,w,h);
  ctx.globalAlpha=1;
  for(const path of pockets){
    const leech=path.at(-1)[1];
    for(let i=1;i<path.length;i++){
      const [u,v]=path[i-1],[s,t]=path[i];
      const {x,y,shear,length,tile,start,top,band}=sailSleeve(sail,leech,w,h,u,v,s,t);
      if(length<=0)continue;
      ctx.save();
      ctx.transform(1,shear,0,1,x,y);
      ctx.beginPath();ctx.rect(-.5,top,length+1,band);ctx.clip();
      for(let offset=start;offset<length;offset+=tile)
        ctx.drawImage(sleeve,0,.375*sleeve.height,sleeve.width,.25*sleeve.height,offset,top,tile+.5,band);
      ctx.restore();
    }
  }
}

export function sailFabric(T,sail,pockets){
  const key=JSON.stringify([sail,pockets]);
  let layout=layouts.get(key);
  if(!layout){
    const canvas=document.createElement('canvas');
    canvas.width=1024;canvas.height=2048;
    const ctx=canvas.getContext('2d');
    ctx.fillStyle='#dedede';ctx.fillRect(0,0,canvas.width,canvas.height);
    layout={texture:new T.CanvasTexture(canvas),textures:new Set()};
    layout.texture.anisotropy=4;
    layouts.set(key,layout);
    images??=load('batten.webp');
    images.then(sleeve=>{
      finish(ctx,pockets,sail,sleeve);
      for(const texture of layout.textures)texture.needsUpdate=true;
    }).catch(error=>console.warn('Using plain sailcloth',error));
  }
  // Clones share a Three.js Source, hence the same GPU allocation. Each
  // material can still dispose its own texture independently.
  const texture=layout.texture.clone();
  layout.textures.add(texture);
  texture.addEventListener('dispose',function release(){
    texture.removeEventListener('dispose',release);
    layout.textures.delete(texture);
    if(!layout.textures.size)layouts.delete(key);
  });
  return texture;
}
