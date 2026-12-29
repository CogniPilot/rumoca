// SPDX-License-Identifier: Apache-2.0
import * as T from '../../vendor/three.module.mjs';
import {boxes} from './variations.mjs';

const ink = '#1d2430';
function label(ctx,text,x,y,size,color=ink,weight=700) {
  ctx.fillStyle=color;
  ctx.font=weight+' '+size+'px Arial, sans-serif';
  ctx.fillText(text,x,y);
}

function arrows(ctx,x,y,w,c) {
  ctx.save();
  ctx.translate(x,y);
  ctx.scale(w/100,w/100);
  ctx.fillStyle=c;
  for(const dx of [0,54]){
    ctx.beginPath();
    ctx.moveTo(dx+21,0);
    ctx.lineTo(dx+42,34);
    ctx.lineTo(dx+30,34);
    ctx.lineTo(dx+30,78);
    ctx.lineTo(dx+12,78);
    ctx.lineTo(dx+12,34);
    ctx.lineTo(dx,34);
    ctx.closePath();
    ctx.fill();
  }
  ctx.fillRect(0,83,96,7);
  ctx.restore();
}

function front(ctx,art,tag,dimensions) {
  const [name,,color]=tag;
  label(ctx,'Heavy Duty',68,139,81);
  label(ctx,name,68,232,81);
  arrows(ctx,851,70,105,color);
  label(ctx,'THIS SIDE UP',828,206,22,color);
  ctx.drawImage(art,64,312,896,412);
  label(ctx,dimensions,80,782,33,color);
  label(ctx,'MOVING  /  STORAGE',675,780,24,ink);
}

// Leave the upper middle clear for the punched grip.
function end(ctx,tag,dimensions) {
  const [,code,color]=tag;
  label(ctx,'Heavy Duty',68,120,48);
  arrows(ctx,852,59,95,color);
  ctx.strokeStyle=ink;
  ctx.lineWidth=6;
  ctx.beginPath();
  ctx.roundRect(68,400,888,315,26);
  ctx.stroke();
  label(ctx,code,105,644,200,ink,900);
  label(ctx,'CONTENTS',470,477,25,color);
  ctx.lineWidth=3;
  for(let y=517;y<710;y+=74)ctx.strokeRect(470,y,430,1);
  label(ctx,dimensions,82,783,33,color);
}

function lid(ctx,tag) {
  label(ctx,'FROM',96,110,23);
  label(ctx,'TO',548,110,23);
  ctx.strokeStyle=ink;
  ctx.lineWidth=2;
  for(let i=0;i<4;i++)
    for(const x of [96,548])ctx.strokeRect(x,145+i*44,376,1);
  for(let x=96;x<340;){
    const width=2+(x*7%6);
    ctx.fillRect(x,590,width,91);
    x+=width+3+x%4;
  }
  label(ctx,'RMC  00'+tag[1]+'   /   24',99,716,21);
  label(ctx,'ROOM',573,616,23);
  ctx.strokeRect(573,663,350,1);
}

function printAtlas(art,sizes,tags=boxes) {
  const canvas=document.createElement('canvas');
  const cell=512;
  canvas.width=cell*3;
  canvas.height=cell*tags.length;
  const ctx=canvas.getContext('2d');
  ctx.fillStyle='white';
  ctx.fillRect(0,0,canvas.width,canvas.height);
  for(const [i,tag] of tags.entries()){
    const text=sizes[i].map(m=>Math.round(1000*m)).join(' × ')+' mm';
    ctx.save();
    ctx.translate(0,i*cell);
    ctx.scale(cell/1024,cell/846);
    front(ctx,art,tag,text);
    ctx.translate(1024,0);
    end(ctx,tag,text);
    ctx.translate(1024,0);
    lid(ctx,tag);
    ctx.restore();
  }
  const map=new T.CanvasTexture(canvas);
  map.anisotropy=4;
  map.flipY=false;
  return map;
}

export async function paper(sizes,blue=true,{tags=boxes,cartonsOnly=false}={}) {
  const loader=new T.TextureLoader();
  const [kraft,art,enamel,epoxy,timber,rubber]=await Promise.all(
    ['kraft','movers',...(cartonsOnly?[]:blue?['enamel','epoxy','timber','rubber']:['enamel'])].map(
      name=>loader.loadAsync(new URL(name+'.webp',import.meta.url).href)));
  for(const texture of [kraft,enamel,epoxy,timber,rubber]) {
    if(!texture) continue;
    texture.colorSpace=T.SRGBColorSpace;
    texture.wrapS=texture.wrapT=T.MirroredRepeatWrapping;
    texture.anisotropy=4;
  }
  const print=printAtlas(art.image,sizes,tags);
  art.dispose();
  return {kraft,print,rows:tags.length,blue,enamel,epoxy,timber,rubber};
}
