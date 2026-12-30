import {swimmers} from './swimmer-bindings.mjs';
// Heights above each model's origin, in scene metres. Remote position-only
// packets already include the height of the marker.
const heightByModel={hobie:8.5,sloop:10,motorboat:3.8,whaler:2.5,sub:.65,drone:.45,
  ...Object.fromEntries(swimmers.map(({settings:s})=>[s.kind,s.nameHeight])),manta:.5,diver:.65,gull:.45,microduck:.29};
const margin=6;

export function fleetNameplates(T,overlay){
  const cards=new Map(),center=new T.Vector3(),point=new T.Vector3();
  let viewportWidth=0;

  function cardFor(id,labels){
    let card=cards.get(id);
    if(!card){
      const element=overlay.ownerDocument.createElement('div');
      element.className='fleet-nameplate';
      const lines=['strong','span','span'].map(tag=>overlay.ownerDocument.createElement(tag));
      element.append(...lines);
      overlay.append(element);
      cards.set(id,card={element,lines});
    }
    card.lines.forEach((line,i)=>{
      if(line.textContent===labels[i])return;
      line.textContent=labels[i];
      card.width=0;
    });
    return card;
  }

  function draw(camera,entries,now,width,height){
    const candidates=[],visible=new Set();
    camera.updateMatrixWorld();
    for(const {id,kind,name,model,controller,subject} of entries){
      const target=subject(now);
      if(!target||target.visible===false)continue;
      if(target.isObject3D)target.getWorldPosition(point);
      else point.copy(target);
      center.copy(point).project(camera);
      if(!(center.z>=-1&&center.z<=1))continue;
      if(target.isObject3D)point.z+=heightByModel[kind]??1;
      point.project(camera);
      if(!(point.z>=-1&&point.z<=1))point.copy(center);
      if(Math.abs(point.x)>1||Math.max(point.y,center.y)<-1||Math.min(point.y,center.y)>1)continue;
      const card=cardFor(id,[name,model,controller]);
      visible.add(id);
      candidates.push({card,x:(point.x+1)*width/2,y:(1-point.y)*height/2});
    }
    for(const [id,card] of cards){
      if(!visible.has(id)){card.element.remove();cards.delete(id);}
    }
    for(const {card} of candidates){
      if(card.width&&viewportWidth===width)continue;
      card.width=card.element.offsetWidth;
      card.height=card.element.offsetHeight;
    }
    viewportWidth=width;

    // Keep stacked or distant actors' cards readable even when their bearings overlap.
    const placed=[];
    candidates.sort((a,b)=>b.y-a.y);
    for(const {card,x,y} of candidates){
      const left=Math.max(margin,Math.min(width-card.width-margin,x-card.width/2));
      const right=left+card.width;
      const bottom=Math.min(height-margin,Math.max(card.height+margin,y-margin));
      let top=bottom-card.height;
      let other;
      while(top>margin&&(other=placed.find(other=>right+margin>other.left&&left<other.right+margin&&
          top<other.bottom+margin&&top+card.height+margin>other.top))){
        top=other.top-card.height-margin;
      }
      top=Math.max(margin,top);
      placed.push({left,right,top,bottom:top+card.height});
      // The stem stays on the projected target if a card needed to move.
      card.element.style.transform=`translate3d(${Math.round(left)}px,${Math.round(top)}px,0)`;
      card.element.style.setProperty('--stem-x',`${Math.round(x-left)}px`);
      card.element.style.setProperty('--stem-height',`${Math.max(margin,Math.round(y-top-card.height))}px`);
    }
  }

  return {draw,show(visible){
    overlay.hidden=!visible;
    if(!visible){overlay.replaceChildren();cards.clear();}
  }};
}
