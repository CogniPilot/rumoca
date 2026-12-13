import {createProfiledWorker} from './worker-profile.mjs';
import {flowLayers} from './yru-flow-layers.mjs';
import {paperPanels,tunnelPoint} from './yru-paper-geometry.mjs';
import {plotPaperPressure} from './yru-paper-chart.mjs';

export function createPaperView(T,el,rig,facility,draw,wireSettings){
  const surfaceGroup=new T.Group(),tracksGroup=new T.Group(),tapsGroup=new T.Group();
  // Convert the solver's Z-up tunnel axes to Three.js Y-up.
  for(const group of [surfaceGroup,tapsGroup,tracksGroup])group.rotation.x=-Math.PI/2;
  rig.add(surfaceGroup,tapsGroup);facility.add(tracksGroup);
  const layers=flowLayers(tracksGroup,el,draw);
  const tapMaterial=new T.PointsMaterial({color:0xffc874,size:.009});
  const choice=el('paper-case'),charts=[];
  let shapes,observations,published,worker,id=0,solution,jet,yaw=19,panels;
  const meshes={},dots={};
  function plots(){
    if(!observations||!choice.value)return;
    for(const {sail,z,row,svg,check,figure} of charts){
    figure.hidden=!check.checked;if(figure.hidden)continue;
    const records=observations[choice.value][sail];
    const band=(sail==="Genoa"?0:4)+row;
    const offset=sectionsOfCase().slice(0,band).reduce((sum,section)=>sum+section.length,0);
    const prediction=solution&&jet>0?[0,1].map(side=>records[z].map(([u],j)=>[u,solution.tapCp[2*(offset+j)+side]])):[];
    let reference=null;
    if(choice.value==='G3M2')reference=published[sail][row].map(side=>side.map((v,i)=>[published.x[i],v]));
    plotPaperPressure(svg,records[z],prediction,reference);
    const body=figure.querySelector("tbody");body.replaceChildren();
    if(solution&&jet>0) records[z].forEach(([u,...pair],j)=>pair.forEach((value,side)=>{
      const k=2*(offset+j)+side,tr=body.insertRow();
      for(const text of [u,side?"Windward":"Lee",value??"—",solution.tapCp[k].toFixed(3),value===null?"—":solution.tapError[k].toFixed(3)])tr.insertCell().textContent=text;
    }));
    }
    el('paper-source').textContent=choice.value==='G3M2'?'Dashed curves digitized from Figure 8, at 13 chord positions per side.':
      'The authors published their VLM curve for G3M2 only.';
  }
  function sectionsOfCase(){return ["Genoa","Mainsail"].flatMap(name=>Object.values(observations[choice.value][name]));}
  function sections(){
    for(let row=0;row<4;row++)for(const sail of ['Genoa','Mainsail']){
      const z=Number(Object.keys(observations.G3M2[sail])[row]),figure=document.createElement('figure');
      const title=sail+' · '+z+' mm',caption=document.createElement('figcaption');caption.textContent=title;
      const svg=document.createElementNS('http://www.w3.org/2000/svg','svg');svg.setAttribute('viewBox','0 0 360 180');svg.setAttribute('aria-label',title+' pressure coefficient');
      const detail=document.createElement("details"),summary=document.createElement("summary"),table=document.createElement("table");
      summary.textContent="Pressure tap readings";const header=table.createTHead().insertRow();
      for(const text of ["x/c","Side","Measured Cp","Model Cp","ΔCp"]){const th=document.createElement("th");th.textContent=text;header.append(th);}
      table.createTBody();detail.append(summary,table);figure.append(caption,svg,detail);el('chart-grid').append(figure);
      const label=document.createElement('label'),check=document.createElement('input');check.type='checkbox';check.checked=true;check.onchange=plots;
      label.append(check,sail+' '+(row+1));el('chart-picks').append(label);charts.push({sail,z,row,svg,check,figure});
    }
    for(const state of ['all','none'])el('charts-'+state).onclick=()=>{charts.forEach(c=>c.check.checked=state==='all');plots();};
  }
  function compute(){
    if(!worker || jet===undefined)return;
    id++;
    el('paper-status').textContent='Solving '+choice.value+'…';
    panels=paperPanels(shapes,choice.value,yaw);
    const plane=el('air-section').value?{azimuth:+el('air-az').value,elevation:+el('air-el').value,offset:+el('air-offset').value}:null;
    worker.postMessage({id,panels,jet,readings:sectionsOfCase().flat(),wire:wireSettings(),density:+el('air-density').value,showWake:el('air-wake').checked,plane,
      showStreams:el('paper-streams').checked||el('air-particles').checked});draw();
  }
  function select(reset){
    const key=choice.value;
    for(const name of Object.keys(meshes))meshes[name].visible=dots[name].visible=key.includes(name);
    const index=Number(key[1])-1,main=Number(key[3])-1;
    el('paper-angles').textContent='Sheet offsets from tightest trim · genoa '+[0,1.4,2.7,4.1][index]+'° · main '+main+'°';
    el('paper-figure').href='https://www.pure.ed.ac.uk/ws/portalfiles/portal/14078555/Viola_etal_2011IJSCT.pdf#page='+(7+index);
    const url=new URL(location.href);url.searchParams.set('trim',key);history.replaceState(null,'',url);
    if(reset)el('paper-preset').click();
    solution=undefined;plots();compute();
  }
  function result({data}){
    if(data.id!==id)return;
    if(data.error){el('paper-status').textContent='Steady solve failed · '+data.error;return;}
    solution=data;layers.set(data,jet);
    const custom=wireSettings().some(v=>v!==0)||Math.abs(yaw-19)>.01||Math.abs(jet-7.2843)>.005;
    el('paper-status').textContent=choice.value+' · 40-panel steady inviscid solve · '+Math.round(data.elapsed)+' ms'+
      (custom?' · custom inflow. Measured points use the paper inlet.':' · 19° apparent wind, 32.5 Pa');
    plots();draw();
  }
  async function load(){
    async function json(file){
      const response=await fetch('./assets/yru-tunnel/'+file+'.json');
      if(!response.ok)throw Error('Could not load '+file);return response.json();
    }
    [shapes,observations,published]=await Promise.all(['ac33-surfaces','ac33-pressures','ac33-figure8'].map(json));
    for(const [name,shape] of Object.entries(shapes)){
      const g=new T.BufferGeometry(),vertices=[];
      for(let i=0;i<shape.positions.length;i+=3)vertices.push(...tunnelPoint(shape.positions.slice(i,i+3)));
      g.setAttribute('position',new T.Float32BufferAttribute(vertices,3));g.setIndex(shape.indices);g.computeVertexNormals();
      const heights=Object.keys(observations.G3M2[name[0]==='G'?'Genoa':'Mainsail']).map(z=>.6+Number(z)/1000);
      const material=new T.MeshStandardMaterial({color:0x797779,side:T.DoubleSide,roughness:.93});
      material.customProgramCacheKey=()=>name[0];
      material.onBeforeCompile=shader=>{
        shader.vertexShader='varying float sailZ;\n'+shader.vertexShader.replace('#include <begin_vertex>','#include <begin_vertex>\nsailZ=position.z;');
        const band=heights.map(z=>'abs(sailZ-'+z.toFixed(3)+')').reduce((a,b)=>'min('+a+','+b+')');
        shader.fragmentShader='varying float sailZ;\n'+shader.fragmentShader.replace('#include <color_fragment>',
          '#include <color_fragment>\ndiffuseColor.rgb*=mix(0.30,1.0,smoothstep(0.013,0.019,'+band+'));');
      };
      const skin=new T.Mesh(g,material);skin.castShadow=skin.receiveShadow=true;surfaceGroup.add(skin);meshes[name]=skin;
      const taps=new T.BufferGeometry();
      taps.setAttribute('position',new T.Float32BufferAttribute(shape.taps.flatMap(p=>tunnelPoint(p)),3));
      const markers=new T.Points(taps,tapMaterial);tapsGroup.add(markers);dots[name]=markers;
    }
    choice.replaceChildren(...Object.keys(observations).map(key=>new Option(key,key)));
    const key=new URLSearchParams(location.search).get('trim');choice.value=Object.hasOwn(observations,key)?key:'G3M2';
    worker=createProfiledWorker(new URL('./yru-paper-worker.mjs',import.meta.url),"Sail pressure");
    worker.onmessage=result;worker.onerror=event=>{el('paper-status').textContent='Steady solve failed · '+event.message;};
    choice.disabled=false;choice.onchange=()=>select(true);
    sections();
    for(const name of ['paper-streams','air-particles','air-wake','air-section','air-density','air-az','air-el','air-offset']){
      el(name).oninput=()=>{layers.toggles();compute();};
    }
    for(const name of ['air-az','air-el','air-offset']){
      const field=el(name),show=()=>field.nextElementSibling.value=' '+field.value+(name==='air-offset'?' m':'°');
      field.addEventListener('input',show);show();
    }
    select(false);
  }
  load().catch(error=>{el('paper-status').textContent=error.message;});
  return {
    recompute:compute,
    operatingPoint(speed,angle){if(speed===jet&&angle===yaw)return;jet=speed;yaw=angle;compute();},
    view(choice){
      surfaceGroup.visible=true;tapsGroup.visible=surfaceGroup.visible&&el('stations').checked;
      layers.view(choice==='experiment');el('chart-panel').hidden=choice!=='experiment';el('paper-controls').hidden=choice!=='experiment';
    }
  };
}
