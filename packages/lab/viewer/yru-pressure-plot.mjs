import {yruFacilityParts} from './yru-tunnel-geometry.mjs';

// Hollow-square centers digitized from Figure 4, genoa Section 1.
// VOILAb's correction identifies the figure as G3M4. Figure axes are
// x=37..934 at x/c=0..1, and y=463..575 at Cp=0..1 in the crop.
const measuredPixels={
  suction:[[90,436],[135,420],[189,399],[244,381],[297,361],[358,357],[412,356],[522,365],[627,373],[771,400],[905,438]],
  pressure:[[90,492],[135,497],[189,508],[243,512],[297,516],[358,516],[413,516],[521,514],[627,511],[770,504],[905,476]],
};
const measured=Object.values(measuredPixels).map(points=>points.map(([x,y])=>[(x-37)/897,(y-463)/112]));

function calculated({vertices,indices,offsets,coefficient}){
  const sides=[[],[]];let start=0;
  for(const [face,end] of offsets.entries()){
    const points=indices.slice(start,end).map(i=>vertices.slice(3*i,3*i+3));
    start=end;
    const [a,b,c]=points;
    const normalY=(b[2]-a[2])*(c[0]-a[0])-(b[0]-a[0])*(c[2]-a[2]);
    const normalLength=Math.hypot(normalY,
      (b[1]-a[1])*(c[2]-a[2])-(b[2]-a[2])*(c[1]-a[1]),
      (b[0]-a[0])*(c[1]-a[1])-(b[1]-a[1])*(c[0]-a[0]));
    if(Math.abs(normalY)<.45*normalLength)continue;
    const center=a.map((_,axis)=>points.reduce((sum,p)=>sum+p[axis],0)/points.length);
    // OpenFOAM boundary normals point out of the fluid and into the sail.
    if(center[0]<-.06)sides[normalY<0?0:1].push({center,cp:coefficient[face]});
  }
  const sail=yruFacilityParts().find(part=>part.name==='Genoa');
  const leading=sail.positions[13],trailing=sail.positions[25];
  return measured.map((points,index)=>points.map(([x])=>{
    const location=leading.map((value,axis)=>value+x*(trailing[axis]-value));
    let best=.13,cp=null;
    for(const wall of sides[index]){
      const distance=Math.hypot(...wall.center.map((value,axis)=>value-location[axis]));
      if(distance<best){best=distance;cp=wall.cp;}
    }
    return [x,cp];
  }));
}

const namespace='http://www.w3.org/2000/svg';
function item(name,attributes,text){
  const element=document.createElementNS(namespace,name);
  for(const [key,value] of Object.entries(attributes))element.setAttribute(key,value);
  if(text)element.textContent=text;
  return element;
}

function plot(node,sides){
  node.replaceChildren();
  const left=29,right=172,top=11,bottom=116;
  const x=value=>left+(right-left)*value,y=cp=>top+(bottom-top)*(cp+4)/5;
  for(const cp of [-4,-3,-2,-1,0,1]){
    node.append(item('line',{x1:left,y1:y(cp),x2:right,y2:y(cp),stroke:cp===0?'#9eaaa9':'#355267'}));
    node.append(item('text',{x:7,y:y(cp)+3,fill:'#c3d6df','font-size':9},String(cp)));
  }
  for(const chord of [0,.5,1])node.append(item('text',{x:x(chord),y:130,fill:'#c3d6df','font-size':9,'text-anchor':'middle'},String(chord)));
  node.append(item('text',{x:5,y:139,fill:'#c3d6df','font-size':9},'Cp'));
  node.append(item('text',{x:154,y:139,fill:'#c3d6df','font-size':9},'x/c'));
  sides.forEach((points,side)=>{
    const color=side===0?'#7ad7ff':'#ffac70';
    const available=points.filter(([,cp])=>cp!==null);
    node.append(item('polyline',{points:available.map(([a,b])=>`${x(a)},${y(b)}`).join(' '),fill:'none',stroke:color,'stroke-width':1.2}));
    for(const [a,b] of available)node.append(item('circle',{cx:x(a),cy:y(b),r:2,fill:color}));
  });
}

document.addEventListener('sail-cfd-data',({detail})=>{
  const prediction=calculated(detail.wall);
  plot(document.getElementById('pressure-measured'),measured);
  plot(document.getElementById('pressure-calculated'),prediction);
  const rms=prediction.map((points,side)=>{
    const errors=points.flatMap(([,cp],i)=>cp===null?[]:[(cp-measured[side][i][1])**2]);
    return errors.length?Math.sqrt(errors.reduce((sum,error)=>sum+error,0)/errors.length).toFixed(2):'—';
  });
  document.getElementById('pressure-error').textContent=`RMS difference in Cp · suction ${rms[0]} · pressure ${rms[1]}`;
},{once:true});
