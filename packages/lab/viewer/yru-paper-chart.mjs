const svgNamespace='http://www.w3.org/2000/svg';
export function plotPaperPressure(svg,taps,prediction,reference){
  const data=[...taps.flatMap(p=>p.slice(1)),...prediction.flat(2),...(reference??[]).flat(2)].filter(Number.isFinite);
  const min=Math.min(-2,Math.floor(Math.min(...data))),max=Math.max(1,Math.ceil(Math.max(...data)));
  const x=u=>39+304*u,y=cp=>14+(cp-min)*135/(max-min);
  svg.replaceChildren();
  function add(tag,attributes,text){
    const element=document.createElementNS(svgNamespace,tag);
    for(const [key,value] of Object.entries(attributes))element.setAttribute(key,value);
    if(text!==undefined)element.textContent=text;
    svg.append(element);return element;
  }
  function label(px,py,text){add('text',{x:px,y:py,fill:'#c3d6df','font-size':10,'text-anchor':'middle'},text);}
  for(let cp=min;cp<=max;cp++){
    label(23,y(cp)+3,cp);add('line',{x1:x(0),x2:x(1),y1:y(cp),y2:y(cp),stroke:cp===0?'#82979d':'#34505e'});
  }
  for(const u of [0,.25,.5,.75,1])label(x(u),164,u);
  label(18,10,'Cp');label(325,177,'x/c');
  const colors=['#7ad7ff','#ffad71'];
  function curve(points,side,dashed){
    add('polyline',{points:points.map(([u,v])=>x(u)+','+y(v)).join(' '),fill:'none',stroke:colors[side],
      'stroke-width':dashed?1.5:2,'stroke-dasharray':dashed?'5 3':'none'});
  }
  prediction.forEach((p,side)=>curve(p,side,false));
  reference?.forEach((p,side)=>curve(p,side,true));
  for(const [u,...pair] of taps)pair.forEach((v,side)=>{
    if(v===null)return;
    const dot=add('circle',{cx:x(u),cy:y(v),r:2.8,fill:colors[side],stroke:'#142532','stroke-width':.6});
    const title=document.createElementNS(svgNamespace,'title');
    title.textContent='x/c '+u+' · Cp '+v;dot.append(title);
  });
}
