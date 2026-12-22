// Split at necklines, cuffs and hems even when they fall between vertices of the base body.
// New boundary vertices carry interpolated skin influences so seams stay joined as limbs bend.
export function garmentPanels(actor,attributes,tailored) {
  const data=Object.fromEntries(['POSITION','NORMAL','TEXCOORD_0','JOINTS_0','WEIGHTS_0']
    .map(key=>[key,actor.array(attributes[key])]));
  const original=data.POSITION;
  data.POSITION=tailored;
  const edges=new Map();
  function interpolate(a,b,t) {
    const key=a<b?[a,b,t.toFixed(7)].join('/'):[b,a,(1-t).toFixed(7)].join('/');
    if (edges.has(key)) return edges.get(key);
    const id=original.length;
    edges.set(key,id);
    const mix=rows=>rows[a].map((v,i)=>v+(rows[b][i]-v)*t);
    original.push(mix(original));
    data.POSITION.push(mix(data.POSITION));
    data.TEXCOORD_0.push(mix(data.TEXCOORD_0));
    const normal=mix(data.NORMAL),length=Math.hypot(...normal)||1;
    data.NORMAL.push(normal.map(v=>v/length));
    const weights=new Map();
    for (const [j,share] of [[a,1-t],[b,t]]) data.JOINTS_0[j].forEach((bone,i)=>
      weights.set(bone,(weights.get(bone)??0)+share*data.WEIGHTS_0[j][i]));
    const four=[...weights].sort((a,b)=>b[1]-a[1]).slice(0,4);
    while (four.length<4) four.push([0,0]);
    const total=four.reduce((s,p)=>s+p[1],0);
    data.JOINTS_0.push(four.map(([j])=>j));data.WEIGHTS_0.push(four.map(([,w])=>w/total));
    return id;
  }
  function split(poly,distance) {
    const inside=[],outside=[];
    for (let i=0;i<poly.length;i++) {
      const a=poly[i],b=poly[(i+1)%poly.length],da=distance(original[a]),db=distance(original[b]);
      (da>=0?inside:outside).push(a);
      if ((da>0 && db<0) || (da<0 && db>0)) {
        const edge=interpolate(a,b,da/(da-db));inside.push(edge);outside.push(edge);
      } else if (da===0) outside.push(a);
    }
    return [inside,outside];
  }
  function finish() {
    return Object.fromEntries(Object.entries(data).map(([key,rows])=>{
      const source=actor.doc.accessors[attributes[key]];
      return [key,actor.add(rows,source.type,source.componentType,key==='POSITION')];
    }));
  }
  return {split,finish};
}
