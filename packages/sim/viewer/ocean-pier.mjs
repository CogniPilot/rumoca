// ENU metres. The walkable deck, flight solids and rendered planks share these extents.
export const pierDecks=[[39,41,19.7,29.6,.84],[36.65,43.35,17.6,19.7,.84]];
const rows=[19.85,21.72,23.59,25.46,27.33,29.2];
const tops=[];
for(const side of [-1,1]){
  for(const y of rows)tops.push([40+.96*side,y,1.64]);
  for(const y of [17.75,19.55])tops.push([40+3.17*side,y,1.36]);
}

export function pierPosts(ground){
  return tops.map(([x,y,top])=>{
    const base=ground(x,y)-.35;
    return [x,y,(top+base)/2,.095,.095,(top-base)/2,0];
  });
}

export function pierSolids(ground){
  const deck=([x0,x1,y0,y1,z],depth)=>[x0,y0,z,x1,y0,z,x0,y1,z,x1,y1,z,depth];
  const piles=pierPosts(ground).map(([x,y,z,w,l,h])=>deck([x-w,x+w,y-l,y+l,z+h],2*h));
  return [...pierDecks.map(row=>deck(row,.18)),...piles];
}

// Batch the timbers and fittings so the dock adds only two draw calls.
export function buildPier(T,boardwalk,ground){
  const group=new T.Group();
  group.name='South beach jetty';
  let timber;
  boardwalk.traverse(node=>{
    if(node.material?.name==='Salt-weathered wood')timber=node.material;
  });
  const wood=timber?.clone()??new T.MeshStandardMaterial({roughness:.87});
  wood.vertexColors=true;
  const hardware=new T.MeshStandardMaterial({vertexColors:true,roughness:.78});
  const batches=new Map([[wood,[]],[hardware,[]]]);
  function part(geometry,color,x,y,z,material=wood){
    geometry.translate(x,y,z);
    batches.get(material).push([geometry,color]);
  }
  function beam(a,b,width,color){
    const from=new T.Vector3(...a),to=new T.Vector3(...b);
    const delta=to.clone().sub(from),mid=from.lerp(to,.5);
    const geo=new T.BoxGeometry(width,width,delta.length());
    geo.applyQuaternion(new T.Quaternion().setFromUnitVectors(new T.Vector3(0,0,1),delta.normalize()));
    part(geo,color,...mid);
  }
  for(const [west,east,south,north,level] of pierDecks){
    const count=Math.round((north-south)/.176),spacing=(north-south)/count;
    for(let i=0;i<count;i++){
      const board=new T.BoxGeometry(east-west,spacing-.009,.08);
      const uv=board.attributes.uv;
      for(let j=0;j<uv.count;j++)uv.setXY(j,uv.getX(j)*(east-west)/2,uv.getY(j)*.097+i*.137);
      const shade=.84+.11*Math.sin(i*385.74);
      part(board,new T.Color(.86,.76,.63).multiplyScalar(shade),(west+east)/2,south+spacing*(i+.5),level-.04);
    }
    for(const x of [west+.16,east-.16]){
      part(new T.BoxGeometry(.14,north-south,.19),0x846d56,x,(north+south)/2,level-.17);
    }
  }
  for(const [x,y,z,w,,h] of pierPosts(ground)){
    part(new T.CylinderGeometry(w,w+.02,h*2,10).rotateX(Math.PI/2),0x74614c,x,y,z);
    for(const dz of [.06,.23])
      part(new T.CylinderGeometry(.102,.102,.045,10).rotateX(Math.PI/2),0x493b2a,x,y,z+h-dz,hardware);
  }
  for(const y of [17.78,19.55])
    part(new T.BoxGeometry(6.64,.14,.20),0x887662,40,y,.67);
  for(const side of [-1,1]){
    const x=40+side*.96;
    for(let i=1;i<rows.length;i++){
      const start=rows[i-1],end=rows[i];
      beam([x,start,.19],[x,end,.68],.093,0x74634d);
      for(const level of [1.21,1.53]){
        const path=Array.from({length:9},(_,j)=>new T.Vector3(x,start+(end-start)*j/8,level-.17*Math.sin(Math.PI*j/8)));
        part(new T.TubeGeometry(new T.CatmullRomCurve3(path),8,.018,5),0x6d593d,0,0,0,hardware);
      }
    }
    for(const dx of [.9,2.8]){
      part(new T.TorusGeometry(.215,.072,8,24).rotateX(Math.PI/2),0x232727,40+side*dx,17.51,.53,hardware);
      part(new T.BoxGeometry(.038,.24,.038),0x594935,40+side*dx,17.60,.83,hardware);
    }
    const pole=40+side*3.17;
    for(const z of [1.23,1.30])
      part(new T.CylinderGeometry(.102,.102,.055,10).rotateX(Math.PI/2),z>1.25?0xf1ece0:0xc94722,pole,17.75,z,hardware);
  }
  for(const [material,parts] of batches){
    const data={position:[],normal:[],uv:[],color:[]};
    for(const [geometry,tint] of parts){
      const color=new T.Color(tint);
      for(let i=0;i<geometry.index.count;i++){
        const k=geometry.index.getX(i);
        for(const key of ['position','normal','uv']){
          const attr=geometry.attributes[key];
          data[key].push(attr.getX(k),attr.getY(k));
          if(attr.itemSize===3)data[key].push(attr.getZ(k));
        }
        data.color.push(color.r,color.g,color.b);
      }
      geometry.dispose();
    }
    const geometry=new T.BufferGeometry();
    for(const [key,values] of Object.entries(data))
      geometry.setAttribute(key,new T.Float32BufferAttribute(values,key==='uv'?2:3));
    group.add(new T.Mesh(geometry,material));
  }
  return group;
}
