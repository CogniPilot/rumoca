// ENU metres. The walkable deck, flight solids and rendered planks share these extents.
export const pierDecks=[[39,41,19.7,29.6,.84],[36.65,43.35,17.6,19.7,.84]];
const deckDepth=.18;
const fender={offsets:[.9,2.8],y:17.51,z:.53,radius:.215,tube:.072};
const hinge=25.46,gangwayLength=6.45;
const rows=[27.33,29.2];
export function pierHeight(y,deck,slope){
  const drop=.84-deck,reach=Math.sqrt(gangwayLength**2-drop**2);
  const fraction=Math.min(1,Math.max(0,(hinge-y)/reach));
  if(slope)slope[1]=fraction>0&&fraction<1?drop/reach:0;
  return .84-drop*fraction;
}

// Older standalone water previews have no landing output. Advance their
// guided heave from the displayed sea on the simulation clock.
export function landingMotion(){
  let last,deck=.84,speed=0;
  return (clock,pose,surface)=>{
    if(pose&&Number.isFinite(pose[0])){
      last=clock;
      deck=pose[0];speed=pose[1];
      return deck;
    }
    if(clock===last)return deck;
    const sea=(surface(37.5,18.65)+surface(40,18.65)+surface(42.5,18.65))/3;
    const goal=Math.max(-1.35,Math.min(3.32,sea+.54));
    const dt=clock-last;
    last=clock;
    if(!(dt>0&&dt<.5)){speed=0;return deck=goal;}
    const n=Math.ceil(dt/.01),h=dt/n;
    for(let i=0;i<n;i++){
      speed+=h*(4.6**2*(goal-deck)-2*.72*4.6*speed+
        160*(Math.max(0,-1.35-deck)-Math.max(0,deck-3.32)));
      deck+=speed*h;
    }
    return deck;
  };
}
const tops=[];
for(const side of [-1,1]){
  for(const y of rows)tops.push([40+.96*side,y,1.64]);
  for(const y of [17.75,19.55])tops.push([40+3.17*side,y,4.16]);
}

export function pierPosts(ground){
  return tops.map(([x,y,top])=>{
    const base=ground(x,y)-.35;
    return [x,y,(top+base)/2,.095,.095,(top-base)/2,0];
  });
}

// Mirror the two rows about the centreline. Use the same extents and piles
// as the collision shapes for the sheet, rolling lips and spray.
const [walk,head]=pierDecks,axis=(head[0]+head[1])/2;
const piles=tops.filter(([x])=>x>axis).map(([x,y])=>'vec2('+(x-axis).toFixed(3)+','+y+')');
export const pierWater=`
  uniform float dockLevel;
  const float pierAxis=${axis.toFixed(1)};
  float pierTop(vec2 p){
    if(p.y<=19.7&&abs(p.x-pierAxis)>1.)return dockLevel;
    float drop=.84-dockLevel;
    float reach=sqrt(max(1.,${gangwayLength}*${gangwayLength}-drop*drop));
    return .84-drop*clamp((${hinge}-p.y)/reach,0.,1.);
  }
  float pierSpan(vec2 p){
    float x=abs(p.x-pierAxis);
    return min(max(x-${(head[1]-axis).toFixed(3)},max(${head[2]}-p.y,p.y-${head[3]})),
               max(x-${(walk[1]-axis).toFixed(1)},max(${walk[2]}-p.y,p.y-${walk[3]})));
  }
  bool insidePier(vec3 p){
    float top=pierTop(p.xy);
    return pierSpan(p.xy)<=0.&&p.z>=(p.y<19.7?min(dockLevel-.76,top-.18):top-.18)&&p.z<=top;
  }
  vec2 pileOffset(vec2 p){
    const vec2 piles[${piles.length}]=vec2[](${piles.join(',')});
    vec2 q=vec2(abs(p.x-pierAxis),p.y);
    vec2 nearest=q-piles[0];
    for(int i=1;i<${piles.length};i++){
      vec2 d=q-piles[i];
      if(dot(d,d)<dot(nearest,nearest))nearest=d;
    }
    nearest.x*=sign(p.x-pierAxis);
    return nearest;
  }
  // Crests run up on the incident side and scatter back from the pile.
  // As in Harbor.jettySurface, the edge stops scattering once submerged.
  float pierHeight(vec3 p,float level,float heading,float clock){
    float span=pierSpan(p.xy);
    if(span>1.35)return p.z;
    vec2 d=pileOffset(p.xy);
    float r=length(d);
    float facing=dot(d,vec2(cos(heading),sin(heading)))/max(r,.01);
    float incident=clamp(p.z-level,-.25,.32);
    float response=(1.-smoothstep(.09,1.1,r))*(.5-.48*facing);
    float runup=response*(.38*incident+.11*abs(incident)*sin(14.*r-11.7*clock));
    float height=p.z+runup;
    float pierDeckZ=pierTop(p.xy),soffit=pierDeckZ-.18;
    float impact=smoothstep(soffit-.10,soffit+.13,height)*(1.-smoothstep(pierDeckZ,pierDeckZ+.50,height));
    return height+.105*impact*exp(-7.*abs(span-.12))*smoothstep(0.,.12,span);
  }
  // If the performance budget disables the underwater capture, trace the
  // short path to the rubber and let its already drawn colour through.
  float fenderTransmission(vec3 p,vec3 eye){
    if(abs(p.y-${fender.y})>1.2||abs(p.x-pierAxis)>4.3)return 0.;
    vec3 q=p-vec3(pierAxis,${fender.y},dockLevel-.31);
    float path=0.;
    for(int i=0;i<7;i++){
      vec3 v=q-path*eye;
      float x=abs(v.x);
      float dx=min(abs(x-${fender.offsets[0]}),abs(x-${fender.offsets[1]}));
      float gap=length(vec2(length(vec2(dx,v.z))-${fender.radius},v.y))-${fender.tube};
      if(gap<.002)return .86*(1.-smoothstep(.03,1.,path));
      path+=gap;
      if(path>1.)break;
    }
    return 0.;
  }`;

export function pierSolids(ground){
  const deck=([x0,x1,y0,y1,z],depth)=>[x0,y0,z,x1,y0,z,x0,y1,z,x1,y1,z,depth];
  const piles=pierPosts(ground).map(([x,y,z,w,l,h])=>deck([x-w,x+w,y-l,y+l,z+h],2*h));
  // The ocean system supplies the two moving panels separately.
  return [deck([39,41,hinge,29.6,.84],deckDepth),...piles];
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
  const gangway=new T.Group(),float=new T.Group();
  gangway.name='Hinged gangway';float.name='Guided landing';
  group.add(gangway,float);
  gangway.position.set(40,hinge,.84);
  const batches=new Map([group,gangway,float].map(parent=>[parent,new Map([[wood,[]],[hardware,[]]])]));
  let target=group;
  function part(geometry,color,x,y,z,material=wood){
    geometry.translate(x-target.position.x,y-target.position.y,z-target.position.z);
    batches.get(target).get(material).push([geometry,color]);
  }
  function beam(a,b,width,color){
    const from=new T.Vector3(...a),to=new T.Vector3(...b);
    const delta=to.clone().sub(from),mid=from.lerp(to,.5);
    const geo=new T.BoxGeometry(width,width,delta.length());
    geo.applyQuaternion(new T.Quaternion().setFromUnitVectors(new T.Vector3(0,0,1),delta.normalize()));
    part(geo,color,...mid);
  }
  for(const [parent,west,east,south,north,level] of [
    [group,39,41,hinge,29.6,.84],[gangway,39,41,hinge-gangwayLength,hinge,.84],[float,...head]]){
    target=parent;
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
  target=group;
  part(new T.CylinderGeometry(.085,.085,2.18,16).rotateZ(Math.PI/2),0x737c81,40,hinge,.80,hardware);
  for(const [x,y,z,w,,h] of pierPosts(ground)){
    part(new T.CylinderGeometry(w,w+.02,h*2,10).rotateX(Math.PI/2),0x74614c,x,y,z);
    for(const dz of [.06,.23])
      part(new T.CylinderGeometry(.102,.102,.045,10).rotateX(Math.PI/2),0x493b2a,x,y,z+h-dz,hardware);
  }
  target=float;
  part(new T.BoxGeometry(6.13,1.9,.59),0x34414a,40,18.65,.375,hardware);
  part(new T.BoxGeometry(6.66,2.08,.16),0x493a29,40,18.65,.682);
  for(const y of [17.78,19.55])
    part(new T.BoxGeometry(6.64,.14,.20),0x887662,40,y,.67);
  for(const side of [-1,1]){
    const x=40+side*.96;
    target=group;
    for(const y of [17.75,19.55]){
      const pile=40+3.17*side;
      for(const z of [4.04,4.12])
        part(new T.CylinderGeometry(.105,.105,.065,12).rotateX(Math.PI/2),z>4.1?0xf1ece0:0xc94722,pile,y,z,hardware);
    }
    for(const z of [1.23,1.58])beam([x,hinge,z],[x,29.2,z],.047,0x805c3c);
    target=gangway;
    for(let i=0;i<=4;i++){
      const y=hinge-i*gangwayLength/4;
      beam([x,y,.73],[x,y,1.82],.081,0x785438);
      if(!i)continue;
      for(const z of [1.29,1.8])beam([x,y,z],[x,y+gangwayLength/4,z],.062,0xb1906e);
      beam([x,y,.69],[x,y+gangwayLength/4,.69],.14,0x514638);
    }
    part(new T.CylinderGeometry(.083,.083,.18,14).rotateZ(Math.PI/2),0x222629,x,hinge-gangwayLength+.08,.75,hardware);
    target=float;
    for(const y of [17.75,19.55]){
      const pile=40+3.17*side;
      part(new T.CylinderGeometry(.173,.176,.36,16).rotateX(Math.PI/2),0x465059,pile,y,.88,hardware);
      part(new T.TorusGeometry(.152,.032,8,20),0xa3a7a7,pile,y,1.06,hardware);
    }
    for(const dx of fender.offsets){
      part(new T.TorusGeometry(fender.radius,fender.tube,8,24).rotateX(Math.PI/2),0x232727,40+side*dx,fender.y,fender.z,hardware);
      part(new T.BoxGeometry(.038,.24,.038),0x594935,40+side*dx,17.60,.83,hardware);
    }
    // Two horn cleats leave the centre of the fendered face open for boarding.
    const cleat=40+side*2.15;
    part(new T.BoxGeometry(.33,.14,.028),0x767675,cleat,17.84,.854,hardware);
    for(const shift of [-.075,.075])
      part(new T.CylinderGeometry(.029,.036,.096,10).rotateX(Math.PI/2),0x959595,cleat+shift,17.84,.907,hardware);
    part(new T.BoxGeometry(.43,.054,.045),0xb9b8b1,cleat,17.84,.955,hardware);
  }
  group.userData.setLevel=level=>{
    float.position.z=level-.84;
    gangway.rotation.x=Math.asin((.84-level)/gangwayLength);
  };
  for(const [parent,rows] of batches)for(const [material,parts] of rows){
    if(!parts.length)continue;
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
    parent.add(new T.Mesh(geometry,material));
  }
  return group;
}
