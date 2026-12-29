import {landingFrame,landingStep,pierLayout,pierRamp} from './generated/scene-projections.mjs';

// ENU metres. The walkable deck, flight solids and rendered planks share these extents.
export const pierDecks=pierLayout.decks;
const [walk,head]=pierDecks, [walkWest,walkEast,,walkNorth,datum]=walk;
const [axis,hinge,gangwayLength,deckDepth]=pierLayout.gangway;
const [inner,outer,station,center,radius,tube]=pierLayout.fenders;
const [rail,guides]=pierLayout.posts;

export function pierHeight(y,deck,slope){
  const ramp=pierRamp(y,deck);
  if(slope)slope[1]=ramp.slope;
  return ramp.height;
}

// A reported pose overrides the preview and seeds it if the next frame has no solver.
export function landingMotion(){
  let last,state={deck:datum,speed:0};
  return (clock,pose,surface)=>{
    if(Number.isFinite(pose?.[0])){
      state={deck:pose[0],speed:pose[1]};
    }else if(clock!==last){
      const water=pierLayout.waterplane.map(([east,north])=>surface(east,north));
      const frame=landingFrame(clock-(last??clock),state.deck,state.speed,...water);
      state=frame;
      for(let i=0;i<frame.count;i++){
        state=landingStep(frame.target,frame.step,state.deck,state.speed);
      }
    }
    last=clock;
    return state.deck;
  };
}

const tops=[];
for(const side of [-1,1]){
  for(const [offset,a,b,top] of pierLayout.posts){
    for(const y of [a,b])tops.push([axis+offset*side,y,top]);
  }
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
  // The ocean system supplies the two moving panels separately.
  return [deck([walkWest,walkEast,hinge,walkNorth,datum],deckDepth),...piles];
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
  gangway.position.set(axis,hinge,datum);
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
    [group,walkWest,walkEast,hinge,walkNorth,datum],
    [gangway,walkWest,walkEast,hinge-gangwayLength,hinge,datum],
    [float,...head]]){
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
  part(new T.CylinderGeometry(.085,.085,2.18,16).rotateZ(Math.PI/2),0x737c81,axis,hinge,.80,hardware);
  for(const [x,y,z,w,,h] of pierPosts(ground)){
    part(new T.CylinderGeometry(w,w+.02,h*2,10).rotateX(Math.PI/2),0x74614c,x,y,z);
    for(const dz of [.06,.23])
      part(new T.CylinderGeometry(.102,.102,.045,10).rotateX(Math.PI/2),0x493b2a,x,y,z+h-dz,hardware);
  }
  target=float;
  part(new T.BoxGeometry(6.13,1.9,.59),0x34414a,axis,18.65,.375,hardware);
  part(new T.BoxGeometry(6.66,2.08,.16),0x493a29,axis,18.65,.682);
  for(const y of [17.78,19.55])
    part(new T.BoxGeometry(6.64,.14,.20),0x887662,axis,y,.67);
  for(const side of [-1,1]){
    const x=axis+side*rail[0];
    target=group;
    for(const y of [guides[1],guides[2]]){
      const pile=axis+guides[0]*side;
      for(const z of [4.04,4.12])
        part(new T.CylinderGeometry(.105,.105,.065,12).rotateX(Math.PI/2),z>4.1?0xf1ece0:0xc94722,pile,y,z,hardware);
    }
    for(const z of [1.23,1.58])beam([x,hinge,z],[x,rail[2],z],.047,0x805c3c);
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
    for(const y of [guides[1],guides[2]]){
      const pile=axis+guides[0]*side;
      part(new T.CylinderGeometry(.173,.176,.36,16).rotateX(Math.PI/2),0x465059,pile,y,.88,hardware);
      part(new T.TorusGeometry(.152,.032,8,20),0xa3a7a7,pile,y,1.06,hardware);
    }
    for(const dx of [inner,outer]){
      part(new T.TorusGeometry(radius,tube,8,24).rotateX(Math.PI/2),0x232727,axis+side*dx,station,center,hardware);
      part(new T.BoxGeometry(.038,.24,.038),0x594935,axis+side*dx,17.60,.83,hardware);
    }
    // Two horn cleats leave the centre of the fendered face open for boarding.
    const cleat=axis+side*2.15;
    part(new T.BoxGeometry(.33,.14,.028),0x767675,cleat,17.84,.854,hardware);
    for(const shift of [-.075,.075])
      part(new T.CylinderGeometry(.029,.036,.096,10).rotateX(Math.PI/2),0x959595,cleat+shift,17.84,.907,hardware);
    part(new T.BoxGeometry(.43,.054,.045),0xb9b8b1,cleat,17.84,.955,hardware);
  }
  group.userData.setLevel=level=>{
    float.position.z=level-datum;
    gangway.rotation.x=Math.asin((datum-level)/gangwayLength);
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
