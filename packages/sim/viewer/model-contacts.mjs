// Model contact geometry is in metres in a rigid Three.js frame. A capsule
// contains two xyz endpoints and a radius. A sphere contains xyz and radius.
// The center and query position use world ENU coordinates for the broad phase.
const registrations=new WeakMap();
export function registerModelContacts(scene,body,source){
  let bodies=registrations.get(scene);
  if(!bodies){bodies=new Map();registrations.set(scene,bodies);}
  bodies.set(body,source);
  return ()=>{if(bodies.get(body)===source)bodies.delete(body);};
}

export function visitModelContacts(scene,visit){
  for(const [body,source] of registrations.get(scene)??[]){
    if(body.parent&&body.visible)visit(source,body);
  }
}

export function visitNearbyModelContacts(scene,body,position,radius,visit){
  const sources=registrations.get(scene);
  if(!sources)return;
  for(const [other,source] of sources){
    if(other===body||!source.center||!source.frame.parent||position.distanceToSquared(source.center)>(radius+source.radius)**2)continue;
    source.frame.updateWorldMatrix(true,false);
    visit(other,source);
  }
}

function appendPoint(out,m,x,y,z){
  out.push(m[0]*x+m[4]*y+m[8]*z+m[12],m[1]*x+m[5]*y+m[9]*z+m[13],m[2]*x+m[6]*y+m[10]*z+m[14]);
}

export function worldContactCapsules(source,includeSpheres=false){
  const rows=[],m=source.frame.matrixWorld.elements,local=source.capsules?.();
  for(let i=0;i+6<local?.length;i+=7){
    if(!(local[i+6]>0))continue;
    appendPoint(rows,m,local[i],local[i+1],local[i+2]);
    appendPoint(rows,m,local[i+3],local[i+4],local[i+5]);
    rows.push(local[i+6]);
  }
  const spheres=includeSpheres&&source.spheres?.();
  for(let i=0;i+3<spheres?.length;i+=4){
    if(!(spheres[i+3]>0))continue;
    appendPoint(rows,m,spheres[i],spheres[i+1],spheres[i+2]);
    rows.push(...rows.slice(-3),spheres[i+3]);
  }
  return rows;
}
export function nearbyModelCapsules(scene,body,position,radius){
  let rows;
  visitNearbyModelContacts(scene,body,position,radius,(_,source)=>{
    const local=worldContactCapsules(source,true);
    if(local.length)(rows??=[]).push(...local);
  });
  return rows;
}
