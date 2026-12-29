import {
  towelLayout,towelOrigin as originAt,towelVertex,towelPatch,towelProbe,towelContact,
} from './generated/scene-projections.mjs';

export const {towelWidth,towelLength,towelColumns,towelRows,towelYaw}=towelLayout();
export function towelOrigin(site){return originAt(site.x,site.y);}

const stride=towelColumns+1;
export const towelPositions=new Float32Array(stride*(towelRows+1)*3);
const bins=new Map();
const binKey=(i,j)=>i+64*j;
for(let j=0;j<=towelRows;j++)for(let i=0;i<=towelColumns;i++){
  const {east,north,z}=towelVertex(i,j);
  towelPositions.set([east,north,z],3*(j*stride+i));
}

// Project contacts from the same rounded coordinates uploaded for the mesh.
function addTriangle(ia,ib,ic){
  const point=i=>towelPositions.subarray(3*i,3*i+3);
  const [x,y,z]=point(ia);
  const patch=towelPatch(x,y,z,...point(ib),...point(ic));
  const triangle=[x,y,z,patch.ax,patch.ay,patch.ux,patch.uy,patch.gx,patch.gy];
  for(let i=patch.i0;i<=patch.i1;i++)for(let j=patch.j0;j<=patch.j1;j++){
    const key=binKey(i,j);
    if(!bins.has(key))bins.set(key,[]);
    bins.get(key).push(triangle);
  }
}
for(let j=0;j<towelRows;j++)for(let i=0;i<towelColumns;i++){
  const k=j*stride+i;
  addTriangle(k,k+stride,k+1);
  addTriangle(k+stride,k+stride+1,k+1);
}

export function towelRise(origin,x,y,slope){
  const {inside,u,v,i,j}=towelProbe(x,y,origin.x,origin.y);
  if(!inside)return 0;
  for(const t of bins.get(binKey(i,j))??[]){
    const contact=towelContact(u,v,...t,slope?.[0]??0,slope?.[1]??0);
    if(!contact.inside)continue;
    if(slope){slope[0]=contact.sx;slope[1]=contact.sy;}
    return contact.height;
  }
  return 0;
}
