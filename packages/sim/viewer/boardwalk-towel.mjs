// ENU metres. The visible cloth and the ground sampler use the same triangles.
export const towelWidth=1.38,towelLength=.64,towelColumns=64,towelRows=32,towelYaw=.037;
export function towelOrigin(site){return {x:site.x-.45,y:site.y+.23};}
const stride=towelColumns+1;
export const towelPositions=new Float32Array(stride*(towelRows+1)*3);
const cell=.05,bins=new Map();
const binKey=(i,j)=>i+64*j;
const square=x=>x*x;
function crease(distance,width){return Math.exp(-square(distance/width));}

for(let j=0;j<=towelRows;j++)for(let i=0;i<=towelColumns;i++){
  const u=i/towelColumns,v=1-j/towelRows;
  const x=(u-.5)*towelWidth,y=(v-.5)*towelLength;
  // One corner has been pulled diagonally. The two hems gather unevenly.
  const corner=Math.exp(-square((u-.98)/.17)-square((v-.12)/.43));
  const east=x+.032*(v-.5)+.017*Math.sin(6.4*v+.8)*Math.cos(3.6*u)-.048*corner;
  const north=y+.022*Math.sin(5.7*u-.5)+.014*Math.sin(12*u+1.4)*v+.033*corner;
  const ridge=x+.20+.64*y+.037*Math.sin(10*y);
  const gathered=crease(ridge,.056)*(.54+.46*v);
  const cornerFold=crease(x-.50+.58*y,.032)*u*u;
  const ripple=crease(y+.15-.07*Math.sin(5*x+.6),.042)*(.45+.55*u);
  const hem=Math.min(1,i,towelColumns-i,j,towelRows-j);
  const z=.0005+hem*(.0009+.0035*gathered+.0026*cornerFold+.0015*ripple);
  towelPositions.set([east,north,z],3*(j*stride+i));
}

// Bin the projected triangles once so a wheel only checks its patch of cloth.
function addTriangle(ia,ib,ic){
  const [x,y,z]=towelPositions.subarray(3*ia,3*ia+3);
  const [bx,by,bz]=towelPositions.subarray(3*ib,3*ib+3),[cx,cy,cz]=towelPositions.subarray(3*ic,3*ic+3);
  const dx1=bx-x,dy1=by-y,dx2=cx-x,dy2=cy-y,det=dx1*dy2-dy1*dx2;
  const triangle={x,y,z,ax:dy2/det,ay:-dx2/det,bx:-dy1/det,by:dx1/det,
    gx:((bz-z)*dy2-(cz-z)*dy1)/det,gy:(dx1*(cz-z)-dx2*(bz-z))/det};
  for(let i=Math.floor(Math.min(x,bx,cx)/cell);i<=Math.floor(Math.max(x,bx,cx)/cell);i++){
    for(let j=Math.floor(Math.min(y,by,cy)/cell);j<=Math.floor(Math.max(y,by,cy)/cell);j++){
      const key=binKey(i,j);if(!bins.has(key))bins.set(key,[]);
      bins.get(key).push(triangle);
    }
  }
}
for(let j=0;j<towelRows;j++)for(let i=0;i<towelColumns;i++){
  const k=j*stride+i;
  addTriangle(k,k+stride,k+1);
  addTriangle(k+stride,k+stride+1,k+1);
}
const c=Math.cos(towelYaw),s=Math.sin(towelYaw);
export function towelRise(origin,x,y,slope){
  const dx=x-origin.x,dy=y-origin.y;
  if(Math.abs(dx)>.77||Math.abs(dy)>.40)return 0;
  const u=c*dx+s*dy,v=-s*dx+c*dy;
  const triangles=bins.get(binKey(Math.floor(u/cell),Math.floor(v/cell)));
  if(triangles)for(const t of triangles){
    const rx=u-t.x,ry=v-t.y,a=t.ax*rx+t.ay*ry,b=t.bx*rx+t.by*ry;
    if(a < -1e-8||b < -1e-8||a+b>1+1e-8)continue;
    if(slope){slope[0]+=c*t.gx-s*t.gy;slope[1]+=s*t.gx+c*t.gy;}
    return t.z+t.gx*rx+t.gy*ry;
  }
  return 0;
}
