// Modified by Rumoca for the broad sand apron in Marine.Sailing.Shore.terrain.
// Local ENU metres. Heights are millimetre-rounded grid samples about the harbor datum.
const harborBed = {
  abyss:{east:-30,north:-30,eastRadius:15,northRadius:12},
  datum:-13.7, min:-72, max:12, step:2,
  node(east,north) {
    const {min,max,datum}=this;
    if(east<=min || east>=max || north<=min || north>=max)return datum;
    const smooth=t=>{t=Math.min(1,Math.max(0,t));return t*t*(3-2*t);};
    const rim=smooth(Math.min(east-min,max-east,north-min,max-north)/8);
    const bench=smooth((Math.hypot(east-10,north)-30)/14);
    const basin=this.abyss;
    const u=((east-basin.east)/basin.eastRadius)**2+((north-basin.north)/basin.northRadius)**2;
    const abyss=34*Math.max(0,1-u)**2;
    const furrows=bench*rim*(.34*(1-Math.cos(.44*north+.065*east+.65*Math.sin(.085*east)))+
      .15*(1-Math.cos(.26*east-.21*north)));
    return Math.round((datum-abyss-furrows)*1000)/1000;
  },
  // Creases follow the southwest to northeast diagonal of each rendered cell.
  height(east,north) {
    const {min,max,step,datum}=this;
    if(east<=min||east>=max||north<=min||north>=max)return datum;
    const x=min+step*Math.floor((east-min)/step),y=min+step*Math.floor((north-min)/step);
    const u=(east-x)/step,v=(north-y)/step;
    const a=this.node(x,y),d=this.node(x+step,y+step);
    if(u>=v)return (1-u)*a+(u-v)*this.node(x+step,y)+v*d;
    return (1-v)*a+(v-u)*this.node(x,y+step)+u*d;
  }
};
// The continuous terrain retains this native island grid. Cache its Float32
// elevations and sample the rendered diagonals for physics and cameras.
harborBed.shelf={
  center:[60,56],width:156,height:140,columns:78,rows:70,
  vertex(x,y){
    const u=x+24,v=y+16;
    const dune=3.6-4.2*((u/17)**2+(v/11)**2)+.34*Math.sin(u*.64)*Math.cos(v*.55)+.37*Math.cos(.34*u-.51*v);
    // Preserve the southwest headland and extend the sand bank northeast.
    const r=Math.sqrt((u/21.5)**2+(v/14.8)**2);
    const head=(r-1)*(r<1?17:Math.sqrt(u*u+v*v)/r);
    const bank=33*(Math.sqrt((x/37.5)**2+(y/32)**2)-1);
    const coast=Math.min(bank,head);
    const d=coast-Math.max(0,1-Math.max(0,coast)/18)*(.57*Math.sin(.25*u+.17*v)+.41*Math.cos(.29*v-.13*u));
    // Match the beach slope at zero and flatten into the harbor at depth.
    const t=Math.min(32,Math.max(0,d));
    const apron=-13.7*(t+.04*Math.max(0,5-t)**2-Math.max(0,t-26)**2/12-1)/28;
    const beach=2.2*(1-Math.exp(.125*Math.min(0,d)));
    const sand=Math.max(dune,apron+beach);
    if(y>=0||x>=30)return sand;
    function spur(ax,ay,bx,by,radius){
      const u=bx-ax,v=by-ay,t=Math.min(1,Math.max(0,((x-ax)*u+(y-ay)*v)/(u*u+v*v)));
      const d=Math.hypot(x-ax-u*t,y-ay-v*t);
      return Math.min(2.55,.76*(radius-d))+.28*Math.sin(.8*x-.4*y)+.19*Math.cos(.95*y+.3*x)
        -.3*Math.max(0,-y-59);
    }
    return Math.max(sand,spur(-1,-24,-4,-43,6.1),spur(-4,-43,-11,-48,4.78),
      spur(-11,-48,-18,-47,3.7),spur(-33,-25,-32,-34,4.35));
  },
  plane(east,north){
    const {columns,rows,width,height,center}=this,dx=width/columns,dy=height/rows;
    const x=(east-center[0]+width/2)/dx,y=(north-center[1]+height/2)/dy;
    if(x<0||y<0||x>columns||y>rows)return null;
    if(!this.samples){
      this.samples=new Float32Array((columns+1)*(rows+1));
      for(let j=0;j<=rows;j++)for(let i=0;i<=columns;i++)
        this.samples[j*(columns+1)+i]=this.vertex(i*dx-width/2,j*dy-height/2);
    }
    const i=Math.min(columns-1,Math.floor(x)),j=Math.min(rows-1,Math.floor(y)),u=x-i,v=y-j;
    const k=j*(columns+1)+i,a=this.samples[k],d=this.samples[k+columns+2];
    const b=this.samples[k+1],c=this.samples[k+columns+1];
    // The island triangles share the SE to NW edge in Shore.seabed.
    const sw=u+v<=1,gx=sw?b-a:d-c,gy=sw?c-a:d-b;
    const nx=-gx/dx,ny=-gy/dy,length=Math.hypot(nx,ny,1);
    return {height:sw?a+gx*u+gy*v:d+gx*(u-1)+gy*(v-1),normal:[nx/length,ny/length,1/length]};
  }
};
harborBed.surfaceHeight=function(east,north,slope){
  const bottom=this.height(east,north),shelf=this.shelf.plane(east,north);
  if(shelf&&shelf.height>=bottom){
    if(slope){slope[0]=-shelf.normal[0]/shelf.normal[2];slope[1]=-shelf.normal[1]/shelf.normal[2];}
    return shelf.height;
  }
  if(slope){
    slope[0]=(this.height(east+.001,north)-bottom)/.001;
    slope[1]=(this.height(east,north+.001)-bottom)/.001;
  }
  return bottom;
};
if(typeof module!=='undefined')module.exports=harborBed;
if(typeof module==="undefined")globalThis.harborBed=harborBed;
