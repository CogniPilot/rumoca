// Scenery is east/up/south. The simulation's local ENU frame is aligned
// with the selected centreline, with a zero-height datum at departure.
export function departureFrame(origin, runway) {
  const strip=origin.departures?.find(row=>row.runway===runway) ?? origin.departures?.[0];
  if(runway && strip?.runway!==runway)throw Error('Unknown runway '+runway);
  const angle=(strip?.heading??0)*Math.PI/180;
  const c=Math.cos(angle), s=Math.sin(angle);
  const inset=strip?Math.min(55,strip.length*0.08):0;
  const east=(strip?.east??0)+inset*s, north=(strip?.north??0)+inset*c;
  const base=origin.elevation;
  return {
    angle, east, north, base,
    offset:[-c*east+s*north,-base,s*east+c*north],
    scene:(x,z)=>({x:east+c*x-s*z,z:-north+s*x+c*z}),
    local:(x,z)=>[c*(x-east)+s*(z+north),s*(x-east)-c*(z+north)],
    point([x,y,h,...attributes]){return [...this.local(x,-y),h-base,...attributes];},
    shelter([x,y,h,u,v,...size]){return this.point([x,y,h,c*u-s*v,s*u+c*v,...size]);},
    box([x,y,h,w,d,t,yaw]){return this.point([x,y,h,w,d,t,yaw+angle]);},
    plane(grid,x,z){
      const {step,side,heights,west,south}=grid;
      const u=(x-west)/step,v=(z-south)/step;
      const i=Math.floor(u),j=Math.floor(v);
      if(i<0||j<0||i>=side-1||j>=side-1)return;
      const p=i+j*side;
      const [a,b,d,e]=[heights[p],heights[p+1],heights[p+side],heights[p+side+1]];
      // Surface::cell_faces splits along the NW to SE diagonal.
      const upper=u-i>v-j;
      const dx=(upper?b-a:e-d)/step,dz=(upper?e-b:d-a)/step;
      return {id:p*2+Number(upper),patch:new Float64Array([
        ...this.local(west+i*step,south+j*step),a-base,c*dx+s*dz,s*dx-c*dz
      ])};
    }
  };
}

// Keep the centre stable over a hover, including at a page boundary.
export function districtFocus(step) {
  let focus;
  return (x,z)=>{
    if(!focus || Math.max(Math.abs(x-focus.x),Math.abs(z-focus.z))>step*.625){
      const east=Math.round(x/step)*step,south=Math.round(z/step)*step;
      focus={x:east,z:south,id:east+','+south};
    }
    return focus;
  };
}

export function cell(x,z,span) {
  const i=Math.floor(x/span),j=Math.floor(z/span);
  return {id:i+','+j,x:i,z:j,minX:i*span,minZ:j*span,maxX:(i+1)*span,maxZ:(j+1)*span};
}

// Only the neighbourhood of the current cell is enumerated. The tile
// scheduler applies Modelica range, prediction, hysteresis and work limits.
export function windowFor(span,radius) {
  let center;
  const tiles=[];
  return {tiles, move(x,z) {
    const focus=cell(x,z,span);
    if(focus.id===center)return;
    center=focus.id;
    tiles.length=0;
    for(let i=-radius;i<=radius;i++)for(let j=-radius;j<=radius;j++){
      tiles.push(cell(x+i*span,z+j*span,span));
    }
  }};
}
