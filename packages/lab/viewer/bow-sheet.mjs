import {
  BowSheetVertexStage,BowSheetFragmentStage,profileBlend,profileStep,
  sheetAdvection,sheetFold,sheetRow,sheetProbe,sheetPoint,sheetHeight
} from './generated/earth-materials.mjs';
// A continuous breaking sheet between the leading wet chine and the surface.
// The lip follows a ballistic arc, spreading outward as it runs aft. The
// outer edge rides on the actual wave and dissolves into the stern wash.
export function bowSheet(T,group,surface,slender=false,light){
  const n=slender?80:144,m=24,stride=(n+1)*(m+1),size=2*stride;
  const geometry=new T.BufferGeometry(),indices=[];
  const xyz=new T.BufferAttribute(new Float32Array(3*size),3).setUsage(T.DynamicDrawUsage);
  const uv=new T.BufferAttribute(new Float32Array(2*size),2);
  for(let side=0;side<2;side++)for(let i=0;i<=n;i++)for(let j=0;j<=m;j++){
    const a=side*stride+i*(m+1)+j,b=a+m+1;
    uv.setXY(a,i/n,j/m);
    if(i<n&&j<m)indices.push(a,a+1,b,b,a+1,b+1);
  }
  geometry.setIndex(indices);geometry.setAttribute('position',xyz);geometry.setAttribute('uv',uv);
  const power={value:new T.Vector2()},phase={value:new T.Vector2()};
  const sideIndex=new Float32Array(size);sideIndex.fill(1,stride);
  geometry.setAttribute('bank',new T.BufferAttribute(sideIndex,1));
  const material=new T.ShaderMaterial({
    uniforms:{power,phase,...light},transparent:true,depthWrite:false,side:T.DoubleSide,forceSinglePass:true,
    defines:slender?{SLENDER_BOW:1}:{},
    vertexShader:BowSheetVertexStage,fragmentShader:BowSheetFragmentStage
  });
  const mesh=new T.Mesh(geometry,material);
  mesh.name='Breaking bow sheet';mesh.frustumCulled=false;group.add(mesh);
  // Modelica publishes 25 stations per shoulder. Interpolate the last
  // samples in hull coordinates before tessellating the folded surface.
  const profiles=[new Float32Array(100),new Float32Array(100)];
  // The fold needs many more vertices than the water beneath it. Sample
  // across the actual span, including both feet, then interpolate by offset.
  const levels=new Float64Array(m+1);
  const kind=Number(slender);
  const shapes=Array.from({length:m+1},(_,j)=>sheetFold(j/m));
  function update(side,x,y,c,s,speed,stations,p,dt,reach=0,lead=0,inset=0,hull=0){
    const start=100*(2*hull+side),profile=profiles[side];
    if(!stations||stations.length<start+100||!(stations[start+96]>stations[start]))return;
    const {blend}=profileBlend(profile[96],dt);
    for(let i=0;i<100;i++)profile[i]=profileStep(profile[i],stations[start+i],blend).value;
    const {energy,distance,phase:drift}=sheetAdvection(p,profile[0],profile[96],phase.value.getComponent(side),dt,speed,kind);
    power.value.setComponent(side,energy);
    phase.value.setComponent(side,drift);
    for(let i=0;i<=n;i++){
      const u=i/n,k=4*Math.min(23,Math.floor(24*u));
      const {originX,originY,across,lift,breaking,steps}=sheetRow(u,kind,side,energy,distance,x,y,c,s,reach,lead,inset,
        profile[k],profile[k+1],profile[k+2],profile[k+3],profile[k+4],profile[k+5],profile[k+6],profile[k+7],m);
      for(let j=0;j<=steps;j++){
        const {east,north}=sheetProbe(originX,originY,c,s,across,kind,j,steps);
        levels[j]=surface(east,north,true);
      }
      for(let j=0;j<=m;j++){
        const {face,curl,height}=shapes[j];
        const {east,north,low,weight,rise}=sheetPoint(originX,originY,c,s,across,kind,lift,breaking,j/m,face,curl,height,steps);
        const {z}=sheetHeight(levels[low],levels[low+1],weight,rise);
        xyz.setXYZ(side*stride+i*(m+1)+j,east,north,z);
      }
    }
    xyz.needsUpdate=true;
    mesh.visible=true;
  }
  return {update,hide(){mesh.visible=false;power.value.set(0,0);},dispose(){geometry.dispose();material.dispose();mesh.removeFromParent();}};
}
