// Modified by Rumoca for coastal dune grass.
// Original mesh geometry. The bark and ground surfaces use local photoscans.
const islandTextureRoot=new URL('./assets/island/',document.currentScript.src);
const islandTextureVersion=new URL(document.currentScript.src).search;
function islandTextures(T){
  const loader=new T.TextureLoader(),ready={value:0},textures=[];
  let groundLoaded=0;
  function load(name,color,ground=false){
    const url=new URL(name+'.webp',islandTextureRoot);
    url.search=islandTextureVersion;
    const texture=loader.load(url.href,()=>{
      if(ground&&++groundLoaded===2)ready.value=1;
    },undefined,()=>console.warn('Island texture unavailable',name));
    texture.name=name;
    texture.colorSpace=color?T.SRGBColorSpace:T.NoColorSpace;
    texture.wrapS=texture.wrapT=T.RepeatWrapping;
    texture.anisotropy=4;
    textures.push(texture);
    return texture;
  }
  return {
    sand:load('sand',true,true),height:load('sand-height',false,true),ready,
    palmBark:load('palm-bark',true),palmHeight:load('palm-bark-height',false),
    dispose(){for(const texture of textures)texture.dispose();}
  };
}

function drawLifeguardStand(T,pad,site,bed){
  const white=new T.MeshStandardMaterial({color:0xf3efde,roughness:.78});
  const blue=new T.MeshStandardMaterial({color:0x153d6f,roughness:.78});
  const teal=new T.MeshStandardMaterial({color:0x267f79,roughness:.83});
  const box=(x,y,z,a,b,c,material)=>{
    const part=new T.Mesh(new T.BoxGeometry(a,b,c),material);
    part.position.set(x,y,z);pad.add(part);return part;
  };
  function timber(from,to,size,material){
    const base=new T.Vector3(...from),tip=new T.Vector3(...to),arm=tip.clone().sub(base);
    const middle=base.clone().lerp(tip,.5);
    const beam=box(...middle,size,size,arm.length(),material);
    beam.quaternion.setFromUnitVectors(new T.Vector3(0,0,1),arm.normalize());
  }
  const {width,length,thickness}=site.roof;
  const floor=-.94,postX=width/2-.18,postY=length/2-.16;
  box(0,0,-thickness-.03,width-.10,length-.10,.06,blue);
  box(0,0,floor-.05,2*postX+.20,2*postY+.18,.13,white);
  for(const x of [-postX,postX])for(const y of [-postY,postY]){
    const fx=x*1.09,fy=y*1.09,ground=bed.surfaceHeight(site.x+fx,site.y+fy)-pad.position.z-.12;
    timber([fx,fy,Math.min(ground,floor-.15)],[x,y,floor],.15,white);
    timber([x,y,floor],[x,y,-thickness-.06],.10,white);
    timber([fx,fy,Math.min(ground,floor-.20)],[x,-y,floor],.085,white);
  }
  for(const side of [-1,1]){
    box(side*postX,0,floor+.27,.071,2*postY-.02,.52,teal);
    box(side*(postX+.032),0,floor+.55,.11,2*postY+.04,.06,blue);
  }
  box(0,postY,floor+.27,2*postX-.02,.075,.52,teal);
  box(0,postY+.03,floor+.55,2*postX+.04,.11,.06,blue);
}

// Bake one height and colour pattern for the whole stand. Coordinates are
// signed distance across the blade and distance along the curved midrib.
function leafVeins(T){
  const width=256,height=512,data=new Uint8Array(width*height*4);
  for(let y=0;y<height;y++)for(let x=0;x<width;x++){
    const v=(y+.5)/height,u=(x+.5)/width*2-1,r=Math.abs(u);
    const rib=Math.exp(-r*(44+135*v));
    const branch=10*v-1.65*r-.84*r*r+.17*Math.sin(22*v)+(u<0?.27:0);
    const gap=Math.abs(branch-Math.round(branch));
    const forks=4.2*branch+7*r+.25*Math.sin(17*u+28*v);
    const vein=(1-r)*(.42*Math.exp(-22*gap)+.11*Math.exp(-14*Math.abs(forks-Math.round(forks))));
    const fleck=.026*Math.sin(52*u+9*Math.sin(19*v))*Math.sin(65*v+Math.sin(17*u));
    const shade=.61+.08*v+fleck+.05*Math.cos(6.28*branch)+vein+.52*rib;
    const k=4*(y*width+x);
    data[k]=255*Math.min(1,shade+.17*rib);
    data[k+1]=255*Math.min(1,shade);
    data[k+2]=255*Math.min(1,.92*shade);
    data[k+3]=255;
  }
  const texture=new T.DataTexture(data,width,height);
  texture.generateMipmaps=true;
  texture.minFilter=T.LinearMipmapLinearFilter;texture.magFilter=T.LinearFilter;
  texture.needsUpdate=true;
  return texture;
}

function scrubBlade(T,close){
  const points=[],uv=[],indices=[];
  const rows=close?[0,.085,.12,.18,.26,.36,.46,.56,.66,.76,.85,.92,.97,1]:[0,.36,.68,1];
  const columns=close?[-1,-.54,0,.54,1]:[-1,1];
  for(const t of rows){
    const v=Math.max(0,(t-.085)/.915);
    const width=.016+.96*Math.pow(Math.sin(Math.PI*v),.68)*(1.13-.33*v);
    for(const side of columns){
      const u=side*width;
      const edge=u*u*(.018*Math.sin(28*t+side)-.086);
      const fold=.118*Math.sin(3.05*t)+.06*u*(t-.46)+edge+.031*Math.abs(u);
      const i=points.length/3,j=i-columns.length;
      points.push(t,u+.12*Math.sin(3*t),fold);
      uv.push(.5+.47*u,t);
      if(j>=0&&side!==-1)indices.push(j-1,i-1,i,j-1,i,j);
    }
  }
  const geometry=new T.BufferGeometry();
  geometry.setAttribute('position',new T.Float32BufferAttribute(points,3));
  geometry.setAttribute('uv',new T.Float32BufferAttribute(uv,2));
  geometry.setIndex(indices);
  geometry.computeVertexNormals();
  return geometry;
}

function scrubCanopy(T,land,tiles){
  const close=scrubBlade(T,true),far=scrubBlade(T,false),map=leafVeins(T);
  const broadleaf=new T.MeshStandardMaterial({map,bumpMap:map,bumpScale:.0016,
    roughness:.56,side:T.DoubleSide});
  // Let some sunlight through the thin blade when looking up from below.
  broadleaf.onBeforeCompile=shader=>{
    shader.fragmentShader=shader.fragmentShader.replace('#include <opaque_fragment>',`
      #if NUM_DIR_LIGHTS > 0
        outgoingLight+=.095*diffuseColor.rgb*directionalLights[0].color*
          max(0.,dot(-normal,directionalLights[0].direction));
      #endif
      #include <opaque_fragment>`);
  };
  const simple=new T.MeshStandardMaterial({color:0xd4d4d0,roughness:.73,side:T.DoubleSide});
  const batches=[];
  for(const leaves of tiles.values()){
    const mesh=new T.InstancedMesh(far,simple,leaves.length);
    mesh.name='Coastal leaves';
    leaves.forEach(([transform,tone],i)=>{
      mesh.setMatrixAt(i,transform);
      mesh.setColorAt(i,tone);
    });
    mesh.computeBoundingSphere();
    mesh.boundingSphere.radius+=.20;
    land.add(mesh);
    batches.push(mesh);
  }
  tiles.clear();
  const local=new T.Vector3();
  return {
    update(camera,detail){
      local.subVectors(camera.position,land.position);
      const range=detail===3?7:detail===2?4:2;
      for(const mesh of batches){
        const bounds=mesh.boundingSphere;
        const near=detail>0&&bounds.distanceToPoint(local)<range+(mesh.geometry===close?1.5:0);
        mesh.geometry=near?close:far;
        mesh.material=near?broadleaf:simple;
      }
    },
    dispose(){
      for(const mesh of batches)mesh.dispose();
      close.dispose();far.dispose();simple.dispose();broadleaf.dispose();map.dispose();
    }
  };
}

// Low coastal scrub is clustered behind the open beach.
function islandScrub(T,land,boardwalk){
  const {center,height:terrain}=land.userData.chartTerrain;
  let survey;
  boardwalk.traverse(node=>{if(node.userData.centerline)survey=node.userData;});
  const points=JSON.parse(survey.centerline);
  const [west,east,south,north]=survey.helipadSpurBounds;
  function overlapsDeck(x,y,radius){
    if(survey.beachRamp?.patches.some(p=>x>=p.x0-radius&&x<=p.x1+radius&&y>=p.y0-radius&&y<=p.y1+radius))return true;
    if(Math.hypot(Math.max(west-x,0,x-east),Math.max(south-y,0,y-north))<=radius)return true;
    const clearance=survey.halfWidth+radius+.02; // Include the irregular plank ends.
    return points.some(([ax,ay],i)=>{
      const [bx,by]=points[(i+1)%points.length],dx=bx-ax,dy=by-ay;
      const t=Math.max(0,Math.min(1,((x-ax)*dx+(y-ay)*dy)/(dx*dx+dy*dy)));
      return (x-ax-t*dx)**2+(y-ay-t*dy)**2<=clearance**2;
    });
  }
  const positions=[],indices=[],colors=[];
  let seed=714;
  const random=()=>{seed=(Math.imul(seed,1664525)+1013904223)>>>0;return seed/4294967296;};
  const olive=new T.Color(0x40502b),leaves=new T.Color(0x687744),growth=new T.Color(0x879652);
  const bark=new T.Color(0x6f6245);
  function stem(from,to,startRadius,endRadius,tone){
    const dx=to[0]-from[0],dy=to[1]-from[1],dz=to[2]-from[2];
    const horizontal=Math.hypot(dx,dy)||1,length=Math.hypot(dx,dy,dz)||1;
    const ax=-dy/horizontal,ay=dx/horizontal;
    const bx=-ay*dz/length,by=ax*dz/length,bz=Math.hypot(dx,dy)/length;
    const first=positions.length/3,sides=5;
    for(const [point,radius] of [[from,startRadius],[to,endRadius]]){
      for(let k=0;k<sides;k++){
        const a=k*2*Math.PI/sides,c=radius*Math.cos(a),s=radius*Math.sin(a),shade=.78+.26*Math.sin(a+.7)**2;
        positions.push(point[0]+c*ax+s*bx,point[1]+c*ay+s*by,point[2]+s*bz);
        colors.push(tone.r*shade,tone.g*shade,tone.b*shade);
      }
    }
    for(let a=0;a<sides;a++){
      const b=(a+1)%sides;
      indices.push(first+a,first+b,first+a+sides,first+b,first+b+sides,first+a+sides);
    }
  }
  const tiles=new Map();
  function leaf(x,y,z,angle,length,width,tilt,tone){
    const key=Math.floor(x/10)+100*Math.floor(y/10);
    if(!tiles.has(key))tiles.set(key,[]);
    const c=Math.cos(angle),s=Math.sin(angle);
    const axis=new T.Vector3(length*c,length*s,tilt);
    const roll=.40*Math.sin(51*x+17*y);
    const cross=new T.Vector3(-s,c,0).applyAxisAngle(axis.clone().normalize(),roll);
    const normal=new T.Vector3().crossVectors(axis,cross).normalize();
    const arch=length*(.85+.39*Math.sin(angle*13+z));
    const pose=new T.Matrix4().makeBasis(axis,cross.multiplyScalar(width),normal.multiplyScalar(arch));
    tiles.get(key).push([pose.setPosition(x,y,z),tone.multiplyScalar(1.45)]);
  }
  const shrubs=land.userData.chartTerrain.shrubs=[];
  const groves=[[-36,-18],[-35,-13],[-30,-10],[-24,-10],[-18,-10],[-14,-13],[-12,-18],[-16,-21],
    [-31,-21],[-24,-16],[-17,8],[-18,13],[-12,4],[-10,0],[-5,-4],[1,-7],[0,3],[2,18],
    [7,16],[13,13],[18,10],[22,6],[25,-4],[17,-3],[12,-8],[9,-13],[5,-16],[-2,-8],[-7,-18]];
  for(let i=0;i<290;i++){
    const [cx,cy]=groves[i%groves.length],a=random()*Math.PI*2,r=5.4*Math.sqrt(random());
    const x=cx+r*Math.cos(a),y=cy+.76*r*Math.sin(a),z=terrain(x,y);
    if(z<.84)continue;
    const radius=.93+1.09*random(),height=.97+1.93*random();
    // Keep whole shrubs outside the walk, including outer branches and leaves.
    const extent=1.06*radius+.085+.63*(.7+.3*height);
    if(overlapsDeck(center[0]+x,center[1]+y,extent))continue;
    shrubs.push([center[0]+x,center[1]+y,radius]);
    for(let branch=0;branch<10;branch++){
      const az=branch*2.39996+random(),reach=radius*(.52+.54*random());
      const dx=Math.cos(az)*reach,dy=Math.sin(az)*reach;
      const rise=height*(.54+.44*random());
      const branchPoint=u=>[x+dx*u,y+dy*u,z-.027+rise*Math.sin(u*1.62)];
      let previous=branchPoint(0);
      for(let segment=1;segment<=5;segment++){
        const point=branchPoint(segment/5);
        stem(previous,point,.017-.0029*(segment-1),.017-.0029*segment,bark);
        previous=point;
      }
      for(let j=0;j<11;j++){
        const u=.16+.82*(j+.7*random())/11,angle=az+(j%2?1:-1)*(.3+1.48*random());
        const size=(.31+.32*random())*(.7+.3*height);
        const tone=olive.clone().lerp(u>.7?growth:leaves,.26+.62*random());
        // Attach to the same straight segments that are visible up close.
        const segment=Math.floor(5*u),fraction=5*u-segment;
        const base=branchPoint(segment/5).map((value,k)=>value+fraction*(branchPoint((segment+1)/5)[k]-value));
        const length=.02+.065*random();
        const width=size*(.25+.16*random()),tilt=size*(random()-.47);
        leaf(...base,angle,size+length,width,tilt,tone);
      }
    }
  }
  // Root wind-combed grass in irregular clumps on the upper dune.
  const straw=new T.Color(0xb1a361);
  for(let i=0;i<720;i++){
    const x=64*random()-36,y=45*random()-23;
    if(terrain(x,y)<1.1||overlapsDeck(center[0]+x,center[1]+y,.62))continue;
    const color=olive.clone().lerp(straw,random()*.8);
    const height=.13+.24*random();
    for(let j=0;j<54;j++){
      const angle=random()*2*Math.PI,r=.58*Math.sqrt(random());
      const east=x+r*Math.cos(angle),north=y+r*Math.sin(angle),z=terrain(east,north)-.03;
      const h=height*(1.25-r)*(.55+.72*random());
      const dx=Math.cos(angle)*.012,dy=Math.sin(angle)*.012,k=positions.length/3;
      positions.push(east-dx,north-dy,z,east+dx,north+dy,z,east+10*dy+.21*h,north-10*dx,z+h);
      indices.push(k,k+1,k+2);
      for(const shade of [.35,.58,1.25])colors.push(shade*color.r,shade*color.g,shade*color.b);
    }
  }
  const geometry=new T.BufferGeometry();
  geometry.setAttribute('position',new T.Float32BufferAttribute(positions,3));
  geometry.setAttribute('color',new T.Float32BufferAttribute(colors,3));
  geometry.setIndex(indices);geometry.computeVertexNormals();geometry.computeBoundingSphere();
  const mesh=new T.Mesh(geometry,new T.MeshStandardMaterial({vertexColors:true,roughness:.79,side:T.DoubleSide}));
  mesh.name='Coastal scrub';
  land.add(mesh);
  const canopy=scrubCanopy(T,land,tiles);
  return {
    update:canopy.update,
    dispose(){canopy.dispose();mesh.geometry.dispose();mesh.material.dispose();}
  };
}
