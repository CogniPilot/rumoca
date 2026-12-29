import {abyssPlaque} from './abyss-plaque.mjs';

import {
  caveSurvey,caveShell,caveTip,caveRock,caveFace,caveColumn,caveCeiling,caveTexture,caveVisibility
} from './generated/scene-projections.mjs';

const {rings,arcs,...sites}=caveSurvey;
for(const value of Object.values(sites))if(Array.isArray(value))Object.freeze(value);
export const abyssCave=Object.freeze(sites);

// Roof and passage share one shell for appearance, narrow-phase contact and acoustic rasterization.
export function caveSurface(bed) {
  const positions=[],indices=[],colors=[],passage=[];
  function vertex(x,y,probeY,rise,tint,exterior,cap=0) {
    const rock=caveRock(bed.height(x,probeY),rise,tint,exterior,cap);
    positions.push(x,y,rock.altitude);
    colors.push(rock.red,rock.green,rock.blue);
    return positions.length/3-1;
  }
  function panel(a,b,c,d) {indices.push(a,b,c,a,c,d);}
  const inside=[],outside=[];
  for(const [k,ring] of rings.entries()) {
    const inner=[],outer=[];
    for(let j=0;j<=arcs;j++) {
      const v=caveShell(k,j,arcs,rings.length-1,...ring);
      inner.push(vertex(v.xi,v.yi,v.probeY,v.zi,v.innerTint,0));
      outer.push(vertex(v.xo,v.yo,v.yo,v.zo,v.outerTint,1));
    }
    inside.push(inner);outside.push(outer);
    if(k) {
      for(let j=0;j<arcs;j++) {
        panel(inside[k-1][j],inner[j],inner[j+1],inside[k-1][j+1]);
        passage.push(...indices.slice(-6));
        panel(outside[k-1][j],outside[k-1][j+1],outer[j+1],outer[j]);
      }
      panel(inside[k-1][0],outside[k-1][0],outer[0],inner[0]);
      panel(inside[k-1][arcs],inner[arcs],outer[arcs],outside[k-1][arcs]);
    }
  }
  for(let j=0;j<arcs;j++)panel(inside[0][j],inside[0][j+1],outside[0][j+1],outside[0][j]);
  // Close the far end behind the bend, including the buried underside of its cap.
  const n=rings.length-1,[x,y,,,,bend]=rings[n],tips=[];
  for(const [exterior,row] of [inside[n],outside[n]].entries()) {
    const {east,north,tint}=caveTip(x,y,bend,exterior);
    const tip=vertex(east,north,north,0,tint,exterior,1);
    tips.push(tip);
    for(let j=0;j<arcs;j++){
      indices.push(row[j],row[j+1],tip);
      if(row===inside[n])passage.push(row[j],row[j+1],tip);
    }
  }
  panel(inside[n][0],tips[0],tips[1],outside[n][0]);
  panel(outside[n][arcs],tips[1],tips[0],inside[n][arcs]);
  return {positions,indices,colors,passage};
}

// Vertical clearance in the surveyed passage. Index the actual interior triangles
// by 1 m square so a strike can check nearby rock without querying the whole scene.
export function caveWaterColumn(bed){
  const {positions,passage}=caveSurface(bed),columns=new Map();
  for(let i=0;i<passage.length;i+=3){
    const [a,b,c]=passage.slice(i,i+3).map(id=>positions.slice(3*id,3*id+3));
    const t=caveFace(...a,...b,...c);
    if(!t.inverse)continue;
    const tri=[...a,t.ux,t.uy,t.uz,t.vx,t.vy,t.vz,t.inverse];
    for(let x=t.x0;x<=t.x1;x++)for(let y=t.y0;y<=t.y1;y++){
      const {cell}=caveColumn(x,y);
      if(!columns.has(cell))columns.set(cell,[]);
      columns.get(cell).push(tri);
    }
  }
  return function ceiling(x,y){
    let z=Infinity;
    for(const tri of columns.get(caveColumn(x,y).cell)??[]){
      const {hit,height}=caveCeiling(x,y,...tri);
      if(hit && height<z)z=height;
    }
    return z===Infinity?-Infinity:z;
  };
}

export function abyssCaveScenery(T,parent,bed) {
  const {positions,indices,colors}=caveSurface(bed);
  const indexed=new T.BufferGeometry();
  indexed.setAttribute('position',new T.Float32BufferAttribute(positions,3));
  indexed.setAttribute('color',new T.Float32BufferAttribute(colors,3));indexed.setIndex(indices);
  indexed.computeVertexNormals();
  const geom=indexed.toNonIndexed();indexed.dispose();
  // Project each triangle onto its widest coordinate plane so ceilings and sides retain the same stone grain.
  const xyz=geom.getAttribute('position'),uv=[],a=new T.Vector3(),b=new T.Vector3(),c=new T.Vector3();
  for(let i=0;i<xyz.count;i+=3) {
    a.fromBufferAttribute(xyz,i);b.fromBufferAttribute(xyz,i+1);c.fromBufferAttribute(xyz,i+2);
    const n=b.sub(a).cross(c.sub(a));
    for(let j=i;j<i+3;j++) {
      const {u,v}=caveTexture(xyz.getX(j),xyz.getY(j),xyz.getZ(j),n.x,n.y,n.z);
      uv.push(u,v);
    }
  }
  geom.setAttribute('uv',new T.Float32BufferAttribute(uv,2));geom.computeBoundingSphere();
  const loader=new T.TextureLoader();
  const textures=['albedo','surface'].map(kind=>{
    const url=new URL('./assets/subsea/reef-rubble-'+kind+'.webp',import.meta.url);
    url.search=new URL(import.meta.url).search;
    const map=loader.load(url.href);
    map.wrapS=map.wrapT=T.RepeatWrapping;
    if(kind==='albedo')map.colorSpace=T.SRGBColorSpace;
    return map;
  });
  const mat=new T.MeshStandardMaterial({vertexColors:true,side:T.DoubleSide,map:textures[0],roughnessMap:textures[1],
    bumpMap:textures[1],bumpScale:.032,roughness:1,color:0x758181});
  const mesh=new T.Mesh(geom,mat);mesh.name='Abyss rock cave';parent.add(mesh);
  mesh.visible=false;
  const plaque=abyssPlaque(T,parent,bed,textures);
  return {update(eye){plaque.update(eye);mesh.visible=!!caveVisibility(eye.x,eye.y,eye.z).visible;},
    dispose(){plaque.dispose();mesh.removeFromParent();geom.dispose();mat.dispose();for(const t of textures)t.dispose();}};
}
