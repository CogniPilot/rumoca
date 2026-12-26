import {loadFmuIndex,openFmuSession} from './fmu-session.mjs';

import {Float32BufferAttribute,Vector3} from './vendor/three.module.mjs';

const channels=117;
let assets;
async function resources(){
  const base=new URL('actor-surface/',import.meta.url);
  const manifest=await (await fetch(new URL('manifest.json',base))).json();
  const index=await loadFmuIndex(new URL(manifest.index,base),manifest.sha256);
  return {base,index};
}
const cells=(name,n)=>Array.from({length:n},(_,i)=>name+'['+(i+1)+']');

export async function fitSurfaces(meshes,profile,directions){
  const {base,index}=await (assets??=resources().catch(e=>{assets=undefined;throw e;}));
  const sim=await openFmuSession({base,index});
  try{
    const morph=profile.weights.some(w=>w!==0);
    const names=[...cells('point',3),...cells('normal',3)];
    if(morph)for(let i=1;i<=channels;i++)for(let j=1;j<=3;j++)names.push('directions['+i+','+j+']');
    const input=sim.bind_inputs(JSON.stringify(names)),out=sim.bind_outputs(JSON.stringify([...cells('fitted',3),'clothingDepth','stubble']));
    const values=new Float64Array(names.length);
    const inputs=sim.bind_inputs(JSON.stringify([...cells('identity',45),...cells('expression',72),'build','jaw','nose','hips','outfit']));
    sim.write_bound(inputs,Float64Array.from([...profile.weights,...profile.proportions,profile.look[1]]));
    function samplePoint(x,y,z,nx,ny,nz,anchor){
      values.set([x,y,z,nx,ny,nz]);
      if(morph){
        const offset=anchor*channels*3;
        values.set(directions.subarray(offset,offset+channels*3),6);
      }
      sim.write_bound(input,values);
      sim.step(.0001);
      return sim.read_bound(out);
    }
    for(const mesh of meshes){
      const geo=mesh.geometry,positions=geo.attributes.position;
      geo.computeVertexNormals();
      const normals=geo.attributes.normal,anchor=geo.attributes._anchor;
      const garment=mesh.material.name.startsWith('clothing_') && mesh.material.name!=='clothing_shoes';
      sim.set_inputs(JSON.stringify([['ease',garment?profile.ease:0],['archBrows',mesh.material.name==='Eyebrows' && profile.look[7]===2?1:0]]));
      const shade=mesh.material.name==='Skin' && profile.look[8]===2?new Float32Array(positions.count*3):null;
      const covered=new Uint8Array(positions.count);
      for(let i=0;i<positions.count;i++){
        const sample=samplePoint(positions.getX(i),positions.getY(i),positions.getZ(i),
          normals.getX(i),normals.getY(i),normals.getZ(i),anchor.getX(i));
        positions.setXYZ(i,sample[0],sample[1],sample[2]);
        covered[i]=sample[3]>0;
        if(shade)shade.fill(1-.58*sample[4],i*3,i*3+3);
      }
      if(shade){
        geo.setAttribute('color',new Float32BufferAttribute(shade,3));
        mesh.material.vertexColors=true;
      }
      if(mesh.material.name==='Skin'){
        const triangles=[],indices=geo.index.array;
        for(let i=0;i<indices.length;i+=3){
          if(!covered[indices[i]] || !covered[indices[i+1]] || !covered[indices[i+2]])
            triangles.push(indices[i],indices[i+1],indices[i+2]);
        }
        geo.setIndex(triangles);
      }
      geo.computeVertexNormals();
      geo.computeBoundingBox();
      geo.computeBoundingSphere();
      mesh.material.flatShading=false;
      mesh.material.needsUpdate=true;
    }
    // Fit the skeleton in the same bind space before sampling any animation.
    sim.set_inputs(JSON.stringify([['ease',0],['archBrows',0]]));
    const skeletons=new Set(meshes.map(mesh=>mesh.skeleton));
    const fitted=new Map();
    for(const skeleton of skeletons){
      for(const bone of skeleton.bones){
        if(fitted.has(bone))continue;
        const p=bone.getWorldPosition(new Vector3());
        const q=samplePoint(p.x,p.y,p.z,0,0,0,bone.userData.anchor);
        fitted.set(bone,new Vector3(q[0],q[1],q[2]));
      }
    }
    for(const [bone,point] of fitted){
      bone.position.copy(point);
      if(fitted.has(bone.parent))bone.position.sub(fitted.get(bone.parent));
    }
    for(const skeleton of skeletons){
      for(const bone of skeleton.bones)bone.updateWorldMatrix(true,false);
      skeleton.calculateInverses();
    }
  } finally {sim.free();}
}
