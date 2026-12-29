import {bindFlagFabric} from './generated/earth-materials.mjs';

export function flagFabric(T,loader=new T.TextureLoader()){
  const load=name=>loader.load(new URL('./assets/'+name+'.webp',import.meta.url).href);
  const cloth=load('committee-ripstop'),surface=load('committee-ripstop-surface');
  cloth.colorSpace=T.SRGBColorSpace;
  cloth.anisotropy=surface.anisotropy=4;
  // The linear surface map packs weave height, roughness and eyelet metalness.
  const fabric=new T.MeshPhysicalMaterial({
    map:cloth,bumpMap:surface,bumpScale:.0024,roughnessMap:surface,metalnessMap:surface,
    metalness:1,roughness:1,sheen:.65,sheenColor:0xffbd82,sheenRoughness:.75,side:T.DoubleSide
  });
  fabric.onBeforeCompile=bindFlagFabric;
  return fabric;
}

// The race system publishes the cloth in ENU axes about its moving hoist.
export function committeeCloth(T,boat,material,mastX){
  const nx=8,ny=6,stride=nx+1;
  const geometry=new T.PlaneGeometry(.98,.72,nx,ny),vertices=geometry.attributes.position;
  geometry.boundingSphere=new T.Sphere(new T.Vector3(),1.5);
  const flag=new T.Mesh(geometry,material);
  flag.position.set(mastX,0,3.60);
  flag.name='Committee wind flag';
  boat.add(flag);
  const boundary=[];
  for(let i=0;i<vertices.count;i++){
    const x=i%stride,y=Math.floor(i/stride);
    if(x&&(!y||y===ny))boundary.push(i-1,i);
    if(y&&(!x||x===nx))boundary.push(i-stride,i);
  }
  const outline=new Float32Array(boundary.length*3);
  const wind=new T.Vector2();
  function updateFlag(race,sampleWind){
    if(race.has('flag.vertex')){
      flag.quaternion.copy(boat.quaternion).invert();
      vertices.array.set(race.get('flag.vertex'));
    }else{
      // Older runtime bundles have no cloth state. Use a simple wind vane.
      sampleWind(boat.position.x,boat.position.y,wind);
      flag.rotation.z=Math.atan2(wind.y,wind.x)-boat.rotation.z;
      const uv=geometry.attributes.uv;
      for(let i=0;i<vertices.count;i++)vertices.setXYZ(i,.98*uv.getX(i),0,.72*(uv.getY(i)-.5));
    }
    vertices.needsUpdate=true;
    geometry.computeVertexNormals();
  }
  function flagOutline(){
    for(let i=0;i<boundary.length;i++){
      const index=3*boundary[i];
      for(let j=0;j<3;j++)outline[3*i+j]=vertices.array[index+j];
    }
    return outline;
  }
  return {flag,updateFlag,flagOutline};
}
