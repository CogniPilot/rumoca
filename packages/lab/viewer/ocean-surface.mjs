import {cloudField} from './earth-clouds.mjs';
import * as materials from './generated/earth-materials.mjs';
const {SurveyWaterVertexStage, SurveyWaterFragmentStage, oceanGridRing, boundedLight, cloudTravel} = materials;
import {createOceanSky} from './ocean-sky.mjs';

function receiveSun(T,water,sun){
  const U=water.material.uniforms;
  U.harborDepth={value:null};
  U.harborLight={value:sun?.shadow.matrix??new T.Matrix4()};
  U.shadowTexel={value:0};
  water.onBeforeRender=()=>{
    const map=sun?.castShadow&&sun.shadow.map;
    U.harborDepth.value=map?.texture??null;
    U.shadowTexel.value=map?1/map.width:0;
  };
}

// Nested square grids. Keep the FFT, bow field and all surface probes
// in world coordinates, independent of the tessellation of this mesh.
function waterMesh(T,segments,horizon){
  if(!Number.isSafeInteger(segments)||segments<=0)throw Error('Expected a positive water grid size');
  const rings=[];
  let vertexCount=0,indexCount=0,ring;
  do {
    ring=oceanGridRing(segments,horizon,ring?.cell??0);
    rings.push(ring);
    vertexCount+=ring.vertices;
    indexCount+=ring.indices;
  } while(!ring.last);
  const positions=new Float32Array(3*vertexCount),levels=new Float32Array(2*vertexCount);
  const indices=vertexCount>65535?new Uint32Array(indexCount):new Uint16Array(indexCount);
  const axis=new Float32Array(ring.side),vertices=new Uint32Array(ring.side*ring.side);
  let vertex=0,index=0;
  for(const {side,lower,upper,cell,first,edge,limit} of rings){
    // Both axes use the same lattice. Only its boundary can stretch to the horizon.
    axis[0]=-edge;
    axis[side-1]=edge;
    for(let i=1,v=first;i<side-1;i++,v+=cell)axis[i]=v;
    for(let y=0;y<side;y++)for(let x=0;x<side;x++){
      if(y>lower&&y<upper&&x>lower&&x<upper)continue;
      const k=y*side+x;
      vertices[k]=vertex;
      positions[3*vertex]=axis[x];
      positions[3*vertex+1]=axis[y];
      levels[2*vertex]=cell;
      levels[2*vertex+1]=limit;
      vertex++;
      if(!x||!y||(y>lower&&y<=upper&&x>lower&&x<=upper))continue;
      const a=vertices[k-side-1],b=vertices[k-side],c=vertices[k],d=vertices[k-1];
      indices[index++]=a;indices[index++]=b;indices[index++]=c;
      indices[index++]=a;indices[index++]=c;indices[index++]=d;
    }
  }
  const geometry=new T.BufferGeometry();
  geometry.setAttribute('position',new T.BufferAttribute(positions,3));
  geometry.setAttribute('waterLevel',new T.BufferAttribute(levels,2));
  geometry.setIndex(new T.BufferAttribute(indices,1));
  return geometry;
}

export const oceanSurface={materials,createOceanSky,waterMesh,receiveSun,cloudField};

// Bind surveyed water meshes to the same compiled material that Bevy uses.
export function boundedOcean(T, scene, renderer, sun, profile, signal) {
  const U = {
    sunDir: {value:new T.Vector3()}, moonDir: {value:new T.Vector3()},
    storm: {value:0}, tm: {value:0},
    cloudTravel: {value:new T.Vector2()}, lightning: {value:new T.Vector2()},
    waterWind: {value:new T.Vector2(profile.wind, 0)},
  };
  function setLight(x,y,z,yUp) {
    const light = boundedLight(x,y,z,yUp);
    U.sunDir.value.set(light.sunE,light.sunN,light.sunU);
    U.moonDir.value.set(light.moonE,light.moonN,light.moonU);
  }
  setLight(...sun,0);
  const sky = createOceanSky(T, scene, U, {cloudField, materials, radius:400, yUp:true});
  U.oceanDetail.value = 2;
  const surface = new T.ShaderMaterial({
    name:'Water', uniforms:U, side:T.DoubleSide, transparent:true, toneMapped:false,
    vertexShader:SurveyWaterVertexStage,
    fragmentShader:SurveyWaterFragmentStage,
  });
  surface.forceSinglePass = true;
  signal.addEventListener('abort', () => {sky.dispose(); surface.dispose();}, {once:true});

  return {
    apply(root) {
      root.traverse(mesh => {
        if (mesh.material?.name === 'Water') mesh.material = surface;
      });
    },
    setWeather(wind, sun, detail, earth) {
      if (earth) {
        sky.dome.visible = false;
        if (earth.astronomy?.skyMap) U.skyMap.value = earth.astronomy.skyMap.value;
      }
      const weather = earth?.weather;
      U.waterWind.value.set(weather?.east ?? wind, weather?.north ?? 0);
      U.oceanDetail.value = detail;
      setLight(sun.x,sun.y,sun.z,1);
    },
    draw(camera, time) {
      U.tm.value = time;
      if (!sky.dome.visible) return;
      sky.dome.position.copy(camera.position);
      const {dx,dy} = cloudTravel(U.waterWind.value.x,U.waterWind.value.y,time);
      U.cloudTravel.value.set(dx,dy);
      sky.updateSky(renderer,time,'bounded-water/' + U.sunDir.value.z.toFixed(2) + '/' + U.oceanDetail.value);
    },
  };
}
