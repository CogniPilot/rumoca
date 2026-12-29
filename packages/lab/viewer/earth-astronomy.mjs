import {starExposure} from './generated/scene-projections.mjs';

export function mountAstronomy(T,U) {
  const stars=T ? new T.Texture() : {image:null};
  const catalog=T && new T.DataTexture(new Float32Array(4),1,1,T.RGBAFormat,T.FloatType);
  const planets=T && Array.from({length:7},()=>new T.Vector4(0,0,0,0));
  Object.assign(U,{
    starHaze:{value:0},starAtlas:{value:stars},starAltitude:{value:0},
    skyClock:{value:0},haveStars:{value:false},
  });
  if (T) {
    catalog.needsUpdate=true;
    stars.wrapS=T.RepeatWrapping;
    stars.flipY=false;
    stars.colorSpace=T.NoColorSpace;
    Object.assign(U,{
      starCatalog:{value:catalog},haveCatalog:{value:false},
      earthToCatalog:{value:new T.Matrix3()},planetDirections:{value:planets},
    });
  }
  let loader;
  function loadStars(redraw) {
    if(loader)return;
    loader=new Image();
    loader.decoding='async';
    loader.onload=()=>{
      stars.image=loader;
      if(T)stars.needsUpdate=true;
      U.haveStars.value=true;
      redraw?.();
    };
    loader.onerror=()=>console.warn('Star atlas unavailable.');
    loader.src=new URL('./assets/astronomy/starmap.png',import.meta.url).href;
  }
  function update(sample,time,height,redraw) {
    if(!sample?.rotation)return;
    const exposure=starExposure(U.sunDir.value.z,sample.opticalRange??24000,time);
    if (exposure.loadStars) loadStars(redraw);
    U.starHaze.value=exposure.haze;
    U.starAltitude.value=height;
    U.skyClock.value=exposure.clock;
    if(!T)return;
    if (sample.catalog && catalog.image !== sample.catalog) {
      catalog.dispose();
      catalog.image=sample.catalog;
      catalog.needsUpdate=true;
      U.haveCatalog.value=true;
    }
    // Rows of catalogToEnu are the columns of its inverse.
    U.earthToCatalog.value.fromArray(sample.rotation);
    for(let i=0;i<planets.length;i++)planets[i].fromArray(sample.planets,i*4);
  }
  function dispose() {
    if(loader)loader.onload=loader.onerror=null;
    stars.dispose?.();
    catalog?.dispose();
  }
  return {update,dispose};
}
