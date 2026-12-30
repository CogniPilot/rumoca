import {worldChart} from '../../chart-imagery.mjs';
import {cameraFeed, chartHeading, ChartBearing, surfaces} from '../../gui-f16-deck.mjs';
import {style} from '../../gui-charts.mjs';
import {sceneKit as T,sceneToEnu} from '../../frames.mjs';
import {requestAdapter} from '../../frame-queue.mjs';
import {displayPass} from '../../modelica-textures.mjs';
import {sceneAtmosphere} from '../../modelica-earth.mjs';
import {panelMeshes} from './flight-panel.mjs';

function surface(root,{mesh:name,width,height,transparent},signal) {
  const mesh=root.getObjectByName(name);
  if(!mesh?.geometry.attributes.uv)return;
  const canvas=Object.assign(document.createElement('canvas'),{width,height});
  const texture=new T.CanvasTexture(canvas);
  const raw=new T.DataTexture(null,width,height);
  for(const map of [raw,texture]){
    map.userData.instrument=true;
    map.colorSpace=T.SRGBColorSpace;
    map.flipY=false;
    map.generateMipmaps=true;
    map.minFilter=T.LinearMipmapLinearFilter;
    map.magFilter=T.LinearFilter;
    map.anisotropy=4;
  }
  const material=new T.MeshBasicMaterial({
    map:texture,transparent,depthWrite:!transparent,toneMapped:false,side:T.DoubleSide,
  });
  const saved={material:mesh.material,castShadow:mesh.castShadow,visible:mesh.visible,renderOrder:mesh.renderOrder};
  mesh.material=material;
  mesh.castShadow=false;
  mesh.visible=false;
  if(transparent)mesh.renderOrder=8;
  signal.addEventListener('abort',()=>{
    Object.assign(mesh,saved);material.dispose();texture.dispose();raw.dispose();
  },{once:true});
  return {mesh,canvas,texture,raw};
}

// Canvas texture consumers can sample the same display pass through browser
// image transfer. The viewport keeps ownership of any device it lends us.
function displayOutput(viewport,screens,signal,redraw) {
  let borrowed, canvasPass, pending;
  async function open() {
    const targets=new Map();
    let owned;
    function close() {
      signal.removeEventListener('abort',close);
      for(const target of targets.values())target.unconfigure();
      targets.clear();
      owned?.destroy();
      owned=undefined;
      canvasPass=undefined;
    }
    const source=borrowed;
    try {
      let pass=source;
      if(!pass) {
        const adapter=await requestAdapter();
        if(!adapter || signal.aborted)return;
        owned=await adapter.requestDevice();
        signal.throwIfAborted();
        pass=await displayPass(owned,signal);
      }
      signal.throwIfAborted();
      const {device}=pass;
      for(const screen of screens) {
        if(!screen)continue;
        const target=screen.canvas.cloneNode().getContext('webgpu');
        if(!target)throw Error('No GPU canvas for cockpit displays');
        target.configure({device,format:'rgba8unorm',alphaMode:'premultiplied',
          usage:GPUTextureUsage.RENDER_ATTACHMENT|GPUTextureUsage.COPY_DST|GPUTextureUsage.COPY_SRC});
        targets.set(screen.texture,target);
      }
      canvasPass={device,overlay:pass.overlay,flush:pass.flush,paint(map,bytes,background){
        const target=targets.get(map);
        map.image=target.canvas;
        pass.paint(map,bytes,background,target);
      }};
      signal.addEventListener('abort',close,{once:true});
      device.lost.then(()=>{
        if(signal.aborted)return;
        close();
        redraw?.();
      });
    } catch(error) {
      close();
      if(!signal.aborted)console.warn('Using software cockpit displays',error);
    } finally {
      pending=false;
      if(!source && !signal.aborted)redraw?.();
    }
  }
  return ()=>{
    if(viewport?.selected) {
      if(viewport.displays)borrowed=viewport.displays;
      return viewport.displays ?? (viewport.presented ? undefined : null);
    }
    if(pending===undefined && (borrowed || navigator.gpu)) {
      pending=true;
      void open();
    }
    return pending ? null : canvasPass;
  };
}

function tintVideo(paint,source,left,top,pixels,gain,contrast) {
  paint.save();
  paint.filter='grayscale(1) brightness('+gain+') contrast('+contrast+')';
  paint.drawImage(source,left,top,pixels,pixels,0,0,paint.canvas.width,paint.canvas.height);
  paint.filter='none';
  paint.globalCompositeOperation='multiply';
  paint.fillStyle='#4cda7d';
  paint.fillRect(0,0,paint.canvas.width,paint.canvas.height);
  paint.restore();
}

// A dedicated offscreen lens preserves the pilot viewport, including when
// the pilot is looking sideways or the primary viewport is ray traced.
function nativeVideo(scene,nose,capture,signal) {
  const source=document.createElement('canvas');
  let render, loading;
  return (gain,contrast)=>{
    loading ??= import('../../modelica-raster.mjs')
      .then(({createModelicaRaster})=>createModelicaRaster(source,{signal}))
      .then(view=>{
        if(signal.aborted)return;
        view.resizePixels(capture.width,capture.height);
        render=view;
      }).catch(error=>{if(!signal.aborted)console.error('Nose camera',error);});
    if(!render)return;
    const frame=sceneAtmosphere(scene) ?? {yUp:true,sun:scene.userData.cloudLight?.sun};
    render.render(scene,nose,frame);
    tintVideo(capture.getContext('2d'),source,0,0,source.width,gain,contrast);
  };
}

function capturePanel(renderer,scene,nose,paint,gain,contrast) {
  const source = renderer.domElement;
  const pixels = Math.min(cameraFeed.pixels, source.width, source.height);
  const size = pixels / renderer.getPixelRatio();
  const viewport = renderer.getViewport(new T.Vector4());
  const crop = renderer.getScissor(new T.Vector4());
  const clipped = renderer.getScissorTest();
  renderer.setViewport(0,0,size,size);
  renderer.setScissor(0,0,size,size);
  renderer.setScissorTest(true);
  try {
    renderer.render(scene,nose);
    tintVideo(paint,source,0,source.height-pixels,pixels,gain,contrast);
  } finally {
    renderer.setViewport(viewport);
    renderer.setScissor(crop);
    renderer.setScissorTest(clipped);
  }
}

function forwardCamera(scene,aircraft,renderer,screens,signal,quality,layer){
  const {pixels,fov,nearPlane,farPlane,periodMs,slowPeriodMs,forward,depression}=cameraFeed;
  const capture=document.createElement('canvas');
  capture.width=capture.height=pixels;
  const nose=new T.PerspectiveCamera(fov,1,nearPlane,farPlane);
  const drawNative=T.native && nativeVideo(scene,nose,capture,signal);
  const lenses=new WeakMap();
  function sensor(device) {
    if(lenses.has(device))return lenses.get(device);
    const texture=device.createTexture({size:[pixels,pixels],format:navigator.gpu.getPreferredCanvasFormat(),
      usage:GPUTextureUsage.RENDER_ATTACHMENT|GPUTextureUsage.TEXTURE_BINDING|GPUTextureUsage.COPY_SRC});
    const output={device,texture};
    lenses.set(device,output);
    signal.addEventListener('abort',()=>texture.destroy(),{once:true});
    import('../../modelica-raster.mjs')
      .then(({createModelicaRaster})=>createModelicaRaster({width:0,height:0},{signal,output}))
      .then(view=>{
        if(signal.aborted)return;
        view.resizePixels(pixels,pixels);
        output.view=view;
      }).catch(error=>{if(!signal.aborted)console.error('Nose camera',error);});
    return output;
  }
  let last=-Number.MAX_SAFE_INTEGER,lastMode;
  return (runtime,now,gain,contrast,device)=>{
    const camera=device && sensor(device);
    const [due,yaw,pitch]=runtime.displayCamera(now,last,lastMode!==device,
      quality.value==='low',periodMs,slowPeriodMs,depression);
    if(!due)return camera?.texture??capture;
    lastMode=device;
    last=now;
    aircraft.localToWorld(nose.position.set(forward,0,0));
    nose.layers.set(layer);
    aircraft.getWorldQuaternion(nose.quaternion);
    nose.rotateY(yaw);
    nose.rotateX(pitch);
    const visible=screens.map(s=>s.mesh.visible);
    screens.forEach(s=>s.mesh.visible=false);
    try{
      if(camera){
        camera.view?.render(scene,nose,sceneAtmosphere(scene)??{yUp:true,sun:scene.userData.cloudLight?.sun});
        return camera.texture;
      }
      if(drawNative)drawNative(gain,contrast);
      else capturePanel(renderer,scene,nose,capture.getContext('2d'),gain,contrast);
    }finally{
      screens.forEach((s,i)=>s.mesh.visible=visible[i]);
    }
    return capture;
  };
}

function drawChart(paint,{images,turn:[c,s],shade,labels}){
  const {width,height}=paint.canvas;
  paint.fillStyle='#'+style.water;
  paint.fillRect(0,0,width,height);
  paint.save();
  paint.scale(width,height);
  paint.translate(.5,.5);
  paint.transform(c,s,-s,c,0,0);
  paint.translate(-.5,-.5);
  for(const {image,rect} of images)paint.drawImage(image,...rect);
  paint.restore();
  paint.fillStyle='rgba('+shade.join(',')+')';
  paint.fillRect(0,0,width,height);
  if(labels)paint.drawImage(labels,0,0);
}

export function mountCockpitDisplays(visual, aircraft, instrument, signal, scene, renderer, quality, {world,redraw,layer=9,viewport,district}={}) {
  const parts=panelMeshes(visual,signal);
  let compositor, evaluator, dirty=true;
  const {flightMap,frame}=district??{};
  const charts=new Set();
  const credit=flightMap?.credit();
  if(credit){
    credit.className='planet-credit chart-credit';
    credit.hidden=true;
    document.querySelector('main').append(credit);
    signal.addEventListener('abort',()=>credit.remove(),{once:true});
  }
  function read(name) {
    const value=instrument(name);
    if(name!==chartHeading || !frame?.angle || !Number.isFinite(value))return value;
    return ChartBearing({heading:value,course:frame.angle}).bearing;
  }
  function hide(index) {
    if(!charts.delete(index))return;
    flightMap.cockpit(false,0,0,0,index);
    if(!charts.size)credit.hidden=true;
  }
  const hideCharts=()=>charts.forEach(hide);
  signal.addEventListener('abort',hideCharts,{once:true});
  function chart(api,index,{radius,angle},canvas){
    const images=[];
    const [east,north]=sceneToEnu(position);
    const [c,s,extent,r,g,b,...shade]=api.runtime.displayChart(angle,radius,parseInt(style.water,16));
    if(flightMap){
      // The live map already turned its tiles and thresholds together. The
      // deck draws its compass, ownship and contacts over this one image.
      charts.add(index);
      credit.hidden=false;
      const tile=flightMap.cockpit(true,radius,angle,extent,index);
      if(tile?.canvas)images.push({image:tile.canvas,revision:tile.revision,rect:[0,0,1,1]});
      return {images,turn:[1,0],shade,clearValue:[r,g,b,1]};
    }
    const project=([e,n])=>api.runtime.displayPoint(e,n,east,north,radius);
    region?.draw([east,north],extent,extent,0,project,(image,rect)=>images.push({image,rect}));
    const labels=api.chart(world?.environment??world?.model,east,north,radius,angle,canvas);
    return {images,turn:[c,s],shade,labels,clearValue:[r,g,b,1]};
  }
  const screens=surfaces.map(spec=>surface(visual,spec,signal));
  const output=displayOutput(viewport,screens,signal,redraw);
  const consoles=screens.slice(4);
  const region=world && !flightMap && worldChart(world,signal,redraw);
  const video=forwardCamera(scene,aircraft,renderer,screens.slice(1,3).filter(Boolean),signal,quality,layer);
  const {width,height}=surfaces[1];
  let overlay;
  const position=new T.Vector3(),center=new T.Vector3();
  let paintedAt=-Number.MAX_SAFE_INTEGER,instrumentsAt=paintedAt,state;

  function draw(camera,api,hover,pressed,webgl,changed) {
    if(api!==evaluator){
      hideCharts();
      evaluator=api;
      state=undefined;
      dirty=true;
    }
    if(!api)return;
    const now=performance.now();
    const next=output();
    // An input or target change stays pending until a full panel submission.
    dirty ||= changed || next!==compositor;
    compositor=next;
    if(next?.ready?.()===false)return state;
    const eye=aircraft.worldToLocal(center.copy(camera.position));
    const [active,due,all]=api.runtime.displayFrame([eye.x,eye.y,eye.z,
      Number(Number.isFinite(read(chartHeading))),read('crashTime'),Number(!!compositor),
      Number(!!dirty),now,paintedAt,instrumentsAt]);
    for (const screen of screens)if(screen)screen.mesh.visible=!!active;
    if(!active){hideCharts();dirty=true;state=undefined;return;}
    if(!due || compositor===null)return state;
    paintedAt=now;
    const [east,north]=sceneToEnu(aircraft.getWorldPosition(position));
    const charted=region?.runways?.length;
    const values=api.update(hover,pressed,charted?east:0,charted?north:0,all,dirty);
    const {distance}=values;
    parts.apply(values.lamps,webgl);
    state=values.state;
    const {gain,contrast}=state;
    for(const [i,screen] of screens.entries()) {
      if(!screen)continue;
      const {canvas,texture,mesh,raw}=screen;
      const layer=state.layers[i];
      if(!layer.paint)continue;
      if(!layer.radius)hide(i);
      const level=layer.brightness;
      mesh.material.color.setRGB(level,level,level);
      texture.image=canvas;
      if(compositor){
        let backdrop;
        if(layer.radius)backdrop=chart(api,i,layer);
        if(layer.video)backdrop={video:video(api.runtime,now,gain,contrast,compositor.device),gain,contrast};
        compositor.paint(texture,api.displayList(i,distance),backdrop);
        mesh.material.map=texture;
        texture.needsUpdate=true;
        continue;
      }
      delete texture.image.display;
      // Each surface owns a separate WASM RGBA buffer. Send it to the
      // texture queue directly unless it needs a chart or camera backdrop.
      if(!layer.radius && !layer.video) {
        raw.image=api.pixels(i,distance,canvas.width,canvas.height);
        raw.needsUpdate=true;
        mesh.material.map=raw;
        continue;
      }
      const paint=canvas.getContext('2d',{willReadFrequently:!!T.native});
      overlay??=Object.assign(document.createElement('canvas'),{width,height}).getContext('2d',{willReadFrequently:!!T.native});
      if(layer.radius){
        drawChart(paint,chart(api,i,layer,overlay));
      }else{
        const source=video(api.runtime,now,gain,contrast);
        paint.drawImage(source,0,0,paint.canvas.width,paint.canvas.height);
      }
      api.paint(i,distance,overlay);
      paint.drawImage(overlay.canvas,0,0);
      mesh.material.map=texture;
      texture.needsUpdate=true;
    }
    compositor?.flush();
    if(all){instrumentsAt=now;dirty=false;}
    return state;
  }
  return {draw,read,parts,consoles,displayPass:output};
}
