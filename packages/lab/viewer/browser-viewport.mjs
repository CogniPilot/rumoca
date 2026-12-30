import {defaultRenderer,rendererMenu,setRenderer} from './renderer-choice.mjs';
import {sceneKit, useThree, loadThree} from './frames.mjs';
import {labRuntime} from './modelica-gltf.mjs';

export function createBrowserViewport(base, select, address, signal, {
  ocean = false, up = [0, 1, 0], preferThree = false,
} = {}) {
  const modelicaDefault = document.body.dataset[ocean ? 'modelicaOcean' : 'modelicaRenderer'] === 'true';
  rendererMenu(select, address, !preferThree && modelicaDefault ? 'modelica' : defaultRenderer());
  if (document.body.hasAttribute('data-core-only')) {
    if (select.value === 'bevy') select.value = 'modelica';
    select.querySelector('option[value="bevy"]')?.remove();
  }
  select.closest('label').hidden = false;

  const canvas = document.createElement('canvas');
  canvas.style.cssText = 'position:fixed;inset:0;width:100%;height:100%;pointer-events:none';
  canvas.setAttribute('aria-hidden', 'true');
  const rayCanvas = canvas.cloneNode();
  const status = document.createElement('output');
  status.className = 'hud-panel renderer-status';
  status.setAttribute('aria-live', 'polite');
  base.after(canvas, status);
  canvas.after(rayCanvas);

  const engines = {
    modelica: {name: 'Modelica', dataset: ocean ? 'modelica-ocean-webgpu' : 'modelica-webgpu'},
    ray: {name: 'Modelica ray tracing', dataset: ocean ? 'modelica-ocean-ray' : 'modelica-ray'},
    bevy: {name: 'Bevy', dataset: 'bevy-webgpu'},
  };
  let projection;
  const selected = () => engines[select.value];
  const activeBackend = () => {
    if (!selected()) return 'three';
    return select.value === 'ray' ? 'modelica' : select.value;
  };
  const isPresented = entry => Boolean(entry?.renderer && (entry.renderer.presented ?? true));
  let presented, cover = 0;
  function updateView() {
    const entry = selected();
    presented = isPresented(entry);
    base.style.opacity = presented && entry !== engines.three && !cover ? '0' : '';
    canvas.style.opacity = rayCanvas.style.opacity = cover ? String(1 - cover) : '';
    canvas.hidden = entry !== engines.modelica || !presented;
    rayCanvas.hidden = entry !== engines.ray || !presented;
    engines.bevy.renderer?.setVisible(entry === engines.bevy);
    status.hidden = !entry || presented;
    status.textContent = entry?.error ? entry.name + (navigator.gpu ? ' renderer unavailable.' : ' needs WebGPU.')+ ' Choose another renderer in Settings.' :
      entry && !presented ? 'Starting ' + entry.name + ' renderer…' : '';
    if (!entry) document.body.dataset.renderer = 'three';
    else if (!presented) document.body.dataset.renderer = select.value + (entry.error ? '-error' : '-loading');
    else document.body.dataset.renderer = entry.dataset;
  }

  signal.addEventListener('abort', () => {
    canvas.remove();
    rayCanvas.remove();
    status.remove();
    base.style.opacity = '';
  }, {once: true});

  function fail(entry, cause) {
    if (signal.aborted) return;
    console.warn(entry.name + ' viewport unavailable:', cause);
    entry.renderer?.setVisible?.(false);
    entry.renderer = undefined;
    entry.error = cause;
    updateView();
  }

  let waterView;
  async function prepareWater() {
    if (ocean && up[1] === 1 && !waterView) {
      const [{placedWaterView}, {waterEyeHeight}] = await Promise.all([import('./modelica-wave-field.mjs'), labRuntime()]);
      waterView = placedWaterView(sceneKit, waterEyeHeight);
    }
  }
  const axes = ocean ? [0, 0, 1] : up;
  const open = {
    modelica: () => import('./modelica-raster.mjs').then(({createModelicaRaster}) =>
      createModelicaRaster(canvas, {up:axes, ocean, signal, sampleCount: ocean && address.searchParams.get('msaa') !== '0' ? 4 : 1})),
    ray: () => import('./modelica-rays.mjs').then(({createModelicaRayViewport}) =>
      createModelicaRayViewport(rayCanvas, signal, {ocean})),
    bevy: () => import('./browser-bevy-viewport.mjs').then(({createBrowserBevyViewport}) => createBrowserBevyViewport(base, signal)),
  };
  function selectRenderer() {
    const entry = selected();
    if (!entry || entry.renderer || entry.pending) return updateView();
    entry.error = undefined;
    updateView();
    if (entry !== engines.three && !navigator.gpu) {
      fail(entry, 'This browser does not expose WebGPU.');
      return;
    }
    entry.pending = Promise.all([open[select.value](), entry === engines.three || prepareWater()]).then(([result]) => {
      if (signal.aborted) return;
      entry.renderer = result;
      projection?.redraw();
      updateView();
      result.lost?.then(({message}) => fail(entry, message || 'WebGPU device lost'));
    }).catch(cause => fail(entry, cause)).finally(() => { entry.pending = undefined; });
  }

  select.addEventListener('change', () => {
    setRenderer(address, select.value);
    history.replaceState(history.state, '', address);
    selectRenderer();
  }, {signal});
  selectRenderer();

  const diagnosticRenderer = {render(scene, camera) { selected()?.renderer?.renderDiagnostics?.(scene, camera); }};
  return {
    projectToWebGL(config) {
      if (useThree) return;
      projection=config;
      engines.three={name:'Three.js',dataset:'three'};
      open.three=()=>createThreeView(base,signal,config);
      if (select.value==='three') selectRenderer();
    },
    cover(value) {
      if (cover === value) return;
      cover = value;
      updateView();
    },
    get backend() { return activeBackend(); },
    get selected() { return activeBackend() !== 'three'; },
    get presented() { return presented; },
    get failed() { return !!selected()?.error; },
    get renderSize() {
      if (!presented) return null;
      return select.value === 'ray' ? rayCanvas : select.value === 'modelica' ? canvas : null;
    },
    get label() { return selected()?.name; },
    async ready() {
      const entry = selected();
      await entry?.pending;
      signal.throwIfAborted();
    },
    get displays() { return selected()?.renderer?.displays; },
    get diagnosticRenderer() { return selected()?.renderer?.renderDiagnostics ? diagnosticRenderer : null; },
    draw(scene, camera, frame, surface) {
      const entry = selected();
      if (!entry?.renderer) return false;
      try {
        if (entry === engines.ray) entry.renderer.resizePixels(base.clientWidth, base.clientHeight, frame?.quality);
        else entry.renderer.resizePixels(base.width, base.height);
        const submitted = entry !== engines.three && surface && waterView
          ? waterView(entry.renderer, scene, camera, frame, surface)
          : entry.renderer.render(scene, camera, frame);
        if (presented !== isPresented(entry)) updateView();
        return submitted !== false && presented;
      } catch (error) {
        fail(entry, error);
        return false;
      }
    },
  };
}

// A renderer change must leave the active session, scene and input listeners
// intact. Share typed buffers, mirror the live transforms and keep device
// resources in the selected backend.
function threeResources(T,projectSurfaceAppearance) {
  const saved = new WeakMap();
  function bind(source,create) {
    let result = saved.get(source);
    if (result) return result;
    result=create();
    saved.set(source,result);
    if (result.dispose) source.addEventListener('dispose',()=>{
      saved.delete(source);
      result.dispose();
    },{once:true});
    return result;
  }
  function attribute(data, Type=T.BufferAttribute) {
    if (!data) return null;
    const result=bind(data,()=>new Type(data.array,data.itemSize,data.normalized).setUsage(data.usage));
    result.version=data.version;
    return result;
  }
  function geometry(data) {
    const result=bind(data,()=>new T.BufferGeometry());
    for (const name in data.attributes)
      result.setAttribute(name,attribute(data.attributes[name]));
    result.setIndex(attribute(data.index));
    result.setDrawRange(data.drawRange.start,data.drawRange.count);
    result.groups=data.groups;
    return result;
  }
  // GLB uses WebGL sampler constants. Three has its own enumeration.
  const sampler = new Map([
    [33071,T.ClampToEdgeWrapping],[10497,T.RepeatWrapping],[33648,T.MirroredRepeatWrapping],
    [9728,T.NearestFilter],[9729,T.LinearFilter],
    [9984,T.NearestMipmapNearestFilter],[9985,T.LinearMipmapNearestFilter],
    [9986,T.NearestMipmapLinearFilter],[9987,T.LinearMipmapLinearFilter],
  ]);
  function texture(data) {
    if (!data) return null;
    const result=bind(data,()=>{
      const image=data.image;
      return data.isDataTexture ? new T.DataTexture(image.data,image.width,image.height) :
        data.isCanvasTexture ? new T.CanvasTexture(image) : new T.Texture(image);
    });
    if (result.sourceVersion===data.version) return result;
    result.image=data.image;
    for (const name of ['flipY','rotation','colorSpace','generateMipmaps','channel'])
      if (data[name]!==undefined) result[name]=data[name];
    for (const name of ['minFilter','magFilter','wrapS','wrapT'])
      if (sampler.has(data[name])) result[name]=sampler.get(data[name]);
    for (const name of ['offset','center','repeat']) result[name].copy(data[name]);
    result.sourceVersion=data.version;
    result.needsUpdate=true;
    return result;
  }
  function material(data,sprite) {
    if (Array.isArray(data)) return data.map(value=>material(value,sprite));
    const result=bind(data,()=>sprite ? new T.SpriteMaterial() :
      data.isMeshBasicMaterial ? new T.MeshBasicMaterial() :
      data.clearcoat || data.sheen ? new T.MeshPhysicalMaterial() : new T.MeshStandardMaterial());
    for (const key of ['name','userData','visible','vertexColors','transparent','opacity','alphaTest','side',
      'depthTest','depthWrite','bumpScale','toneMapped','emissiveIntensity','metalness','roughness','aoMapIntensity',
      'clearcoat','clearcoatRoughness','sheen','sheenRoughness','blending','polygonOffset','polygonOffsetUnits',
      'polygonOffsetFactor','wireframe','fog','rotation'])
      if (data[key]!==undefined && key in result) result[key]=data[key];
    for (const key of ['color','emissive','normalScale','sheenColor'])
      if (data[key]) result[key]?.copy(data[key]);
    for (const key of ['map','bumpMap','alphaMap','emissiveMap','aoMap','normalMap','metalnessMap','roughnessMap'])
      if (key in result) result[key]=texture(data[key]);
    if (result.sourceVersion!==data.version) {
      result.sourceVersion=data.version;
      result.needsUpdate=true;
    }
    projectSurfaceAppearance(data,result,texture);
    return result;
  }
  return {geometry,material,attribute,texture};
}

function threeProjection(T,scene,signal,{surface,tiled},present,projectSurfaceAppearance) {
  const assets=threeResources(T,projectSurfaceAppearance), nodes=new WeakMap();
  function create(source) {
    if (source.isScene) return scene;
    if (source.isMesh) {
      const geometry=assets.geometry(present(source)), material=assets.material(source.material);
      if (source.isInstancedMesh) return new T.InstancedMesh(geometry,material,0);
      return new T.Mesh(geometry,material);
    }
    if (source.isSprite) return new T.Sprite(assets.material(source.material,true));
    if (source.isSpotLight) return new T.SpotLight();
    if (source.isPointLight) return new T.PointLight();
    if (source.isHemisphereLight) return new T.HemisphereLight();
    return new T.Group();
  }
  function update(source,parent) {
    let entry=nodes.get(source);
    if (!entry) {
      const node=create(source);
      node.matrixAutoUpdate=false;
      node.name=source.name;
      node.userData=source.userData;
      entry={node,update:source.userData.webGLView?.(T,node,signal,scene,assets)};
      nodes.set(source,entry);
    }
    const {node}=entry;
    if (parent && node.parent!==parent) parent.add(node);
    node.visible=source.visible;
    if (!source.visible) return node;
    node.layers.mask=source.layers.mask;
    node.frustumCulled=source.frustumCulled;
    node.renderOrder=source.renderOrder ?? 0;
    node.castShadow=Boolean(source.castShadow);
    node.receiveShadow=Boolean(source.receiveShadow);
    node.matrix.fromArray(source.matrix.elements);
    node.matrixWorldNeedsUpdate=true;
    if (source.isMesh || source.isSprite) {
      if (source.isMesh) node.geometry=assets.geometry(present(source));
      const material=assets.material(source.material,source.isSprite);
      if (entry.source!==source.material) {
        node.material=material;
        surface?.apply(node,tiled);
        entry.source=source.material;
      }
      if (source.isInstancedMesh) {
        node.instanceMatrix=assets.attribute(source.instanceMatrix,T.InstancedBufferAttribute);
        node.instanceColor=assets.attribute(source.instanceColor,T.InstancedBufferAttribute);
        node.count=source.count;
      }
    }
    if (source.isLight) {
      node.color.copy(source.color);
      node.groundColor?.copy(source.groundColor);
      for (const key of ['intensity','distance','decay','angle','penumbra']) if (key in source) node[key]=source[key];
      if (source.target) node.target=update(source.target);
    }
    entry.update?.();
    if (entry.children) for (const child of entry.children)
      if (child.parent!==source) node.remove(nodes.get(child).node);
    for (const child of source.children) update(child,node);
    if (source.children.length || entry.children) entry.children=source.children.slice();
    return node;
  }
  return root=>{
    root.updateWorldMatrix(false,true);
    if (root.background) (scene.background??=new T.Color()).copy(root.background);
    if (root.fog && !scene.fog) scene.fog=new T.Fog(new T.Color().copy(root.fog.color),root.fog.near,root.fog.far);
    update(root);
  };
}

async function createThreeView(canvas,signal,config) {
  const [T,{presentedGeometry},{projectSurfaceAppearance}]=await Promise.all([
    loadThree(),import('./presented-geometry.mjs'),import('./surface-appearance.mjs')
  ]);
  signal.throwIfAborted();
  const scene=new T.Scene(), camera=new T.PerspectiveCamera();
  const renderer=new T.WebGLRenderer({canvas,antialias:true,logarithmicDepthBuffer:config.logarithmicDepthBuffer});
  signal.addEventListener('abort',()=>renderer.dispose(),{once:true});
  config.surface?.enableWebGL(T,scene,signal);
  const sky=await config.lighting?.mountThree?.(T,scene,renderer,signal);
  const project=threeProjection(T,scene,signal,config,presentedGeometry(),projectSurfaceAppearance);
  let w,h;
  return {
    resizePixels(width,height) {
      if (width===w && height===h) return;
      renderer.setSize(w=width,h=height,false);
    },
    render(root,view) {
      project(root);
      view.updateWorldMatrix(true,false);
      view.matrixWorld.toArray(camera.matrix.elements);
      camera.matrix.decompose(camera.position,camera.quaternion,camera.scale);
      for (const key of ['fov','aspect','zoom','near','far']) camera[key]=view[key];
      camera.up.copy(view.up);
      camera.layers.mask=view.layers.mask;
      camera.projectionMatrix.fromArray(view.projectionMatrix.elements);
      camera.projectionMatrixInverse.fromArray(view.projectionMatrixInverse.elements);
      camera.updateMatrixWorld();
      const skyMap=sky?.(camera);
      if (config.lighting) config.surface?.setWeather(config.lighting,skyMap);
      renderer.render(scene,camera);
    },
  };
}
