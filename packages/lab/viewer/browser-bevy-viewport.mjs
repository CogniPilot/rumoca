import {earthFrame, lampProjection} from './modelica-earth.mjs';
import {bevyModule} from './bevy-module.mjs';
import {Color, Frustum, Matrix3, Matrix4, MirroredRepeatWrapping, Quaternion, RepeatWrapping, Sphere, StaticDrawUsage, Vector3} from './frames.mjs';

const bundle = new URL('./assets/bevy-hud/bevy_scene.js', import.meta.url);
let backend;

async function loadBackend(base) {
  if (!await navigator.gpu?.requestAdapter({powerPreference: 'high-performance'})) {
    throw Error('The Bevy renderer needs a WebGPU adapter.');
  }
  const api = await bevyModule(bundle);
  const canvas = document.createElement('canvas');
  canvas.id = 'bevyViewport';
  canvas.setAttribute('aria-hidden', 'true');
  const holder = document.createElement('div');
  holder.style.cssText = 'position:fixed;top:0;left:0;width:100vw;height:100vh;transform-origin:top left;pointer-events:none;visibility:hidden';
  holder.append(canvas);
  base.after(holder);
  try {
    api.start_scene('#bevyViewport');
  } catch (error) {
    holder.remove();
    throw error;
  }
  return {api, holder};
}

export async function createBrowserBevyViewport(base, signal) {
  backend ??= loadBackend(base).catch(error => {
    backend = undefined;
    throw error;
  });
  const {api, holder} = await backend;
  signal.throwIfAborted();
  api.reset_scene();
  signal.addEventListener('abort', () => {
    holder.style.visibility = 'hidden';
    api.reset_scene();
  }, {once: true});
  const scene = bevyScene(api, signal);
  let width, height, viewportWidth, viewportHeight, pixelRatio;
  return {
    setVisible(visible) {
      holder.style.visibility = visible && api.scene_ready() ? 'visible' : 'hidden';
      api.show_scene(visible);
    },
    get presented() { return api.scene_ready(); },
    resizePixels(nextWidth, nextHeight) {
      if (width === nextWidth && height === nextHeight && viewportWidth === innerWidth &&
          viewportHeight === innerHeight && pixelRatio === devicePixelRatio) return;
      width = nextWidth;
      height = nextHeight;
      viewportWidth = innerWidth;
      viewportHeight = innerHeight;
      pixelRatio = devicePixelRatio;
      const cssWidth = Math.max(1, width) / pixelRatio, cssHeight = Math.max(1, height) / pixelRatio;
      holder.style.width = cssWidth + 'px';
      holder.style.height = cssHeight + 'px';
      holder.style.transform = 'scale(' + viewportWidth / cssWidth + ',' + viewportHeight / cssHeight + ')';
    },
    render: scene.render,
  };
}

function earthScene(api) {
  const pack=earthFrame(), project=lampProjection();
  let field, stars, atlas;
  return (scene,camera,frame)=>{
    const volume=frame.clouds?.volume?.image;
    if(volume && volume!==field){
      field=volume;
      api.scene_sky_texture(true,volume.data);
    }
    const catalog=frame.observer?.catalog;
    if(catalog && catalog!==stars){
      stars=catalog;
      const {buffer,byteOffset,byteLength}=catalog.data;
      api.scene_catalog(catalog.width,catalog.height,new Uint8Array(buffer,byteOffset,byteLength));
    }
    const u=frame.astronomy;
    if(u?.haveStars.value && u.starAtlas.value.image!==atlas){
      atlas=u.starAtlas.value.image;
      const canvas=document.createElement('canvas');
      canvas.width=atlas.naturalWidth;
      canvas.height=atlas.naturalHeight;
      const ctx=canvas.getContext('2d');
      ctx.drawImage(atlas,0,0);
      const rgba=ctx.getImageData(0,0,canvas.width,canvas.height);
      api.scene_sky_texture(false,new Uint8Array(rgba.data.buffer));
    }
    const values=pack(scene,camera,frame,innerWidth,innerHeight);
    const grid=project(scene,camera,frame,innerWidth,innerHeight);
    if (grid?.byteLength) {
      values[254]=grid.byteLength/8192;
      api.scene_ground_lights(grid);
    }
    api.scene_earth(values);
  };
}

// SceneView takes a linear lamp colour and an sRGB backdrop. An Earth frame
// carries these even when no Three.js lights have been mounted.
export function bevyLighting() {
  const sunDefault = new Vector3(.4, .8, 1).normalize();
  const white = new Color(1, 1, 1), key = new Color();
  return (cameraFrame, scene, frame) => {
    const {yUp, sun, sunLight, moonlight = 1} = frame;
    if (yUp && sun) cameraFrame.set([sun.x, sun.z, -sun.y], 10);
    else (sun ?? sunDefault).toArray(cameraFrame, 10);
    const casts = frame.shadows?.fit?.enabled ?? frame.shadows;
    cameraFrame[17] = Number(Boolean(sunLight?.castShadow || (frame.earth && casts)));
    if (frame.earth && frame.light) {
      const {light} = frame;
      const {skyRed, skyGreen, skyBlue} = light.style;
      cameraFrame[13] = light.key;
      key.setHex(light.color).toArray(cameraFrame, 14);
      cameraFrame.set([light.fill, skyRed, skyGreen, skyBlue], 18);
      return;
    }
    cameraFrame[13] = sunLight?.intensity ?? 2.2;
    (sunLight?.color ?? white).toArray(cameraFrame, 14);
    const sky = Math.max(0, Math.min(1, ((sun ?? sunDefault).z + .12) / .5));
    const nightSky = .3 + .7 * moonlight;
    const fill = scene.children.find(light => light.isHemisphereLight)?.intensity ?? (.04 + sky);
    cameraFrame.set([fill, .075 * nightSky + .48 * sky, .12 * nightSky + .56 * sky,
      .23 * nightSky + .63 * sky], 18);
  };
}

function bevyScene(api, signal) {
  const atmosphere = earthScene(api), lighting = bevyLighting();
  const geometries = new WeakMap(), materials = new WeakMap(), textures = new WeakMap(), instances = new WeakMap();
  const batches = new WeakMap(), normalTransform = new Matrix3(), vertex = new Vector3(), normal = new Vector3();
  const world = new Matrix4(), local = new Matrix4(), projection = new Matrix4();
  const frustum = new Frustum(), sphere = new Sphere(), cameraFrame = new Float32Array(24);
  const dry = new Float32Array(0);
  let sampler;
  signal.addEventListener('abort', () => sampler?.free(), {once:true});
  const position = new Vector3(), scale = new Vector3(), rotation = new Quaternion();
  const tint = new Color();
  const addressMode = mode => mode === RepeatWrapping ? 1 : mode === MirroredRepeatWrapping ? 2 : 0;
  const materialValues = new Float32Array(11);
  const image = document.createElement('canvas'), pixels = image.getContext('2d', {willReadFrequently: true});
  let nextId = 1, rows = new Float32Array(8192), used = 0;

  function texture(map) {
    const source = map?.image;
    if (!source?.width || !source?.height || source.data) return 0;
    let entry = textures.get(map);
    if (entry?.source === source && entry.version === map.version) return entry.id;
    entry ??= {id: nextId++};
    image.width = source.width;
    image.height = source.height;
    if (map.flipY) pixels.setTransform(1, 0, 0, -1, 0, image.height);
    pixels.drawImage(source, 0, 0);
    const rgba = pixels.getImageData(0, 0, image.width, image.height).data;
    api.scene_texture(entry.id, image.width, image.height, addressMode(map.wrapS), addressMode(map.wrapT),
      new Uint8Array(rgba.buffer),map.generateMipmaps && !map.isCanvasTexture && !map.isVideoTexture);
    entry.source = source;
    entry.version = map.version;
    textures.set(map, entry);
    return entry.id;
  }

  function appearance(material, tint) {
    const {color, opacity, roughness, metalness, emissive, emissiveIntensity, alphaTest, transparent,
      side, isMeshBasicMaterial} = material;
    const map = texture(material.map);
    // Share nearby foliage tints so differently colored instances still batch.
    const quantize = value => Math.round(value * 15) / 15;
    const [r, g, b] = tint ? [quantize(tint.r), quantize(tint.g), quantize(tint.b)] : [1, 1, 1];
    materialValues.set([(color?.r ?? 1) * r, (color?.g ?? 1) * g, (color?.b ?? 1) * b, opacity ?? 1,
      roughness ?? .72, metalness ?? 0, emissive ? Math.max(emissive.r, emissive.g, emissive.b) * emissiveIntensity : 0,
      alphaTest ?? 0, Number(transparent), side, Number(Boolean(isMeshBasicMaterial))]);
    let palette = materials.get(material);
    if (!palette) {
      palette = new Map();
      materials.set(material, palette);
    }
    const key = r + ':' + g + ':' + b;
    let entry = palette.get(key);
    if (entry?.map === map && !entry.values.some((value, index) => value !== materialValues[index])) return entry.id;
    entry ??= {id: nextId++, values: new Float32Array(materialValues.length)};
    api.scene_material(entry.id, materialValues, map);
    entry.map = map;
    entry.values.set(materialValues);
    palette.set(key, entry);
    return entry.id;
  }

  function mesh(geometry, start, count, vertexColors) {
    const attributes = geometry.attributes;
    const {position, normal, uv} = attributes;
    const color = vertexColors ? attributes.color : undefined;
    const index = geometry.index;
    let groups = geometries.get(geometry);
    if (!groups) {
      groups = new Map();
      geometries.set(geometry, groups);
    }
    const key = start + ':' + count + ':' + Number(vertexColors);
    const current = [position, normal, uv, color, index].flatMap(attr => [attr, attr?.version ?? attr?.data?.version]);
    let entry = groups.get(key);
    if (entry && current.every((value, i) => entry.current[i] === value)) return entry.id;
    entry ??= {id: nextId++};
    const indexed = index || start !== 0 || count !== position.count;
    const offset = indexed ? 0 : start;
    const length = indexed ? position.count : count;
    const vertices = new Float32Array(length * 12);
    for (let slot = 0; slot < length; slot++) {
      const i = offset + slot;
      vertices.set([position.getX(i), position.getY(i), position.getZ(i),
        normal?.getX(i) ?? 0, normal?.getY(i) ?? 0, normal?.getZ(i) ?? 1,
        uv?.getX(i) ?? 0, uv?.getY(i) ?? 0, color?.getX(i) ?? 1, color?.getY(i) ?? 1,
        color?.getZ(i) ?? 1, color?.itemSize === 4 ? color.getW(i) : 1], slot * 12);
    }
    const indices = indexed ? new Uint32Array(count) : new Uint32Array(0);
    for (let i = 0; i < indices.length; i++) indices[i] = index?.getX(start + i) ?? (start + i);
    api.scene_geometry(entry.id, vertices, indices);
    entry.current = current;
    groups.set(key, entry);
    return entry.id;
  }

  function appendObject(object, transform, material, start, count, index, group) {
    const geometry = object.geometry;
    const available = geometry.index?.count ?? geometry.attributes.position.count;
    count = Math.min(count, available - start);
    if (!material?.visible || material.isShaderMaterial || count < 3) return;
    count -= count % 3;
    let ids = instances.get(object);
    if (!ids) {
      ids = new Map();
      instances.set(object, ids);
    }
    const key = index + ':' + group;
    if (!ids.has(key)) ids.set(key, nextId++);
    transform.decompose(position, rotation, scale);
    const instanceColor = object.instanceColor ? (object.getColorAt(index, tint), tint) : undefined;
    appendPose(object, ids.get(key), mesh(geometry, start, count, Boolean(material.vertexColors)), appearance(material, instanceColor));
  }

  function appendPose(object, id, meshId, materialId) {
    if (used + 14 > rows.length) {
      const grown = new Float32Array(rows.length * 2);
      grown.set(rows);
      rows = grown;
    }
    rows[used++] = id;
    rows[used++] = meshId;
    rows[used++] = materialId;
    position.toArray(rows, used);
    rotation.toArray(rows, used + 3);
    scale.toArray(rows, used + 7);
    used += 10;
    const detail = object.userData?.treeTransition && object.material?.userData?.treeDetail;
    rows[used++] = Number(object.castShadow) + 2 * Number(object.receiveShadow)
      + (detail === 'near' ? 4 : detail === 'far' ? 8 : 0);
  }

  // Nearby foliage and rubble already arrive in static spatial groups. Keep
  // each group as one resident Bevy mesh instead of thousands of browser poses.
  function staticBatch(object) {
    const {geometry, material, instanceMatrix, instanceColor, count} = object;
    const {position, uv, color} = geometry.attributes;
    const normals = geometry.attributes.normal;
    const index = geometry.index;
    const key = [count, material.vertexColors, ...[instanceMatrix, instanceColor, position, normals, uv, color, index]
      .flatMap(attribute => [attribute, attribute?.version ?? attribute?.data?.version])];
    let batch = batches.get(object);
    if (batch && key.every((value, i) => batch.key[i] === value)) return batch;
    batch ??= {id: nextId++, mesh: nextId++};
    const vertexCount = position.count;
    const vertices = new Float32Array(count * vertexCount * 12);
    const triangleCount = Math.floor((index?.count ?? vertexCount) / 3);
    const indices = new Uint32Array(count * triangleCount * 3);
    for (let copy = 0; copy < count; copy++) {
      object.getMatrixAt(copy, local);
      normalTransform.getNormalMatrix(local);
      if (instanceColor) object.getColorAt(copy, tint);
      else tint.setRGB(1, 1, 1);
      const flipped = local.determinant() < 0;
      let offset = copy * vertexCount * 12;
      for (let j = 0; j < vertexCount; j++) {
        vertex.fromBufferAttribute(position, j).applyMatrix4(local).toArray(vertices, offset);
        if (normals) normal.fromBufferAttribute(normals, j).applyNormalMatrix(normalTransform);
        else normal.set(0, 0, 1);
        normal.toArray(vertices, offset + 3);
        const shade = material.vertexColors && color;
        vertices[offset + 6] = uv?.getX(j) ?? 0;
        vertices[offset + 7] = uv?.getY(j) ?? 0;
        vertices[offset + 8] = tint.r * (shade ? color.getX(j) : 1);
        vertices[offset + 9] = tint.g * (shade ? color.getY(j) : 1);
        vertices[offset + 10] = tint.b * (shade ? color.getZ(j) : 1);
        vertices[offset + 11] = shade && color.itemSize === 4 ? color.getW(j) : 1;
        offset += 12;
      }
      for (let tri = 0; tri < triangleCount; tri++) {
        const vertex = copy * vertexCount, first = 3 * tri, out = (copy * triangleCount + tri) * 3;
        const a = vertex + (index?.getX(first) ?? first);
        const b = vertex + (index?.getX(first + 1) ?? first + 1);
        const c = vertex + (index?.getX(first + 2) ?? first + 2);
        indices[out] = a;
        indices[out + 1] = flipped ? c : b;
        indices[out + 2] = flipped ? b : c;
      }
    }
    api.scene_geometry(batch.mesh, vertices, indices);
    batch.key = key;
    batches.set(object, batch);
    return batch;
  }

  function appendBatch(object) {
    const batch = staticBatch(object);
    object.matrixWorld.decompose(position, rotation, scale);
    appendPose(object, batch.id, batch.mesh, appearance(object.material));
  }

  function collect(object) {
    if (!object.isMesh || !object.geometry.attributes.position?.count) return;
    const geometry = object.geometry;
    if (object.frustumCulled && !frustum.intersectsObject(object)) return;
    const count = object.isInstancedMesh ? object.count : 1;
    if (object.isInstancedMesh && count >= 16 && !object.userData?.treeTransition &&
        !Array.isArray(object.material) && !object.material.transparent &&
        !object.material.isShaderMaterial && object.material.visible && object.instanceMatrix.usage === StaticDrawUsage &&
        geometry.drawRange.start === 0 && geometry.drawRange.count === Infinity) {
      appendBatch(object);
      return;
    }
    if (object.isInstancedMesh && object.frustumCulled && !geometry.boundingSphere) geometry.computeBoundingSphere();
    for (let index = 0; index < count; index++) {
      if (object.isInstancedMesh) {
        object.getMatrixAt(index, local);
        world.multiplyMatrices(object.matrixWorld, local);
        if (object.frustumCulled && !frustum.intersectsSphere(sphere.copy(geometry.boundingSphere).applyMatrix4(world))) continue;
      } else world.copy(object.matrixWorld);
      if (Array.isArray(object.material)) {
        for (const [group, {materialIndex, start, count}] of geometry.groups.entries()) {
          appendObject(object, world, object.material[materialIndex], start, count, index, group);
        }
      } else appendObject(object, world, object.material, geometry.drawRange.start, geometry.drawRange.count, index, 0);
    }
  }

  return {
    render(scene, camera, frame = {}) {
      const {tide, seaState = 0.45} = frame;
      camera.updateMatrixWorld();
      scene.updateWorldMatrix(true, true);
      frustum.setFromProjectionMatrix(projection.multiplyMatrices(camera.projectionMatrix, camera.matrixWorldInverse));
      used = 0;
      scene.traverseVisible(object => { if (camera.layers.test(object.layers)) collect(object); });
      camera.matrixWorld.decompose(position, rotation, scale);
      position.toArray(cameraFrame, 0);
      rotation.toArray(cameraFrame, 3);
      cameraFrame.set([camera.fov * Math.PI / 180, camera.near, camera.far], 7);
      lighting(cameraFrame, scene, frame);
      cameraFrame.set([tide ?? Number.NaN, seaState], 22);
      atmosphere(scene,camera,frame);
      const {packed, wind, time, observe} = frame.surface ?? {};
      api.scene_frame(cameraFrame, rows.subarray(0, used), packed ?? dry,
        wind?.x ?? 0, wind?.y ?? 0, time ?? -1, observe?.(sampler ??= new api.WaterSampler()));
    },
  };
}
