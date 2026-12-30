import {sceneKit as T} from './frames.mjs';
import {sha256Hex} from './vendor/sha256.mjs';

// The library publishes each 3D model only gzip-compressed, as x.glb.gz
// (packages/model-browser/build.mjs), and leaves the textures beside it plain.
// A library model is fetched packed and unpacked here, and its textures are
// found beside it; any other model is loaded as it is.
export function libraryModel(address) {
  const url = new URL(address);
  return url.pathname.includes('/library/models/') && url.pathname.endsWith('.glb');
}

// The bytes of a model at address: a library model's from its x.glb.gz.
export async function modelBytes(address, {signal, onProgress, digest} = {}) {
  const bytes = await fetchModel(address, signal, onProgress);
  if (digest !== undefined && await sha256Hex(new Uint8Array(bytes)) !== digest) {
    throw Error('Terrain data mismatch for '+address);
  }
  signal?.throwIfAborted();
  return bytes;
}

async function fetchModel(address, signal, onProgress) {
  const url = new URL(address);
  if (libraryModel(url)) url.pathname += '.gz';
  const response = await fetch(url, {signal});
  if (!response.ok) throw Error(`The model ${address} could not be loaded (${response.status}).`);
  if (!libraryModel(address) || response.headers.get('content-encoding') === 'gzip') return response.arrayBuffer();
  let stream = response.body;
  const total = Number(response.headers.get('content-length'));
  if (onProgress && total > 0) {
    let received = 0;
    stream = stream.pipeThrough(new TransformStream({
      transform(chunk, controller) {
        received += chunk.byteLength;
        onProgress(Math.min(1, received / total));
        controller.enqueue(chunk);
      },
    }));
  }
  return new Response(stream.pipeThrough(new DecompressionStream('gzip'))).arrayBuffer();
}

// Only the WebGL backend requires an engine loader. In the other hosts
// Rumoca.IO owns the glTF tables and the browser supplies the image codecs.
export function modelLoader(signal,manager) {
  if(!T.native){
    const pending=import('./vendor/gltf-loader.mjs').then(({GLTFLoader})=>new GLTFLoader(manager));
    return {parseAsync:async(...args)=>(await pending).parseAsync(...args),
      loadAsync:async(...args)=>(await pending).loadAsync(...args)};
  }
  const images=new Map();
  signal?.addEventListener('abort',()=>images.clear(),{once:true});
  return {parseAsync:async(bytes,root)=>{
    const asset=new T.SceneAsset(new Uint8Array(bytes));
    try {
      const document=asset.metadata();
      const decoded=await Promise.all(document.images.map(async({uri,mimeType},i)=>{
        if(!uri) return createImageBitmap(new Blob([asset.image(i)],{type:mimeType}));
        const url=new URL(uri,root).href;
        if(!images.has(url)){
          const pending=fetch(url,{signal}).then(response=>{
            if(!response.ok)throw Error('Missing image '+url);
            return response.blob();
          }).then(blob=>createImageBitmap(blob));
          images.set(url,pending);
          pending.catch(()=>images.delete(url));
        }
        return images.get(url);
      }));
      signal?.throwIfAborted();
      return bindScene(asset,document,decoded);
    }finally{asset.free();}
  }};
}

export async function loadModel(address, loader, options) {
  loader??=modelLoader(options?.signal);
  if (!libraryModel(address) && loader.loadAsync && options?.digest === undefined) return loader.loadAsync(String(address));
  return loader.parseAsync(await modelBytes(address, options), new URL('./', address).href);
}

function sceneMaterials({materials,textures,samplers},images) {
  function map(info,srgb=false){
    if(!info)return null;
    const {source,sampler}=textures[info.index];
    const texture=new T.Texture(images[source]);
    const transform=info.extensions?.KHR_texture_transform;
    if(srgb)texture.colorSpace=T.SRGBColorSpace;
    const filter=samplers[sampler]??{wrapS:T.RepeatWrapping,wrapT:T.RepeatWrapping};
    for(const field of ['wrapS','wrapT','magFilter','minFilter'])texture[field]=filter[field];
    texture.channel=transform?.texCoord??info.texCoord??0;
    if(transform?.offset)texture.offset.fromArray(transform.offset);
    if(transform?.scale)texture.repeat.fromArray(transform.scale);
    texture.rotation=transform?.rotation??0;
    texture.needsUpdate=true;
    return texture;
  }
  return materials.map(m=>{
    const p=m.pbrMetallicRoughness;
    const finish=map(p.metallicRoughnessTexture);
    const material=m.unlit?new T.MeshBasicMaterial():new T.MeshStandardMaterial();
    const {KHR_materials_emissive_strength:emission,KHR_materials_clearcoat:coat,KHR_materials_sheen:sheen}=m.extensions??{};
    return Object.assign(material,{
      userData:{...m.extras},name:m.name,color:new T.Color().fromArray(p.baseColorFactor),
      opacity:m.alphaMode==='OPAQUE'?1:p.baseColorFactor[3],
      alphaTest:m.alphaMode==='MASK'?m.alphaCutoff:0,transparent:m.alphaMode==='BLEND',depthWrite:m.alphaMode!=='BLEND',
      side:m.doubleSided?T.DoubleSide:T.FrontSide,
      roughness:p.roughnessFactor,metalness:p.metallicFactor,map:map(p.baseColorTexture,true),
      roughnessMap:finish,metalnessMap:finish,emissive:new T.Color().fromArray(m.emissiveFactor),
      emissiveMap:map(m.emissiveTexture,true),emissiveIntensity:emission?.emissiveStrength??1,
      normalMap:map(m.normalTexture),normalScale:new T.Vector2().setScalar(m.normalTexture?.scale??1),
      aoMap:map(m.occlusionTexture),aoMapIntensity:m.occlusionTexture?.strength??1,
      clearcoat:coat?.clearcoatFactor??0,clearcoatRoughness:coat?.clearcoatRoughnessFactor??0,
      sheen:sheen?1:0,sheenColor:new T.Color().fromArray(sheen?.sheenColorFactor??[0,0,0]),
      sheenRoughness:sheen?.sheenRoughnessFactor??0,
    });
  });
}

function instances(geometry,material,attributes,read){
  const count=read(Object.values(attributes)[0]).count;
  const mesh=new T.InstancedMesh(geometry,material,count);
  if(attributes._COLOR_0!=null)mesh.instanceColor=read(attributes._COLOR_0);
  const local=new T.Object3D();
  for(let i=0;i<count;i++){
    for(const [key,target] of [['TRANSLATION',local.position],['ROTATION',local.quaternion],['SCALE',local.scale]]){
      if(attributes[key]!==undefined)target.fromBufferAttribute(read(attributes[key]),i);
    }
    local.updateMatrix();
    mesh.setMatrixAt(i,local.matrix);
  }
  return mesh;
}

function bindScene(asset,document,images) {
  const materials=sceneMaterials(document,images);
  const fallback=new T.MeshStandardMaterial({metalness:1});
  const names={POSITION:'position',NORMAL:'normal',TANGENT:'tangent',COLOR_0:'color',
    TEXCOORD_0:'uv',TEXCOORD_1:'uv1',WEIGHTS_0:'skinWeight',JOINTS_0:'skinIndex'};
  const attributes=[],parts=[];
  const read=i=>attributes[i]??=new T.BufferAttribute(asset.values(i),document.accessors[i].itemSize);
  function primitive(entry) {
    const geometry=new T.BufferGeometry();
    for(const [name,i] of Object.entries(entry.attributes)){
      geometry.setAttribute(names[name]??name.toLowerCase(),read(i));
    }
    if(entry.indices!=null)geometry.setIndex(new T.BufferAttribute(asset.indices(entry.indices),1));
    const base=materials[entry.material]??fallback;
    const material=geometry.attributes.color?base.clone():base;
    if(geometry.attributes.color)material.vertexColors=true;
    if(!geometry.attributes.normal&&!material.isMeshBasicMaterial)geometry.computeVertexNormals();
    return {geometry,material};
  }
  const skinned=[];
  function attach(node){
    const mesh=document.meshes[node.mesh];
    const primitives=mesh?(parts[node.mesh]??=mesh.primitives.map(primitive)):[];
    const pieces=primitives.map(({geometry,material},i)=>{
      const item=node.instances?instances(geometry,material,node.instances,read):new T.Mesh(geometry,material);
      if(node.skin!=null)skinned.push([item,document.skins[node.skin]]);
      item.name=T.PropertyBinding.sanitizeNodeName(mesh.name)+(i?'_'+i:'');
      return item;
    });
    if(node.light!=null){
      const light=document.lights[node.light],color=new T.Color().fromArray(light.color);
      if(light.type==='spot'){
        const lamp=new T.SpotLight(color,light.intensity,light.range,light.spot?.outerConeAngle);
        lamp.target.position.z=-1;lamp.add(lamp.target);pieces.push(lamp);
      }else pieces.push(new T.PointLight(color,light.intensity,light.range));
    }
    const object=pieces.length===1?pieces[0]:new T.Group().add(...pieces);
    if(node.name)object.name=T.PropertyBinding.sanitizeNodeName(node.name);
    object.userData={...mesh?.extras,...node.extras,name:node.name};
    if(node.hasMatrix)object.matrix.fromArray(node.matrix).decompose(object.position,object.quaternion,object.scale);
    else {
      object.position.fromArray(node.translation);object.scale.fromArray(node.scale);
      object.quaternion.fromArray(node.rotation);
    }
    return object;
  }
  const objects=document.nodes.map(attach);
  const resolve=i=>objects[i];
  document.nodes.forEach((node,i)=>objects[i].add(...node.children.map(resolve)));
  for(const [mesh,skin] of skinned){
    mesh.isSkinnedMesh=true;
    mesh.skeleton={bones:skin.joints.map(resolve),
      inverses:skin.inverseBindMatrices==null?undefined:read(skin.inverseBindMatrices).array};
  }
  const initial=document.scenes[document.scene??0], scene=new T.Group();
  scene.name=initial.name;
  scene.userData={...initial.extras};
  scene.add(...initial.nodes.map(resolve));
  scene.updateMatrixWorld();
  return {scene};
}
