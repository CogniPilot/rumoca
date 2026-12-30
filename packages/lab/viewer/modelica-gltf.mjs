// The compact static viewport consumes the same validated Rumoca.IO asset
// as the interactive scene. Release the input after copying its draw ranges.
export async function meshParts(bytes, visualization) {
  const {SceneAsset} = await sceneBindings();
  const reader = new SceneAsset(new Uint8Array(bytes));
  try {
    return rigidParts(reader, visualization);
  } finally {
    reader.free();
  }
}

function rigidParts(reader, {body, links}) {
  const asset=reader.metadata();
  function primitive({attributes,indices,material,mode}) {
    if (mode!==4 || attributes.NORMAL==null || indices==null)
      throw new Error('The static viewport requires indexed triangles with normals.');
    const definition=asset.materials[material];
    const tint=definition?.pbrMetallicRoughness.baseColorFactor ?? [1,1,1,1];
    return {
      position:reader.values(attributes.POSITION), normal:reader.values(attributes.NORMAL),
      triangle:reader.indices(indices), color:definition?.alphaMode==='BLEND' ? tint : [...tint.slice(0,3),1],
    };
  }
  const roots = asset.scenes[asset.scene ?? 0].nodes;
  const identity = [0, 0, 0, 1, 0, 0, 0];
  const pose = (node, center) => {
    if (node.hasMatrix || node.scale.some(value=>value!==1) || node.skin!=null) throw new Error('The viewport requires rigid glTF nodes.');
    const [x, y, z, w] = node.rotation ?? [0, 0, 0, 1];
    return [...(center ? identity.slice(0, 3) : node.translation ?? identity.slice(0, 3)), w, x, y, z];
  };
  function append(index, slot, stack, parts) {
    const node = asset.nodes[index];
    if (!node || stack.length > 2) throw new Error('Unsupported rigid glTF node hierarchy.');
    const local = pose(node, !stack.length && slot > 0);
    const parent = stack.at(-1) ?? identity;
    // A third node level is expressible when the root is an identity transform.
    if (stack.length === 2 && !stack[0].every((component, i) => component === identity[i]))
      throw new Error('The viewport requires at most two composed node transforms.');
    if (node.mesh!=null)
      for (const mesh of asset.meshes[node.mesh].primitives) parts.push({...primitive(mesh), slot, local, parent});
    for (const child of node.children ?? []) append(child, slot, [...stack, local], parts);
  }
  const parts = [];
  for (const [slot, name] of [body, ...links].entries()) {
    const root = roots.find(index => asset.nodes[index].name === name);
    if (root === undefined) throw new Error('The GLB has no root named ' + name + '.');
    append(root, slot, [], parts);
  }
  return parts;
}

// A host object owns the resource references, listeners and labels. All
// mutable transforms, camera projection and picking belong to the Lab module.
const wasmURL = new URL('./assets/modelica-render/rumoca_scene.js', import.meta.url);
wasmURL.search = new URL(import.meta.url).search;
let runtime, bindings;
export function labRuntime() {
  return runtime ??= import(wasmURL.href).then(async api => {
    await api.default({module_or_path:new URL(wasmURL.href.replace('rumoca_scene.js','rumoca_scene_bg.wasm'))});
    return api;
  });
}

// Static ENU batches use the same slots as rigid scene geometry.
export function ground(runtime, {size, color, grid} = {}) {
  const rgb = hex => hex == null ? undefined : parseInt(hex.slice(1), 16);
  const identity = [0, 0, 0, 1, 0, 0, 0];
  return runtime.groundMesh(size, grid?.size, grid?.spacing,
    rgb(color), rgb(grid?.center), rgb(grid?.color)).map(part => {
    try {
      return {slot:-1, local:identity, parent:identity, position:part.position,
        normal:part.normal, triangle:part.triangle, color:part.color};
    } finally {
      part.free();
    }
  });
}

export function sceneBindings() {
  return bindings ??= labRuntime().then(async api => {
    const {sceneBuffers} = await import('./modelica-mesh-buffers.mjs');
    const math = sceneMath(api);
    const objects = sceneObjects(api,math);
    const kit = {...math,...objects};
    return Object.assign(kit,sceneBuffers(api,kit));
  });
}

function sceneMath(api) {
  const {Vector2,Vector3,Vector4,Quaternion,Matrix3,Matrix4,Sphere,Box3,Frustum} = api;
  // Wasm mutators write into the native handle. Keep fluent browser calls
  // allocation-free, and preserve the native implementation of value methods.
  for (const Type of [Vector2,Vector3,Vector4,Quaternion,Matrix3,Matrix4,api.Color,Sphere,Box3,Frustum]) {
    const proto = Type.prototype;
    for (const [key,{value}] of Object.entries(Object.getOwnPropertyDescriptors(proto))) {
      if (!/^(apply|set|add|sub|mul|pre|make|normalize|lerp|slerp|copy|identity|invert|transpose|conjugate|divide|cross|fromArray|compose|decompose|negate|extract|min|max|clamp|convert|expand|union|transform|project|reflect|getNormalMatrix)/.test(key) || typeof value !== 'function') continue;
      proto[key] = function(...args) {return value.apply(this,args) ?? this;};
    }
    if (!proto.fromArray) continue;
    const count=Type===Matrix4?16:Type===Matrix3?9:Type===Quaternion||Type===Vector4?4:Type===Vector2?2:3;
    const from=proto.fromArray;
    proto.fromArray=function(source,offset=0) {
      const data=source.length===count?source:source.subarray?.(offset,offset+count)??source.slice(offset,offset+count);
      return from.call(this,data);
    };
    proto.toArray=function(target=[],offset=0) {
      const data=this.elements;
      for(let i=0;i<data.length;i++)target[offset+i]=data[i];
      return target;
    };
    proto.fromBufferAttribute=function(attribute,index) {return this.fromArray(attribute.array,index*attribute.itemSize);};
  }
  for(const fn of ['getCenter','getSize','getBoundingSphere']) {
    const get=Box3.prototype[fn];
    Box3.prototype[fn]=function(target){get.call(this,target);return target;};
  }
  Box3.prototype.setFromObject=function(root,precise=false){
    this.makeEmpty();
    root.updateWorldMatrix(true,true);
    root.traverse(node=>{
      const mesh=node.geometry, positions=mesh?.attributes.position;
      if (!positions) return;
      if (precise) {
        const point=new Vector3();
        for(let i=0;i<positions.count;i++)
          this.expandByPoint(point.fromBufferAttribute(positions,i).applyMatrix4(node.matrixWorld));
      } else {
        if(!mesh.boundingBox)mesh.computeBoundingBox();
        this.union(mesh.boundingBox.clone().applyMatrix4(node.matrixWorld));
      }
    });
    return this;
  };
  Frustum.prototype.intersectsObject=function(mesh){
    const source=mesh.isInstancedMesh ? mesh : mesh.geometry;
    if(!source.boundingSphere)source.computeBoundingSphere();
    return this.intersectsTransformedSphere(source.boundingSphere,mesh.matrixWorld);
  };
  Vector3.prototype.project=function(camera){return this.applyMatrix4(camera.matrixWorldInverse).applyMatrix4(camera.projectionMatrix);};
  Vector3.prototype.unproject=function(camera){return this.applyMatrix4(camera.projectionMatrixInverse).applyMatrix4(camera.matrixWorld);};
  api.Color.prototype.setScalar=function(value){return this.setRGB(value,value,value);};
  api.Color.prototype.set=function(value){
    return value instanceof api.Color ? this.copy(value) : this.setHex(typeof value==='string'?parseInt(value.replace(/^#/,'') ,16):value);
  };
  const clamp=(value,min,max)=>Math.max(min,Math.min(max,value));
  const setEuler=Quaternion.prototype.setFromEuler;
  Quaternion.prototype.setFromEuler=function(x,...args){
    return typeof x==='object'?setEuler.call(this,x.x,x.y,x.z,x.order):setEuler.call(this,x,...args);
  };
  class Euler{
    constructor(x=0,y=0,z=0,order='XYZ'){this.set(x,y,z,order);}
    set(x,y,z,order=this.order){Object.assign(this,{x,y,z,order});return this;}
  }
  return {Euler,Vector2,Vector3,Vector4,Quaternion,Matrix3,Matrix4,Frustum,Box3:class extends Box3 {
      constructor(min,max){super();if(min&&max)this.set(min,max);}
    }, Sphere:class extends Sphere{
      constructor(center,radius){super();if(center)this.set(center,radius);}
    }, Color:class extends api.Color {
      constructor(...values){super(...(values.length===1?[]:values));if(values.length===1)this.set(values[0]);}
    },
    MathUtils:{clamp,degToRad:a=>a*Math.PI/180,radToDeg:a=>a*180/Math.PI,
      smoothstep(x,a,b){const u=clamp((x-a)/(b-a),0,1);return u*u*(3-2*u);}},
    SceneAsset:api.SceneAsset,PickMesh:api.PickMesh,AttachedBindMode:'attached',
    PropertyBinding:{sanitizeNodeName:name=>name.replace(/\s/g,'_').replace(/[\[\].:/]/g,'')},
  };
}

// The host stores rotations once. Editors expose Euler components on demand.
function rotations(q,Vector3) {
  const values=new Vector3();
  const rotation={order:'XYZ',set(x,y,z,order=this.order){this.order=order;q.setFromEuler(x,y,z,order);return this;}};
  for(const key of ['x','y','z'])Object.defineProperty(rotation,key,{
    get(){return values.setFromQuaternion(q,rotation.order)[key];},
    set(value){values.setFromQuaternion(q,rotation.order);values[key]=value;rotation.set(values.x,values.y,values.z);},
  });
  return rotation;
}

function sceneObjects(api,{Vector3,Matrix4,Quaternion,Color}) {
  const xAxis=new Vector3(1,0,0),yAxis=new Vector3(0,1,0),zAxis=new Vector3(0,0,1);
  let nextID=0;
  class Layers {
    mask=1;
    test(other){return (this.mask&other.mask)!==0;}
    set(i){this.mask=1<<i;}
    enable(i){this.mask|=1<<i;}
    disable(i){this.mask&=~(1<<i);}
    enableAll(){this.mask=-1;}
  }
  class Object3D {
    constructor() {
      this.id=++nextID;
      this.layers=new Layers();
      this.name='';this.visible=true;this.userData={};this.parent=null;this.children=[];
      this.frame=new api.SceneNode();
      this.position=this.frame.position();this.quaternion=this.frame.orientation();
      this.scale=this.frame.scale();this.up=yAxis.clone();
      this.rotation=rotations(this.quaternion,Vector3);
      this.matrix=this.frame.local();this.matrixWorld=this.frame.world();
      this.frustumCulled=true;this.matrixAutoUpdate=true;
    }
    get matrixAutoUpdate(){return this.auto;}
    set matrixAutoUpdate(value){this.auto=value;this.frame.automatic(value);}
    add(...children) {
      for(const child of children){
        this.frame.attach(child.frame);
        if(child.parent)child.parent.children.splice(child.parent.children.indexOf(child),1);
        child.parent=this;this.children.push(child);
      }
      return this;
    }
    remove(...children){
      for(const child of children)if(child.parent===this){
        child.frame.detach();child.parent=null;this.children.splice(this.children.indexOf(child),1);
      }
      return this;
    }
    removeFromParent(){this.parent?.remove(this);return this;}
    clear(){return this.remove(...this.children);}
    traverse(visit){visit(this);for(const child of this.children)child.traverse(visit);}
    traverseVisible(visit){if(this.visible){visit(this);for(const child of this.children)child.traverseVisible(visit);}}
    getObjectByName(name){
      if(this.name===name)return this;
      for(const child of this.children){const result=child.getObjectByName(name);if(result)return result;}
    }
    updateMatrix(){this.frame.compose();}
    updateMatrixWorld(){this.updateWorldMatrix(false,true);}
    updateWorldMatrix(ancestors,descendants){this.frame.update(ancestors,descendants);}
    localToWorld(point){this.frame.transform(point,false);return point;}
    worldToLocal(point){this.frame.transform(point,true);return point;}
    getWorldPosition(target){this.frame.update(true,false);return target.setFromMatrixPosition(this.matrixWorld);}
    getWorldQuaternion(target){this.frame.update(true,false);return target.setFromRotationMatrix(new Matrix4().extractRotation(this.matrixWorld));}
    getWorldDirection(target){this.frame.axis(target,this.isCamera?-1:1);return target;}
    lookAt(x,y,z){this.frame.aim(typeof x==='number'?new Vector3(x,y,z):x,this.up,!!this.isCamera);}
    rotateOnWorldAxis(axis,angle){this.quaternion.premultiply(new Quaternion().setFromAxisAngle(axis,angle));return this;}
    rotateOnAxis(axis,angle){this.frame.rotate(axis,angle);return this;}
    translateOnAxis(axis,distance){
      this.position.addScaledVector(axis.clone().applyQuaternion(this.quaternion),distance);
      return this;
    }
    translateX(d){return this.translateOnAxis(xAxis,d);}
    translateY(d){return this.translateOnAxis(yAxis,d);}
    translateZ(d){return this.translateOnAxis(zAxis,d);}
    rotateX(a){return this.rotateOnAxis(xAxis,a);}
    rotateY(a){return this.rotateOnAxis(yAxis,a);}
    rotateZ(a){return this.rotateOnAxis(zAxis,a);}
    applyMatrix4(m){
      if(this.auto)this.updateMatrix();
      this.matrix.premultiply(m).decompose(this.position,this.quaternion,this.scale);
      return this;
    }
    copy(source,recursive=true) {
      for(const key of ['position','quaternion','scale','up','matrix','matrixWorld'])this[key].copy(source[key]);
      for(const key of ['name','visible','matrixAutoUpdate','castShadow','receiveShadow','renderOrder','frustumCulled'])this[key]=source[key];
      this.layers.mask=source.layers.mask;
      this.userData={...source.userData};
      if(recursive)for(const child of source.children)this.add(child.clone());
      return this;
    }
    clone(recursive=true){return new this.constructor().copy(this,recursive);}
  }
  class PerspectiveCamera extends Object3D {
    constructor(fov=50,aspect=1,near=.1,far=2000){
      super();Object.assign(this,{isCamera:true,isPerspectiveCamera:true,fov,aspect,near,far,zoom:1});
      this.matrixWorldInverse=new Matrix4();
      this.projectionMatrix=new Matrix4();this.projectionMatrixInverse=new Matrix4();
      this.updateProjectionMatrix();
    }
    copy(other,recursive=true) {
      super.copy(other,recursive);
      for(const key of ['fov','aspect','near','far','zoom'])this[key]=other[key];
      this.view=other.view && {...other.view};
      for(const key of ['matrixWorldInverse','projectionMatrix','projectionMatrixInverse'])this[key].copy(other[key]);
      return this;
    }
    updateWorldMatrix(...args){super.updateWorldMatrix(...args);this.matrixWorldInverse.copy(this.matrixWorld).invert();}
    setViewOffset(fullWidth,fullHeight,x,y,width,height) {
      this.view={enabled:true,fullWidth,fullHeight,x,y,width,height};
      this.updateProjectionMatrix();
    }
    clearViewOffset(){this.view=null;this.updateProjectionMatrix();}
    updateProjectionMatrix(){
      const v=this.view;
      const crop=v?.enabled?[v.x/v.fullWidth,v.y/v.fullHeight,v.width/v.fullWidth,v.height/v.fullHeight]:[0,0,1,1];
      api.perspective(this.projectionMatrix,this.projectionMatrixInverse,
        [this.fov*Math.PI/180,this.aspect,this.near,this.zoom,...crop],this.far);
    }
  }
  class Group extends Object3D { isGroup=true; }
  class Scene extends Object3D { isScene=true; }
  class Fog { constructor(value,near,far){this.color=new Color(value);this.near=near;this.far=far;} }
  class Light extends Object3D {
    isLight=true;
    constructor(color=0xffffff,intensity=1,distance=0,decay=2){super();Object.assign(this,{color:new Color(color),intensity,distance,decay});}
  }
  class PointLight extends Light{isPointLight=true;}
  class SpotLight extends Light{
    isSpotLight=true;
    constructor(color,intensity,distance,angle=Math.PI/3,penumbra=0,decay=2){
      super(color,intensity,distance,decay);
      Object.assign(this,{angle,penumbra,target:new Object3D()});
    }
  }
  class HemisphereLight extends Light{
    isHemisphereLight=true;
    constructor(sky,ground,intensity){super(sky,intensity);this.groundColor=new Color(ground);}
  }
  class Sprite extends Object3D {
    isSprite=true;
    constructor(material){super();this.material=material;}
    copy(source,recursive=true){
      super.copy(source,recursive);
      this.material=source.material;
      return this;
    }
  }
  return {Layers,Object3D,Group,Scene,Fog,PerspectiveCamera,HemisphereLight,PointLight,SpotLight,Sprite};
}
