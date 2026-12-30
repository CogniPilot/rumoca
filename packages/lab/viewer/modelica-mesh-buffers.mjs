function version(attribute) {
  return attribute?.version ?? attribute?.data?.version;
}

function current(attribute, snapshot) {
  return attribute === snapshot?.attribute && version(attribute) === snapshot?.version;
}

function snapshot(attribute) {
  return attribute && {attribute, version: version(attribute)};
}

function writeBuffer(device, buffer, data, usage) {
  if (buffer?.size !== data.byteLength) {
    buffer?.destroy();
    buffer = device.createBuffer({size: data.byteLength, usage: usage | GPUBufferUsage.COPY_DST});
  }
  device.queue.writeBuffer(buffer, 0, data);
  return buffer;
}

function packVertices(position, normal, uv, color) {
  const vertices = new Float32Array(position.count * 11);
  for (let index = 0; index < position.count; index++) {
    const at = 11 * index;
    vertices[at] = position.getX(index);
    vertices[at + 1] = position.getY(index);
    vertices[at + 2] = position.getZ(index);
    vertices[at + 3] = normal.getX(index);
    vertices[at + 4] = normal.getY(index);
    vertices[at + 5] = normal.getZ(index);
    if (uv) {
      vertices[at + 6] = uv.getX(index);
      vertices[at + 7] = uv.getY(index);
    }
    vertices[at + 8] = color?.getX(index) ?? 1;
    vertices[at + 9] = color?.getY(index) ?? 1;
    vertices[at + 10] = color?.getZ(index) ?? 1;
  }
  return vertices;
}

// Model poses update object matrices. Mesh deformation updates the geometry's
// attributes in place and advances their versions independently.
export function modelicaMeshBuffers(device) {
  const cache = new WeakMap();

  function get(geometry) {
    let buffers = cache.get(geometry);
    if (buffers) return buffers;
    buffers = {index: null};
    cache.set(geometry, buffers);
    function dispose() {
      buffers.vertex?.destroy();
      buffers.index?.destroy();
      cache.delete(geometry);
      geometry.removeEventListener('dispose', dispose);
    }
    geometry.addEventListener('dispose', dispose);
    return buffers;
  }

  return geometry => {
    const buffers = get(geometry);
    const position = geometry.getAttribute('position');
    if (!geometry.getAttribute('normal')) geometry.computeVertexNormals();
    const normal = geometry.getAttribute('normal'), uv = geometry.getAttribute('uv');
    const color = geometry.getAttribute('color');
    if (!current(position, buffers.position) || !current(normal, buffers.normal) ||
        !current(uv, buffers.uv) || !current(color, buffers.color)) {
      const vertices = packVertices(position, normal, uv, color);
      buffers.vertex = writeBuffer(device, buffers.vertex, vertices, GPUBufferUsage.VERTEX);
      buffers.position = snapshot(position);
      buffers.normal = snapshot(normal);
      buffers.uv = snapshot(uv);
      buffers.color = snapshot(color);
    }

    const source = geometry.getIndex();
    if (!current(source ?? undefined, buffers.source)) {
      if (source) buffers.index = writeBuffer(device, buffers.index, Uint32Array.from(source.array), GPUBufferUsage.INDEX);
      else {
        buffers.index?.destroy();
        buffers.index = null;
      }
      buffers.source = snapshot(source ?? undefined);
    }
    buffers.count = source?.count ?? position.count;
    return buffers;
  };
}

// Browser-side transfer views. GPU resources and acceleration structures
// are keyed by attribute identity and version in each presentation pass.
let nextResourceId=0;
class Resource extends EventTarget {
  id=++nextResourceId;
  version=0;
  userData={};
  name='';
  set needsUpdate(value){if(value)this.version++;}
  dispose(){this.dispatchEvent(new Event('dispose'));}
}
class BufferAttribute extends Resource {
  constructor(array,itemSize,normalized=false) {
    super();Object.assign(this,{array,itemSize,normalized,count:array.length/itemSize,usage:35044});
  }
  getX(i){return this.array[i*this.itemSize];}
  getY(i){return this.array[i*this.itemSize+1];}
  getZ(i){return this.array[i*this.itemSize+2];}
  getW(i){return this.array[i*this.itemSize+3];}
  setXYZ(i,x,y,z){const at=i*this.itemSize;this.array[at]=x;this.array[at+1]=y;this.array[at+2]=z;return this;}
  setUsage(usage){this.usage=usage;return this;}
  copyAt(index,source,i){
    const offset=i*source.itemSize;
    this.array.set(source.array.subarray(offset,offset+this.itemSize),index*this.itemSize);
    return this;
  }
  clone(){return new BufferAttribute(this.array.slice(),this.itemSize,this.normalized).setUsage(this.usage);}
}

function geometries(api,{Box3,Sphere,Matrix4,Vector3,Object3D,Layers}){
  class BufferGeometry extends Resource {
    attributes={};index=null;groups=[];drawRange={start:0,count:Infinity};
    getAttribute(name){return this.attributes[name];}
    setAttribute(name,value){this.attributes[name]=value;return this;}
    getIndex(){return this.index;}
    setIndex(value){this.index=Array.isArray(value)?new BufferAttribute(Uint32Array.from(value),1):value;return this;}
    setDrawRange(start,count){this.drawRange={start,count};}
    addGroup(start,count,materialIndex=0){this.groups.push({start,count,materialIndex});}
    computeBoundingBox(){this.boundingBox=new Box3().setFromArray(this.attributes.position.array);}
    computeBoundingSphere(){
      this.computeBoundingBox();
      this.boundingSphere=this.boundingBox.getBoundingSphere(new Sphere());
    }
    computeVertexNormals(){
      this.setAttribute('normal',new BufferAttribute(api.vertexNormals(this.attributes.position.array,this.index?.array??[]),3));
    }
    clone(){
      const copy=new BufferGeometry().setIndex(this.index?.clone()??null);
      for(const [key,value] of Object.entries(this.attributes))copy.setAttribute(key,value.clone());
      copy.drawRange={...this.drawRange};copy.groups=this.groups.slice();
      return copy;
    }
    dispose(){this.pick?.free();this.pick=null;super.dispose();}
  }
  function primitive(fn) {
    return class extends BufferGeometry {
      constructor(...args) {
        super();
        const data=fn(...args);
        try {
          this.setAttribute('position',new BufferAttribute(data.positions,3));
          this.setAttribute('normal',new BufferAttribute(data.normals,3));
          this.setAttribute('uv',new BufferAttribute(data.uv,2));
          this.setIndex(new BufferAttribute(data.indices,1));
        }finally{data.free();}
      }
    };
  }
  class Mesh extends Object3D {
    isMesh=true;
    constructor(geometry,material){super();this.geometry=geometry;this.material=material;}
    copy(source,deep=true){
      super.copy(source,deep);
      for(const key of ['geometry','material','isSkinnedMesh','skeleton'])this[key]=source[key];
      return this;
    }
  }
  class InstancedMesh extends Mesh {
    isInstancedMesh=true;
    constructor(geometry,material,count=0){
      super(geometry,material);this.count=count;
      this.instanceMatrix=new BufferAttribute(new Float32Array(16*count),16);
    }
    setMatrixAt(i,matrix){matrix.toArray(this.instanceMatrix.array,16*i);}
    getMatrixAt(i,matrix){matrix.fromArray(this.instanceMatrix.array,16*i);}
    getColorAt(i,target){return target.fromArray(this.instanceColor.array,i*3);}
    setColorAt(i,color){
      this.instanceColor??=new BufferAttribute(new Float32Array(3*this.instanceMatrix.count),3);
      color.toArray(this.instanceColor.array,3*i);
    }
    computeBoundingBox(){
      if(!this.geometry.boundingBox)this.geometry.computeBoundingBox();
      const m=new Matrix4(),box=new Box3();
      this.boundingBox=new Box3();
      for(let i=0;i<this.count;i++){
        this.getMatrixAt(i,m);
        this.boundingBox.union(box.copy(this.geometry.boundingBox).applyMatrix4(m));
      }
    }
    computeBoundingSphere(){
      this.computeBoundingBox();
      this.boundingSphere=this.boundingBox.getBoundingSphere(new Sphere());
    }
    copy(source,deep=true){
      super.copy(source,deep);this.count=source.count;this.instanceMatrix=source.instanceMatrix.clone();
      this.instanceColor=source.instanceColor?.clone();return this;
    }
    dispose(){this.instanceMatrix.dispose();this.instanceColor?.dispose();}
  }
  class Raycaster {
    constructor(origin=new Vector3(),direction=new Vector3(0,0,-1),near=0,far=Infinity) {
      this.layers=new Layers();this.ray={origin,direction};this.near=near;this.far=far;
    }
    set(origin,direction){this.ray.origin.copy(origin);this.ray.direction.copy(direction);}
    setFromCamera(point,camera){
      this.ray.origin.setFromMatrixPosition(camera.matrixWorld);
      this.ray.direction.set(point.x,point.y,.5).unproject(camera).sub(this.ray.origin).normalize();
    }
    intersectObjects(objects,recursive=true,hits=[]){
      const visit=object=>{
        const g=object.geometry, position=g?.attributes.position;
        if(!position || !object.isMesh || !this.layers.test(object.layers))return;
        if(!g.pick||g.pickVersion!==position.version){
          g.pick?.free();g.pick=new api.PickMesh(position.array,g.index?.array??[]);g.pickVersion=position.version;
        }
        const [distance,x,y,z,nx,ny,nz,faceIndex,u,v,a,b,c]=g.pick.hit(this.ray.origin,this.ray.direction,
          object.matrixWorld,object.material.side??2,this.near,this.far);
        if(distance===undefined)return;
        const uv=g.attributes.uv;
        const coord=fn=>uv[fn](a)*(1-u-v)+uv[fn](b)*u+uv[fn](c)*v;
        hits.push({object,distance,faceIndex,point:new Vector3(x,y,z),
          face:{a,b,c,normal:new Vector3(nx,ny,nz)},uv:uv&&{x:coord('getX'),y:coord('getY')}});
      };
      for(const root of objects)recursive?root.traverse(visit):visit(root);
      return hits.sort((a,b)=>a.distance-b.distance);
    }
  }
  return {Mesh,InstancedMesh,BufferGeometry,BufferAttribute,Raycaster,
    Float32BufferAttribute:class extends BufferAttribute {
      constructor(array,...rest){super(array instanceof Float32Array?array:Float32Array.from(array),...rest);}
    },
    BoxGeometry:primitive(api.cuboid),PlaneGeometry:primitive(api.plane),SphereGeometry:primitive(api.sphere),
    CylinderGeometry:primitive((top,bottom,height,sides,rows,open,...angles)=>
      api.cylinder(top,bottom,height,sides,rows,open,angles.length?angles:undefined)),
    ConeGeometry:primitive(api.cone)};
}

function appearance({Color,Vector2}) {
  class Material extends Resource {
    color=new Color();emissive=new Color(0);emissiveIntensity=1;
    roughness=1;metalness=0;opacity=1;alphaTest=0;side=0;visible=true;transparent=false;
    normalScale=new Vector2(1,1);depthWrite=true;depthTest=true;
    constructor(values={}){
      super();
      for(const [key,value] of Object.entries(values)){
        if(key==='color'||key==='emissive')this[key].set(value);
        else if(key!=='id'&&key!=='version')this[key]=value;
      }
    }
    clone(){return new this.constructor({...this,userData:{...this.userData}});}
  }
  class Texture extends Resource {
    isTexture=true;flipY=false;generateMipmaps=true;wrapS=33071;wrapT=33071;channel=0;
    repeat=new Vector2(1,1);offset=new Vector2();center=new Vector2();rotation=0;
    constructor(image){super();this.image=image;}
    clone(){
      const texture=new Texture(this.image);
      for(const key of ['colorSpace','flipY','wrapS','wrapT','channel','rotation','magFilter','minFilter'])texture[key]=this[key];
      texture.repeat.copy(this.repeat);texture.offset.copy(this.offset);
      return texture;
    }
  }
  class TextureLoader {
    async loadAsync(url){const image=new Image();image.src=url;await image.decode();return new Texture(image);}
  }
  return {SpriteMaterial:Material,MeshBasicMaterial:class extends Material{isMeshBasicMaterial=true;},
    MeshStandardMaterial:class extends Material{isMeshStandardMaterial=true;},
    Texture,TextureLoader,CanvasTexture:class extends Texture{isCanvasTexture=true;flipY=true;},
    DataTexture:class extends Texture{
      constructor(data,width,height){super({data,width,height});this.isDataTexture=true;}
    },
    FrontSide:0,BackSide:1,DoubleSide:2,StaticDrawUsage:35044,DynamicDrawUsage:35048,
    ClampToEdgeWrapping:33071,RepeatWrapping:10497,MirroredRepeatWrapping:33648,
    LinearFilter:9729,LinearMipmapLinearFilter:9987,SRGBColorSpace:'srgb'};
}

export function sceneBuffers(api,kit) {
  return {native:api,...geometries(api,kit),...appearance(kit)};
}
