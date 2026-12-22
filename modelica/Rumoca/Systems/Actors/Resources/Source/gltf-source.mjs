// Helpers for the Quaternius glTF 2.0 Standard source assets.
import {readFileSync,writeFileSync,existsSync} from 'node:fs';
import {dirname,join} from 'node:path';
import {execFileSync} from 'node:child_process';
import {Quaternion,Vector3} from '../../../../../../packages/sim/viewer/vendor/three.module.mjs';

const widths={SCALAR:1,VEC2:2,VEC3:3,VEC4:4,MAT4:16};
const types={5121:Uint8Array,5123:Uint16Array,5125:Uint32Array,5126:Float32Array};
const pad=n=>(4-n%4)%4;

export class Asset {
  constructor(path) {
    this.dir=dirname(path);
    const bytes=readFileSync(path);
    if (path.endsWith('.glb')) {
      const end=20+bytes.readUInt32LE(12);
      this.doc=JSON.parse(bytes.subarray(20,end));
      this.source=bytes.subarray(end+8);
    } else {
      this.doc=JSON.parse(bytes);
      this.source=readFileSync(join(this.dir,this.doc.buffers[0].uri));
    }
    this.nodes=this.doc.nodes;
    this.byName=new Map(this.nodes.map((node,i)=>[node.name,i]));
    this.parents=new Map(this.nodes.flatMap((node,i)=>(node.children??[]).map(j=>[j,i])));
    this.chunks=[this.source];
    this.length=this.source.length;
  }
  rotation(i) {
    if (i===undefined) return new Quaternion();
    return this.rotation(this.parents.get(i)).multiply(new Quaternion(...this.nodes[i].rotation??[]));
  }
  origin(i) {
    if (i===undefined) return new Vector3();
    const parent=this.parents.get(i);
    return new Vector3(...this.nodes[i].translation??[]).applyQuaternion(this.rotation(parent)).add(this.origin(parent));
  }
  array(i) {
    const a=this.doc.accessors[i],v=this.doc.bufferViews[a.bufferView],Type=types[a.componentType];
    const width=widths[a.type],stride=v.byteStride??width*Type.BYTES_PER_ELEMENT;
    const offset=this.source.byteOffset+(v.byteOffset??0)+(a.byteOffset??0);
    return Array.from({length:a.count},(_,n)=>Array.from(new Type(this.source.buffer,offset+n*stride,width)));
  }
  view(bytes) {
    const offset=this.length+pad(this.length);
    this.chunks.push(Buffer.alloc(offset-this.length),bytes);
    this.length=offset+bytes.length;
    return this.doc.bufferViews.push({buffer:0,byteOffset:offset,byteLength:bytes.length})-1;
  }
  add(rows,type,componentType=5126,bounds=false) {
    const values=new types[componentType](rows.flat());
    const entry={bufferView:this.view(Buffer.from(values.buffer)),type,componentType,count:values.length/widths[type]};
    if (bounds || type==='SCALAR') {
      const w=widths[type];
      entry.min=Array(w).fill(Infinity);entry.max=Array(w).fill(-Infinity);
      values.forEach((x,i)=>{entry.min[i%w]=Math.min(entry.min[i%w],x);entry.max[i%w]=Math.max(entry.max[i%w],x);});
    }
    return this.doc.accessors.push(entry)-1;
  }
  copyAttribute(source,i) {
    const a=source.doc.accessors[i];
    return this.add(source.array(i),a.type,a.componentType,!!a.min);
  }
  textureBytes(uri) {
    const original=join(this.dir,uri);
    return execFileSync('ffmpeg',['-v','error','-i',existsSync(original)?original:original.replace('_png.png','.png'),
      '-vf','scale=512:512:force_original_aspect_ratio=decrease:flags=lanczos','-frames:v','1','-threads','1',
      '-f','image2pipe','-c:v','png','pipe:1'],{maxBuffer:4*1024*1024});
  }
  embedTextures() {
    for (const image of this.doc.images) {
      image.bufferView=this.view(this.textureBytes(image.uri));
      image.mimeType='image/png';delete image.uri;
    }
  }
  save(path) {
    this.doc.buffers=[{byteLength:this.length}];
    const json=Buffer.from(JSON.stringify(this.doc)),jsonSize=json.length+pad(json.length);
    const binarySize=this.length+pad(this.length);
    const header=Buffer.alloc(20),binHeader=Buffer.alloc(8);
    header.write('glTF');header.writeUInt32LE(2,4);header.writeUInt32LE(28+jsonSize+binarySize,8);
    header.writeUInt32LE(jsonSize,12);header.write('JSON',16);
    binHeader.writeUInt32LE(binarySize);binHeader.write('BIN\0',4);
    writeFileSync(path,Buffer.concat([header,json,Buffer.alloc(pad(json.length),32),binHeader,...this.chunks,Buffer.alloc(pad(this.length))]));
  }
}
