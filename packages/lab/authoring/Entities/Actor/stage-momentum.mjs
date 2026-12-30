import {readFile} from 'node:fs/promises';
import {join} from 'node:path';
import {Asset} from './gltf-source.mjs';

// The preview streams a single GLB. The library keeps the original NPY usable
// from Modelica, in MHR's channel-major order and centimetre units.
export async function stageMomentum(resources,destination) {
  const asset = new Asset(join(resources,'Visualization','Momentum','Person.glb'));
  const bytes = await readFile(join(resources,'Momentum','shape_vectors.npy'));
  const headerEnd = 10 + bytes.readUInt16LE(8);
  const header = bytes.toString('ascii',10,headerEnd);
  const count = asset.doc.accessors[asset.doc.meshes[0].primitives[0].attributes.POSITION].count;
  const channels = 117;
  if (bytes.toString('ascii',1,6)!=='NUMPY' || bytes[6]!==1 ||
      !header.includes("'<f4'") || !header.includes("'fortran_order': False") ||
      bytes.length-headerEnd!==channels*count*3*4) throw Error('Unexpected MHR shape vectors');
  const basis = new Float32Array(channels*count*3);
  for(let channel=0;channel<channels;channel++){
    for(let vertex=0;vertex<count;vertex++){
      for(let axis=0;axis<3;axis++){
        const index=(channel*count+vertex)*3+axis;
        basis[(vertex*channels+channel)*3+axis]=.01*bytes.readFloatLE(headerEnd+4*index);
      }
    }
  }
  asset.doc.scenes[0].extras={shapeDirectionsView:asset.view(Buffer.from(basis.buffer))};
  asset.save(destination);
}
