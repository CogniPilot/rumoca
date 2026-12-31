// SPDX-License-Identifier: Apache-2.0
// The authoring projections supply positions, normals, texture coordinates,
// plumage colours and skin weights. The exporter connects the sample grids.
import {Asset} from '../authoring/Entities/Actor/gltf-source.mjs';
import {Bill,Contour,Digit,Eye,Leg,Plumage,Rig,Skin,SurfaceNormal,Vane,Web,Wing} from '../authoring/generated/gull.mjs';
import {attachRig} from './swimmer-rig.mjs';

class Surface {
  vertices=[];
  normals=[];
  indices=[];

  append(rows,columns,orientation,sample) {
    const grid=[];
    for (let i=0;i<=rows;i++) {
      const row=[];
      grid.push(row);
      for (let j=0;j<=columns;j++) {
        const point=sample(i,j);
        point.index=this.vertices.push(point)-1;
        row.push(point);
      }
    }
    for (const [i,row] of grid.entries()) for (const [j,point] of row.entries()) {
      const a=grid[i-1]?.[j]??point, b=grid[i+1]?.[j]??point;
      const c=row[j-1]??point, d=row[j+1]??point;
      const {nx,ny,nz}=SurfaceNormal({ax:a.x,ay:a.y,az:a.z,bx:b.x,by:b.y,bz:b.z,
        cx:c.x,cy:c.y,cz:c.z,dx:d.x,dy:d.y,dz:d.z,orientation});
      this.normals.push([nx,ny,nz]);
      if(i===rows || j===columns) continue;
      const p=point.index,q=b.index,r=grid[i+1][j+1].index,s=d.index;
      this.indices.push(...(orientation>0 ? [p,q,r,p,r,s] : [p,s,r,p,r,q]));
    }
  }

  patch(fn,rows,columns,orientation,parameters) {
    this.append(rows,columns,orientation,(row,column)=>fn({...parameters,row,rows,column,columns}));
  }

  write(asset,primitive) {
    const {vertices}=this;
    primitive.attributes={
      POSITION:asset.add(vertices.map(({x,y,z})=>[x,y,z]),'VEC3',5126,true),
      NORMAL:asset.add(this.normals,'VEC3'),
      COLOR_0:asset.add(vertices.map(({red,green,blue})=>[red,green,blue]),'VEC3'),
      TEXCOORD_0:asset.add(vertices.map(({u,v})=>[u,v]),'VEC2'),
    };
    primitive.indices=asset.add(this.indices,'SCALAR',5123);
  }
}

function breast() {
  const s=new Surface(), {body}=Plumage;
  const rows=5,columns=64;
  s.append((body.length-1)*rows,columns,-1,(sample,column)=>{
    const i=Math.min(body.length-2,Math.floor(sample/rows));
    const [x0,h0,w0,r0]=body[i-1]??body[i], [x1,h1,w1,r1]=body[i];
    const [x2,h2,w2,r2]=body[i+1], [x3,h3,w3,r3]=body[i+2]??body[i+1];
    return Contour({x0,h0,w0,r0,x1,h1,w1,r1,x2,h2,w2,r2,x3,h3,w3,r3,row:sample-i*rows,rows,column,columns});
  });
  return s;
}

function mandibles() {
  const s=new Surface();
  for(const face of [-1,1]) s.patch(Bill,56,40,-face,{face});
  return s;
}

function eyes() {
  const s=new Surface();
  for(const side of [-1,1]) s.patch(Eye,36,48,side,{side});
  return s;
}

function shank(side) {
  const s=new Surface();
  s.patch(Leg,58,12,-1,{side});
  return s;
}

function toes(side) {
  const s=new Surface();
  for(const toe of [-2,-1,0,1]) s.patch(Digit,32,10,-1,{side,toe});
  for(const toe of [-1,1]) for(const face of [-1,1]) {
    s.patch(Web,16,10,toe===face?-1:1,{side,toe,face});
  }
  return s;
}

function mantle(side) {
  const s=new Surface(), {stations}=Plumage;
  for(const face of [-1,1]) s.append(stations.length-1,20,side===face?-1:1,
    (station,row)=>Wing({side,face,span:stations[station],chord:0,relief:0,row,rows:20}));
  return s;
}

function flightFeathers(side) {
  const s=new Surface(),{feathers,primary,shaft,vane}=Plumage;
  for(const face of [-1,1]) for(const [kind,count] of feathers.entries()) for(let index=0;index<count;index++) {
    const [tipX,tipSpan]=primary[index]??[0,0];
    s.append(shaft.length-1,vane.length-1,side===face?1:-1,(i,j)=>{
      const {chord,span,relief,u,v}=Vane({kind,index,t:shaft[i],crossing:vane[j],tipX,tipSpan,face});
      return {...Wing({side,face,span,chord,relief,row:0,rows:1}),u,v};
    });
  }
  return s;
}

export function skinGull(path) {
  const asset=new Asset(path);
  const regions=new Map();
  for(const mesh of asset.doc.meshes) for(const p of [...mesh.primitives]) {
    const {name}=asset.doc.materials[p.material];
    const {min,max}=asset.doc.accessors[p.attributes.POSITION];
    const side=min[2]<0?-1:1;
    const mantlePart=name==='Gull mantle plumage', flight=name==='Gull flight plumage';
    const contour=name==='Gull contour plumage';
    const wing=Number(mantlePart||flight),tail=Number(contour&&max[0]<0),leg=Number(max[1]<0);
    regions.set(p,{wing,tail,leg});
    if(mantlePart) mantle(side).write(asset,p);
    else if(flight) flightFeathers(side).write(asset,p);
    else if(contour&&!tail) breast().write(asset,p);
    else if(leg) {
      shank(side).write(asset,p);
      const web={material:p.material};
      mesh.primitives.push(web);
      regions.set(web,{wing,tail,leg:2});
      toes(side).write(asset,web);
    }
    else if(min[0]>.25) mandibles().write(asset,p);
    else if(!tail) eyes().write(asset,p);
  }
  asset.source=Buffer.concat(asset.chunks);
  attachRig(asset,Rig,p=> ([x,y,z])=>Skin({x,y,z,...regions.get(p)}));
  asset.save(path);
}
