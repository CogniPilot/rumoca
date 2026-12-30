import {
  sailBatten, sailClip, sailEdge, sailInterpolate, sailLayout, sailPanel,
  sailPattern, sailPocket, sailSeam, sailStation, sailStitch, sailTexel, sailWindow, sailingTelemetry,
} from '../generated/scene-projections.mjs';

const {stations,cols}=sailLayout(0);

export function sailTopology(rows){
  const indices=[];
  for(let row=0;row<rows-1;row++)for(let col=0;col<cols-1;col++){
    const {a,b,c,d}=sailPanel(row,col,0,0);
    indices.push(a,b,c,a,c,d);
  }
  return new Uint16Array(indices);
}

export const clothTopology=sailTopology(stations);

function sailFields(names) {
  const fields = members => names.map(sail => members.map(key => sail+'.'+key));
  const panels = fields(['rowLuff','rowLeech','telltalePanelRows','vertex']);
  const battens = fields(['battenCount','battenLuff','battenLeech','mesh']).flat();
  return {panels, battens, vertices:panels.map(row => row[3]), all:[...panels.flat(),...battens]};
}

const rigged = sailFields(['mainSail','jibSail']);
const legacy = sailFields(['cloth[1]','cloth[2]']);
const {rig,pose,navigation}=sailingTelemetry;
export const boatFields=[...rig,...pose,...navigation];
export const optionalSailOutputs = [...rigged.all,...legacy.all];

export function sailOutputs(model,prefix='') {
  return model.has(prefix+legacy.vertices[0]) || model.has(prefix+legacy.battens[0]) ? legacy : rigged;
}

export function readSailPanels(model){
  const {panels,battens}=sailOutputs(model);
  if(!panels.flat().every(name=>model.has(name)))return null;
  return panels.map((fields,index)=>{
    const [luff,leech,telltales]=model.getMany(fields.slice(0,3));
    const patternField=battens[index*4+3];
    const pattern=model.has(patternField)?model.get(patternField):null;
    const rows=Array.from(telltales).slice(0,sailLayout(index).telltales);
    return {luff,leech,pattern,telltaleRows:rows.map(row=>row-1)};
  });
}

export function sailPanelTexture(luff,leech){
  const uv=[],pockets=[];
  for(let row=0;row<luff.length;row++){
    const path=[];
    for(let col=0;col<cols;col++){
      const {u,v,t}=sailPanel(row,col,luff[row],leech[row]);
      uv.push(u,v);
      path.push([u,t]);
    }
    if(sailStation(row,luff.length).pocket)pockets.push(path);
  }
  return {uv,pockets};
}

function referencePattern(sail,uv){
  const pattern=[];
  for(let row=0;row<uv.length;row+=2*cols){
    const leech=uv[row+2*cols-1];
    for(let i=row;i<row+2*cols;i+=2){
      const {x,z}=sailPattern(sail,uv[i],uv[i+1],leech);
      pattern.push(x,0,z);
    }
  }
  return pattern;
}

const cut=Array.from({length:sailWindow(0).count},(_,i)=>sailWindow(i));
const stitches=[];
let remaining=0;
for(const [i,a] of cut.entries()){
  const b=cut[(i+1)%cut.length];
  for(;;){
    const stitch=sailStitch(a.x,a.z,b.x,b.z,remaining,stitches.length);
    remaining=stitch.advance;
    if(stitch.finished)break;
    stitches.push(stitch);
  }
}

function texel(uv,[a,b,c,wa,wb,wc]){
  const {u,v}=sailTexel(wa,wb,wc,uv[2*a],uv[2*a+1],uv[2*b],uv[2*b+1],uv[2*c],uv[2*c+1]);
  return [u,v];
}

export function sailTelltalePockets(sail,panel,uv,triangles,rows){
  const mesh=panel?.pattern??referencePattern(sail,uv);
  return rows.map(row=>{
    const k=3*cols*row,next=k+3*(cols+1);
    const pocket=sailPocket(mesh[k],mesh[k+2],mesh[k+3],mesh[k+5],mesh[next],mesh[next+2]);
    const trace=path=>path.flatMap(({x,z},i)=>{
      const b=path[(i+1)%path.length];
      const {x0,z0,x1,z1}=sailSeam(pocket.x,pocket.z,x,z,b.x,b.z);
      return traceClothLine(mesh,triangles,[x0,z0],[x1,z1]).map(piece=>texel(uv,piece.from));
    });
    const anchors=[pocket.lowerZ,pocket.upperZ].map(z=>{
      const point=[pocket.tapeX,z];
      return traceClothLine(mesh,triangles,point,point)[0]?.from;
    });
    return {outline:trace(cut),anchors,seam:trace(stitches)};
  });
}

export function battenPath(mesh,triangles,luff,leech){
  function edgePoint(span,col){
    const {lower,upper,t}=sailEdge(span,col);
    const {x,z}=sailInterpolate(mesh[lower],mesh[lower+2],mesh[upper],mesh[upper+2],t);
    return [x,z];
  }
  return traceClothLine(mesh,triangles,edgePoint(luff,0),edgePoint(leech,cols-1));
}

function traceClothLine(mesh,triangles,[x0,z0],[x1,z1]){
  const segments=[];
  for(let face=0;face<triangles.length;face+=3){
    const i=triangles[face],j=triangles[face+1],k=triangles[face+2];
    const hit=sailClip(mesh[3*i],mesh[3*i+2],mesh[3*j],mesh[3*j+2],
      mesh[3*k],mesh[3*k+2],x0,z0,x1,z1);
    if(hit.valid)segments.push({first:hit.first,from:[i,j,k,hit.a0,hit.b0,hit.c0],to:[i,j,k,hit.a1,hit.b1,hit.c1]});
  }
  return segments.sort((a,b)=>a.first-b.first);
}

const texturePaths=[];
export function battenTexturePaths(sail){
  if(texturePaths[sail])return texturePaths[sail];
  const rows=Array.from({length:stations},(_,i)=>sailStation(i,stations).nominal);
  const {uv}=sailPanelTexture(rows,rows);
  const rest=referencePattern(sail,uv);
  texturePaths[sail]=Array.from({length:sailLayout(sail).battens},(_,i)=>{
    const {luff,leech}=sailBatten(sail,i);
    const path=battenPath(rest,clothTopology,luff,leech);
    return [texel(uv,path[0].from),...path.map(section=>texel(uv,section.to))];
  });
  return texturePaths[sail];
}
