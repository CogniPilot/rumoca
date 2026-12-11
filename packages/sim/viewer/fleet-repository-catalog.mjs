// Only the host reads files from a repository. The wire format contains poses and shapes.
const maxSource=1024*1024;
const maxCatalog=64*1024;
const validNumber=(value,limit)=>Number.isFinite(value)&&Math.abs(value)<=limit;
export const validPose=values=>Array.isArray(values)&&values.length===6&&values.every(v=>validNumber(v,1e6));
const triple=(values,limit)=>Array.isArray(values)&&values.length===3&&values.every(v=>validNumber(v,limit));
export const validName=name=>typeof name==='string'&&name.length>0&&name.length<=80&&!/[\x00-\x1f]/.test(name);
const shapes=new Set(['box','sphere','cylinder']);
export function validVisual(parts){
  return Array.isArray(parts)&&parts.length>0&&parts.length<=24&&parts.every(part=>
    part&&shapes.has(part.shape)&&triple(part.size,100)&&part.size.every(x=>x>0)&&
    triple(part.offset,100)&&typeof part.color==='string'&&/^#[0-9a-f]{6}$/i.test(part.color));
}
function modelPath(path){
  if(typeof path!=='string'||path.length>320||!path.endsWith('.mo')||
    !path.split('/').every(segment=>/^[\w.-]+$/.test(segment)&&segment!=='.'&&segment!=='..'))
    throw Error('Expected a relative .mo file inside the model repository.');
  return path;
}
function parseCatalog(source){
  const data=JSON.parse(source);
  if(data.version!==1||!Array.isArray(data.models)||!data.models.length||data.models.length>64)
    throw Error('Expected a Rumoca Sim version 1 catalog containing 1–64 models.');
  const names=new Set();
  return data.models.map(model=>{
    if(!model||!validName(model.name)||names.has(model.name)||typeof model.className!=='string'||
      !/^[A-Za-z_]\w*(\.[A-Za-z_]\w*)*$/.test(model.className)||!validVisual(model.visual)||
      !Array.isArray(model.pose)||model.pose.length!==6||
      !model.pose.every(key=>validNumber(key,1e6)||typeof key==='string'&&key.length>0&&key.length<=160))
      throw Error('Invalid name, class, pose or visual for catalog entry '+String(model?.name??'').slice(0,80));
    const source=modelPath(model.source),dependencies=model.dependencies??[];
    if(!Array.isArray(dependencies)||dependencies.length>32)
      throw Error('Each model can declare up to 32 Modelica dependencies.');
    const paths=dependencies.map(modelPath);
    if(new Set([source,...paths]).size!==paths.length+1)throw Error('A Modelica source path is repeated.');
    names.add(model.name);
    return {name:model.name,className:model.className,source,dependencies:paths,visual:model.visual.map(
      ({shape,size,offset,color})=>({shape,size,offset,color})),pose:model.pose};
  });
}
async function readRemote(url,limit,signal,accept){
  const response=await fetch(url,{signal,headers:accept?{Accept:accept}:undefined,credentials:'omit',referrerPolicy:'no-referrer'});
  if(!response.ok){
    const error=Error('Repository returned HTTP '+response.status+'. For private repositories open a local checkout.');
    error.status=response.status;
    throw error;
  }
  if(Number(response.headers.get('content-length'))>limit)throw Error('Repository file is too large.');
  const reader=response.body.getReader(),decoder=new TextDecoder('utf-8',{fatal:true});
  let size=0,value='';
  try{
    for(;;){
      const item=await reader.read();
      if(item.done)break;
      size+=item.value.length;
      if(size>limit)throw Error('Repository file is too large.');
      value+=decoder.decode(item.value,{stream:true});
    }
    return value+decoder.decode();
  }finally{await reader.cancel();}
}
export async function githubCatalog(address,signal){
  const url=new URL(address.trim());
  const parts=url.pathname.replace(/^\/|\/$/g,'').split('/');
  if(url.origin!=='https://github.com'||url.username||url.password||url.search||url.hash||
    parts.length<2||parts.length>2&&(parts[2]!=='tree'||!parts[3])||
    !parts.every(p=>/^[\w.-]+$/.test(p)&&p!=='.'&&p!=='..'))throw Error('Enter a GitHub repository or its folder URL.');
  const repo=parts[0]+'/'+parts[1].replace(/\.git$/,'');
  let end=4,revision=parts[3];
  while(!/^[a-f\d]{40}$/.test(revision??'')){
    const ref=parts.slice(3,end).join('/')||'HEAD';
    try{
      revision=(await readRemote('https://api.github.com/repos/'+repo+'/commits/'+encodeURIComponent(ref),
        128,signal,'application/vnd.github.sha')).trim();
    }catch(error){
      if(![404,422].includes(error.status)||end>=parts.length||end>=15)throw error;
      end++;continue;
    }
    if(!/^[a-f\d]{40}$/.test(revision))throw Error('Could not resolve a Git commit.');
  }
  const root=['https://raw.githubusercontent.com',repo,revision,...parts.slice(end)].join('/')+'/';
  return {label:repo+' @ '+revision.slice(0,8),models:parseCatalog(await readRemote(root+'ocean-models.json',maxCatalog,signal)),
    read:(path,signal)=>readRemote(root+modelPath(path),maxSource,signal)};
}
export async function checkoutCatalog(files){
  const catalog=Array.from(files).find(file=>file.webkitRelativePath.split('/').length===2&&file.name==='ocean-models.json');
  if(!catalog)throw Error('Choose the folder containing ocean-models.json.');
  if(catalog.size>maxCatalog)throw Error('Model catalog is too large.');
  const root=catalog.webkitRelativePath.split('/')[0];
  const models=parseCatalog(await catalog.text());
  const needed=new Set(models.flatMap(model=>[model.source,...model.dependencies]).map(path=>root+'/'+path));
  const sources=new Map(Array.from(files).filter(f=>needed.has(f.webkitRelativePath)).map(f=>[f.webkitRelativePath,f]));
  return {label:root,models,async read(path){
    const file=sources.get(root+'/'+modelPath(path));
    if(!file||file.size>maxSource)throw Error('Missing or oversized model source: '+path);
    return file.text();
  }};
}

export async function readModelSources(catalog,model,signal){
  let bytes=0;
  const workspace={};
  async function read(path){
    signal?.throwIfAborted();
    const text=await catalog.read(path,signal);
    bytes+=new TextEncoder().encode(text).length;
    if(bytes>4*1024*1024)throw Error('Model and dependencies exceed 4 MiB.');
    return text;
  }
  const source=await read(model.source);
  for(const path of model.dependencies)workspace[path]=await read(path);
  return {source,workspace};
}
