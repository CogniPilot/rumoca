import {cp, mkdir, readFile, writeFile} from 'node:fs/promises';
import {basename, dirname, join, relative, resolve, sep} from 'node:path';
import {fileURLToPath} from 'node:url';

const [output,...manifests]=process.argv.slice(2);
if(!output)throw Error('Usage: node content/assemble-library.mjs NEW_DIRECTORY [SOURCE_PACK.json ...]');
const core=fileURLToPath(new URL('../modelica/Rumoca',import.meta.url));
const destination=resolve(output);
const packs=await Promise.all(manifests.map(async file=>{
  const path=resolve(file);
  return {base:dirname(path),...JSON.parse(await readFile(path,'utf8'))};
}));
const ids=new Set();
for(const pack of packs){
  if(typeof pack.id!=='string' || ids.has(pack.id))throw Error('Missing or duplicate source pack id');
  ids.add(pack.id);
}
for(const pack of packs)for(const dependency of pack.requires??[]){
  if(!ids.has(dependency))throw Error(pack.id+' requires source pack '+dependency);
}

const packages=new Set();
for(const pack of packs)for(const entry of [...pack.packages,...(pack.resources??[])]){
  if(!/^[A-Za-z_]\w*(?:\/[A-Za-z_]\w*)*$/.test(entry.target) || packages.has(entry.target))
    throw Error('Invalid or duplicate destination in '+pack.id);
  const source=resolve(pack.base,entry.source);
  if(relative(pack.base,source).split(sep).includes('..'))throw Error('Package source is outside '+pack.id);
  packages.add(entry.target);
}

await mkdir(destination);
const packagedCore=join(destination,'Rumoca');
const optional=new Set(['Systems','Worlds','Tests','Marine/Resources/Wrecks']);
await cp(core,packagedCore,{
  recursive:true,
  filter:path=>!optional.has(relative(core,path).split(sep).join('/'))
});
const order=join(packagedCore,'package.order');
const coreOrder=(await readFile(order,'utf8')).split(/\r?\n/).filter(name=>name && !optional.has(name));
for(const pack of packs)for(const entry of [...pack.packages,...(pack.resources??[])]){
  const target=join(destination,entry.target);
  await cp(resolve(pack.base,entry.source),target,{recursive:true,dereference:true,force:false,errorOnExist:true});
  if(/^Rumoca\/\w+$/.test(entry.target))coreOrder.push(basename(entry.target));
}
await writeFile(order,coreOrder.join('\n')+'\n');
console.log('Assembled '+destination+' with '+(packs.length?packs.map(pack=>pack.id).join(', '):'core only'));
