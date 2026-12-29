export function assetAddress(value,base) {
  if(typeof value!=='string' || value.length===0)throw Error('Asset pack is missing an asset address');
  const url=new URL(value,base);
  if(!['http:','https:'].includes(url.protocol))throw Error('Asset pack addresses must use HTTP or HTTPS');
  return url;
}

function register(entries,rows,base,builtFrom) {
  for(const row of rows??[]) {
    if(typeof row?.id!=='string' || !/^[a-z0-9]+(?:-[a-z0-9]+)*$/.test(row.id))throw Error('Invalid asset pack entry id');
    if(entries.has(row.id))throw Error('Duplicate asset pack entry '+row.id);
    entries.set(row.id,{row,base,builtFrom});
  }
}

export async function launchAssets(location,defaultManifest,readJSON,defaults={}) {
  const launch=new URL(location),worlds=new Map(),entities=new Map();
  const manifests=[assetAddress(defaultManifest,launch),...launch.searchParams.getAll('pack').map(value=>assetAddress(value,launch))];
  const catalogs=await Promise.all(manifests.map(async base=>{
    const pack=await readJSON(base);
    if(pack?.schema!==1)throw Error('Unsupported asset pack schema at '+base.href);
    return {base,pack};
  }));
  for(const {base,pack} of catalogs){
    register(worlds,pack.worlds,base,pack.builtFrom);
    register(entities,pack.entities,base,pack.builtFrom);
  }
  const worldName=launch.searchParams.get('world')??defaults.world;
  const entityName=launch.searchParams.get('entity')??defaults.entity;
  const world=worlds.get(worldName),entity=entities.get(entityName);
  if(!world || !entity)throw Error('Unknown world or entity in the launch address');
  const drive=entity.row.drives?.find(choice=>choice.world===worldName);
  if(!drive)throw Error(entityName+' has no runtime for '+worldName);
  const visual = entity.row.visualization;
  return {
    map:assetAddress(world.row.map,world.base),
    roads:assetAddress(world.row.roads,world.base),
    streetlights: world.row.streetlights === true,
    runtime:assetAddress(drive.runtime,entity.base),
    model:drive.model,
    name:entity.row.name ?? entity.row.id,
    ...(entity.row.metadata ? {metadata: assetAddress(entity.row.metadata, entity.base)} : {}),
    ...(visual ? {visual: {...visual, url: assetAddress(visual.glb, entity.base)}} : {}),
    ...(world.builtFrom ? {builtFrom:world.builtFrom} : {})
  };
}
