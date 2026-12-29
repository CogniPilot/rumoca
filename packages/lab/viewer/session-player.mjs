import {hardwareText,startup} from './gui-launcher.mjs';

// The same content-addressed player and prepared model back the live session and each rollout lane.
const validDigest = hash => typeof hash === 'string' && /^[a-f0-9]{64}$/.test(hash);
const digestBytes = hash => Uint8Array.from(hash.match(/../g),pair=>parseInt(pair,16));

async function checkedBytes(url, asset, suffix) {
  if (!validDigest(asset.sha256)) throw Error('Invalid session identity.');
  const response = await fetch(new URL(asset.sha256 + suffix,url));
  if (!response.ok) throw Error('Could not load the prepared model.');
  const bytes = new Uint8Array(await response.arrayBuffer());
  const digest = new Uint8Array(await crypto.subtle.digest('SHA-256',bytes));
  const expected = digestBytes(asset.sha256);
  if (bytes.length !== asset.bytes || digest.some((x,i) => x !== expected[i])) {
    throw Error('Damaged session image.');
  }
  return bytes;
}

export async function openSession(entry,version,compiled,step=()=>{},optimize=false,report=()=>{}) {
  if (!validDigest(entry.sha256) || !/^[a-f0-9]{16}$/.test(version)) {
    throw Error('Invalid session identity.');
  }
  const url = new URL('./sessions/',import.meta.url);
  const module = await import(new URL(version + '/rumoca_lab.js',url).href);
  const planning = !!optimize && typeof optimize==='object';
  const canInspect = typeof module.Player.prepared_for_plan==='function' &&
    typeof module.Player.prototype.prepared_hardware_plan==='function';
  const fast = entry.browser && typeof DecompressionStream==='function' && (!planning || canInspect);
  const [bytes] = await Promise.all([
    fast ? checkedBytes(url,entry.browser,'.programs') : checkedBytes(url,entry,'.rumsim'),
    module.default(compiled?{module_or_path:compiled}:undefined),
  ]);
  const entity = (entry.hasControls ?? entry.panel != null) ? entry.entity : '';
  function plan(player) {
    if (!planning) return player;
    step(fast?4:3,hardwareText.planning);
    try {
      const profile=JSON.stringify(optimize);
      const result=fast ? player.prepared_hardware_plan(profile,hardwareText.samples) :
        player.hardware_plan(bytes,profile,hardwareText.samples);
      report(JSON.parse(result));
    } catch(error) {
      report({unavailable:String(error)});
    }
    return player;
  }
  if (!fast) return () => {
    step(2,optimize?hardwareText.compile:startup.preparation);
    return plan(new module.Player(bytes,entity,entry.preset,entry.links.length));
  };
  step(1);
  const stream = new Blob([bytes]).stream().pipeThrough(new DecompressionStream('gzip'));
  const programs = new Uint8Array(await new Response(stream).arrayBuffer());
  const digest = digestBytes(entry.sha256);
  return () => {
    step(2);
    const progress=stage=>step(stage==='binding'?3:4);
    const load=planning ? module.Player.prepared_for_plan : module.Player.prepared;
    return plan(load(programs,digest,entity,entry.preset,entry.links.length,progress));
  };
}
