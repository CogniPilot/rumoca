// The solver stays off the render thread. A completed frame acknowledges one step.
import {beginWorkerJob} from './worker-profile.mjs';
let player, nextDetail = 0;

async function start({entry,version,solids}) {
  if (!/^[a-f0-9]{64}$/.test(entry.sha256) || !/^[a-f0-9]{16}$/.test(version)) {
    throw Error('Invalid session identity.');
  }
  const url = new URL('./sessions/',import.meta.url);
  const module = await import(new URL(version + '/rumoca_view.js',url).href);
  const [response] = await Promise.all([fetch(new URL(entry.sha256 + '.rumsim',url)),module.default()]);
  if (!response.ok) throw Error('Could not load the prepared model.');
  const bytes = new Uint8Array(await response.arrayBuffer());
  const digest = new Uint8Array(await crypto.subtle.digest('SHA-256',bytes));
  if (bytes.length !== entry.bytes || digest.some((x,i) => x !== parseInt(entry.sha256.slice(i*2,i*2+2),16))) {
    throw Error('Damaged session image.');
  }
  postMessage({phase:'Initializing Modelica'});
  const entity = (entry.hasControls ?? entry.panel != null) ? entry.entity : '';
  player = new module.Player(bytes, entity,entry.preset,entry.links.length);
  if (solids) player.mount_scenery(solids);
  sendFrame(0,{keys:player.keys(),shortcuts:player.shortcuts(),help:player.help(),receipt:player.receipt()});
}

function sendFrame(requested,info) {
  const dt = player.interval(requested);
  const start = performance.now();
  const job = beginWorkerJob('Modelica step',dt*1000);
  const poses = player.frame(dt);
  job?.phase('Modelica step','solve');
  job?.finish();
  const wall = (performance.now() - start) / 1000;
  player.observe(dt,wall);
  const swept = player.swept_links();
  const detail = start >= nextDetail || !dt ? player.instrument_detail() : undefined;
  if (detail != null) nextDetail = start + 100;
  postMessage({poses,info,limited:dt < requested,solids:player.active_solids(),
    time:player.time(),status:player.status(),swept,detail},[poses.buffer]);
}

self.onmessage = async ({data}) => {
  try {
    if (data.entry) await start(data);
    else if (data.code) player.key(data.code,data.down);
    else if (data.blur) player.blur();
    else if (data.reset) {
      player.key('Home',true);
      player.key('Home',false);
      sendFrame(0);
    } else sendFrame(data.dt);
  } catch (error) {
    postMessage({error:error?.message ?? String(error)});
    close();
  }
};
