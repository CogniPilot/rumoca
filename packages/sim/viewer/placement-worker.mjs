// The solver stays off the render thread. A completed frame acknowledges one step.
import {beginWorkerJob} from './worker-profile.mjs';
let player;

async function start({entry,version,solids}) {
  if (!/^[a-f0-9]{64}$/.test(entry.sha256) || !/^[a-f0-9]{16}$/.test(version)) {
    throw Error('Invalid session identity.');
  }
  const url = new URL('./sessions/',import.meta.url);
  const module = await import(new URL(version + '/rumsim_session.js',url).href);
  const [response] = await Promise.all([fetch(new URL(entry.sha256 + '.rumsim',url)),module.default()]);
  if (!response.ok) throw Error('Could not load the prepared model.');
  const bytes = new Uint8Array(await response.arrayBuffer());
  const digest = new Uint8Array(await crypto.subtle.digest('SHA-256',bytes));
  if (bytes.length !== entry.bytes || digest.some((x,i) => x !== parseInt(entry.sha256.slice(i*2,i*2+2),16))) {
    throw Error('Damaged session image.');
  }
  postMessage({phase:'Initializing Modelica'});
  const gui = entry.panel ? JSON.stringify(entry.panel) : '';
  player = new module.Player(bytes,gui,entry.preset,entry.links.length);
  if (solids) player.mount_scenery(solids);
  sendFrame(0,{keys:player.keys(),shortcuts:JSON.parse(player.shortcuts()),help:player.help(),receipt:JSON.parse(player.receipt())});
}

function sendFrame(dt,info) {
  const job = beginWorkerJob('Modelica step',dt*1000);
  const poses = player.frame(dt);
  job?.phase('Modelica step','solve');
  job?.finish();
  postMessage({poses,info,solids:player.active_solids(),time:player.time(),status:player.status()},[poses.buffer]);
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
