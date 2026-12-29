import {catalogLanding} from './catalog-landing.mjs';

async function player(address) {
  document.getElementById('worldPicker').href = catalogLanding(new URL('./',address)).href;
  const params=address.searchParams;
  const build=params.has('build') ? (await import('./renderer-choice.mjs')).sessionBuild(params) : null;
  if(build?.calibrate) {
    const {deploymentProfile}=await import('./frame-queue.mjs');
    const {hardwareText}=await import('./gui-launcher.mjs');
    const status=document.getElementById('viewStatus');
    status.hidden=false;
    status.textContent=hardwareText.optimize;
    if(!await deploymentProfile()){
      status.textContent=hardwareText.calibration;
      try{
        const {measureHardware}=await import('./weather-model.mjs');
        await measureHardware(AbortSignal.timeout(30000),()=>{});
      }catch(error){console.warn('Keeping the default execution plan',error);}
    }
    status.textContent=hardwareText.optimize;
  }
  const {openEmptyWorld} = await import('./empty-world.mjs');
  await openEmptyWorld(document.getElementById('view'),document.getElementById('resetView'));
  document.getElementById('viewStatus').hidden=true;
}

async function start(address) {
  if (!document.body.hasAttribute('data-core-only')) {
    const landing = catalogLanding(address);
    if (landing) return location.replace(landing);
    const params = address.searchParams;
    if (!params.has('placement') && !params.has('empty')) {
      if (document.body.hasAttribute('data-catalog')) {
        const {bookmark} = await import('./launch-catalog.mjs');
        return location.replace(await bookmark(address));
      }
      const direct = ['agibot','boat','control','demo','fleet','join','menu','room','runtime','system','view'];
      if (direct.some(key=>params.has(key))) {
        const route = new URL('./ocean.html', address);
        route.search = address.search;
        route.hash = address.hash;
        return location.replace(route);
      }
    }
  }
  await player(address);
}

try {
  await start(new URL(location.href));
} catch (error) {
  const status = document.getElementById('viewStatus');
  status.textContent = 'Unable to open scene. ' + error.message;
  status.hidden = false;
}
