// Replay the live Ocean viewer. Read back the overlay as well as the sample
// counts so a transparent drawing buffer cannot pass the inspection checks.
import assert from 'node:assert/strict';
import {mkdir} from 'node:fs/promises';
import {createRequire} from 'node:module';
import {join} from 'node:path';

const [address, mode='three', scenario]=process.argv.slice(2);
const backends={three:'three',raster:'modelica-ocean-webgpu',ray:'modelica-ocean-ray'};
if(!address || !Object.hasOwn(backends,mode) || (scenario && scenario!=='fidelity')) {
  throw Error('Usage: node packages/lab/check-ocean-inspection.mjs SIM_URL [three|raster|ray] [fidelity]');
}
const url=new URL(address);
url.search=new URLSearchParams({
  placement:'Worlds.Ocean.World',entity:'Entities.Hobie16.Plant',spawn:'launch',
  renderer:mode==='three'?'three':'modelica',
});
if(mode!=='three') url.searchParams.set('method',mode);
if(scenario==='fidelity') url.searchParams.set('fidelity','surrogate');
const {chromium}=createRequire(import.meta.url)(process.env.PLAYWRIGHT_MODULE ?? 'playwright-core');
const out=process.env.PLACEMENT_SHOTS;
if(out) await mkdir(out,{recursive:true});
const browser=await chromium.launch({
  executablePath:process.env.PLAYWRIGHT_CHROMIUM_EXECUTABLE,
  headless:!process.env.SHOW_BROWSER,
  args:['--mute-audio',...(process.env.PLAYWRIGHT_CHROMIUM_ARGS??'').split(' ').filter(Boolean)],
});
try {
  const page=await browser.newPage({viewport:{width:1280,height:720}});
  const errors=[];
  page.on('pageerror',e=>errors.push(e.message));
  page.on('response',r=>{if(r.status()>=400) errors.push(r.status()+' '+r.url());});
  const button=id=>page.locator('[data-action="'+id+'"]:visible').first();
  const press=id=>button(id).click();
  async function shot(name) {
    const png = await page.screenshot(out ? {path:join(out,mode+'-'+name+'.png')} : {});
    // A visible 2D inspection canvas can hide a failed WebGL surface. Sample
    // the unobstructed sky and sea in the browser's composited frame.
    const variation = await page.evaluate(async data => {
      const bitmap = new Image();
      bitmap.src = data;
      await bitmap.decode();
      const ctx = new OffscreenCanvas(24,36).getContext('2d',{willReadFrequently:true});
      ctx.drawImage(bitmap, bitmap.width*.82, bitmap.height*.12, bitmap.width*.16,
        bitmap.height*.74, 0,0,24,36);
      const pixels = ctx.getImageData(0,0,24,36).data;
      const colors = new Set();
      for (let i=0; i<pixels.length; i+=4) {
        colors.add((pixels[i]>>3)*1024+(pixels[i+1]>>3)*32+(pixels[i+2]>>3));
      }
      return colors.size;
    },'data:image/png;base64,'+png.toString('base64'));
    assert.ok(variation>8, 'Missing sky and sea in '+mode+' '+name+' ('+variation+' colors)');
  }
  async function trim() {
    await press('controls');
    const bank = name => page.getByText(name, {exact:true}).first().click();
    await bank('Sail trim');
    const rig = page.getByLabel('Sail aerodynamics', {exact:true});
    const value = label => page.locator('dt', {hasText:label}).locator('xpath=following-sibling::dd').first();
    const verified = async (mode, label) => {
      await page.getByText(label,{exact:true}).and(page.locator('dd')).waitFor({timeout:12000});
      assert.equal(await rig.inputValue(), String(mode));
    };
    await verified(0, 'Panel');
    await page.keyboard.press('Digit7');
    await verified(1, 'Steady lattice');
    await rig.selectOption('2');
    await verified(2, 'Unsteady lattice');
    await rig.selectOption('0');
    await verified(0, 'Panel');
    const set = async (label,key) => {
      const slider = page.getByRole('slider',{name:label,exact:true});
      await slider.press(key);
    };
    const settle = async (label,min,max) => {
      await page.waitForFunction(([label,min,max]) => {
        const node = Array.from(document.querySelectorAll('dt')).find(n => n.textContent === label);
        const actual = Number.parseFloat(node?.nextElementSibling?.textContent);
        return actual >= min && actual <= max;
      },[label,min,max],{timeout:20000});
      console.log(label,await value(label).textContent());
    };
    for (const end of [true,false]) {
      const key = end?'End':'Home';
      await set('Mainsail outhaul',key);
      await set('Downhaul',key);
      if(end) {
        await settle('Clew offset',6,6.4);
        await settle('Downhaul load',730,752);
      } else {
        await settle('Clew offset',-11.8,-11.4);
        await settle('Downhaul load',0,20);
      }
      await shot(end?'hauled':'eased');
    }
    await bank('Deck');
    await set('Jib halyard','End');
    await settle('Halyard load',1,1e6);
    const toggle = id => page.locator('[data-control="'+id+'"] button').first();
    const pressed = async (id, on) => {
      await page.waitForFunction(([id,on]) => {
        const node = document.querySelector('[data-control="'+id+'"] button');
        return node?.getAttribute('aria-pressed') === String(on);
      },[id,on],{timeout:12000});
    };
    await pressed('deckManual',false);
    await pressed('jibManual',false);
    await set('Jib sheet','Home');
    await pressed('jibManual',true);
    await pressed('deckManual',false);
    await settle('Jib haul (− port)',-100,-95);
    await set('Jib sheet','End');
    await settle('Jib haul (− port)',95,100);
    await toggle('jibManual').click();
    await pressed('jibManual',false);
    await set('Main traveler','End');
    await pressed('deckManual',true);
    await pressed('jibManual',false);
    await shot('travelers');
    await toggle('deckManual').click();
    await bank('Crew');
    await pressed('crewManual',false);
    await pressed('showCrew',true);
    await set('Forward or aft','Home');
    await pressed('crewManual',true);
    await set('Port or starboard','End');
    await settle('Forward',-.73,-.65);
    await settle('Hike',95,100);
    await shot('crew');
    await toggle('showCrew').click();
    await pressed('showCrew',false);
    await shot('no-crew');
    await toggle('showCrew').click();
    await toggle('crewManual').click();
    await pressed('crewManual',false);
    await press('close');
  }
  async function physics() {
    await press('instruments');
    if(!await button('physics').count()) await press('diagnostics');
  }
  async function check(samples,panels=42) {
    await page.waitForFunction(([s,p])=>{
      const c=document.querySelector('canvas.scene-inspection');
      return c && !c.hidden && Number(c.dataset.waveSamples||0)===s && Number(c.dataset.panels)===p;
    },[samples,panels],{timeout:12000});
    const drawn=await page.locator('canvas.scene-inspection').evaluate(c=>{
      const rgba=c.getContext('2d').getImageData(0,0,c.width,c.height).data;
      let count=0;
      for(let i=3;i<rgba.length;i+=4) if(rgba[i]) count++;
      return count;
    });
    assert.ok(drawn>500,'Missing overlay pixels in '+mode);
    console.log({samples,panels,drawn});
  }
  async function live(id) {
    await page.waitForFunction(id=>{
      const view=document.querySelector('canvas[data-session="live"]');
      return view?.dataset.fidelity===id && Number(view.dataset.time)>0;
    },id,{timeout:240000});
    assert.equal(new URL(page.url()).searchParams.get('fidelity'),id==='full'?null:id);
    assert.equal(await page.evaluate(()=>document.body.dataset.renderer||'three'),backends[mode]);
  }
  async function changeModel() {
    await press('settings');
    await press('graphics');
    const menu=button('fidelity');
    assert.equal(await menu.inputValue(),'surrogate');
    const options=await menu.locator('option').evaluateAll(nodes=>nodes.map(n=>n.value));
    assert.deepEqual(options.sort(),['full','low','medium','surrogate']);
    const doc=await page.evaluateHandle(()=>document);
    const quality=await button('quality').inputValue();
    const speed=await button('speed').inputValue();
    const count=()=>page.locator('select[data-action="inspectPart"] option').count();
    const before=await count();
    await shot('fidelity');
    for (const id of ['medium','low','surrogate','full']) {
      const t=performance.now();
      await menu.selectOption(id);
      await live(id);
      assert.ok(await doc.evaluate(d=>d===document),'Unexpected browser navigation');
      assert.equal(await menu.inputValue(),id);
      assert.equal(await button('speed').inputValue(),speed);
      assert.equal(await button('quality').inputValue(),quality);
      if(id==='surrogate') assert.equal(await count(),before,'Duplicated inspection entries');
      await shot('fidelity-'+id);
      console.log({mode,id,delayMs:Math.round(performance.now()-t)});
    }
    await doc.dispose();
    await press('close');
  }
  const start=performance.now();
  await page.goto(url.href);
  await live(scenario==='fidelity'?'surrogate':'full');
  await page.waitForFunction(backend=>(document.body.dataset.renderer||'three')===backend,backends[mode]);
  console.log({mode,liveMs:Math.round(performance.now()-start)});
  if(scenario==='fidelity') await changeModel();
  await trim();
  await physics();
  await button('inspectPart').selectOption({label:'Main panel 9'});
  await check(625);
  assert.equal(await button('panelPressure').getAttribute('aria-pressed'),'true');
  await press('close');
  await shot('pressure');
  await physics();
  await button('inspectPart').selectOption({label:'Starboard water · 9'});
  await check(24);
  await press('waterGrid');
  await check(0);
  assert.equal(await button('inspectPart').inputValue(),'overview');
  await press('waterGrid');
  for(const [layer,size] of Object.entries({surface:625,wind:625,swell:625,auto:24,pontoons:24,near:2401,contours:2401,all:3675})) {
    await button('waveLayer').selectOption(layer);
    await check(size);
    if (['near','contours','all'].includes(layer)) {
      const result=await page.locator('canvas.scene-inspection').evaluate(c=>({
        range:c.dataset.wakeRange.split(',').map(Number), lines:Number(c.dataset.wakeLines)
      }));
      console.log({layer,...result});
      const [min,max]=result.range;
      assert.ok(Number.isFinite(min) && Number.isFinite(max) && min<=0 && max>=0);
      if(layer==='contours') await shot('contours');
    }
  }
  await press('sailPanels');
  await check(3675,0);
  await press('sailPanels');
  await press('airFlow');
  await press('currentFlow');
  await press('close');
  await check(3675);
  await shot('waves');
  await physics();
  await press('physics');
  await page.waitForSelector('canvas.scene-inspection',{state:'hidden'});
  assert.deepEqual(errors,[]);
} finally {
  await browser.close();
}
