import {CloudTravel,conditions,ForecastClock,forecastForm,ForecastMode,HourlyForecast,OverrideTime} from '../viewer/gui-actions.mjs';
import {numericFields} from '../viewer/gui-form.mjs';
import test from 'node:test';
import {readFileSync} from 'node:fs';
import assert from 'node:assert/strict';
import {clearWeather, decodeWeather, weatherAt, weatherFields, windSettings} from '../viewer/weather-timeline.mjs';
import {loadOceanStartupWeather, loadStartupWeather} from '../viewer/weather-provider.mjs';

test('catalog weather replay is opt-in and shares Ocean’s same-origin loader', async t => {
  const page = new URL('https://example.org/lab/sim/');
  const path = new URL('../../../crates/rumoca-lab-bevy/tests/weather-replay.json', import.meta.url);
  const file = readFileSync(path, 'utf8');
  const signal = new AbortController().signal;
  const fetch = t.mock.method(globalThis, 'fetch', async (url, options) => {
    assert.equal(url.href, 'https://example.org/lab/replay.json');
    assert.equal(options.signal, signal);
    return new Response(file);
  });
  assert.equal(await loadStartupWeather(page, signal), undefined);
  page.searchParams.set('weather', 'live');
  assert.equal(await loadOceanStartupWeather(page, signal), undefined);
  page.searchParams.set('weatherFile', '../replay.json');
  for (const load of [loadStartupWeather, loadOceanStartupWeather]) {
    assert.deepEqual(await load(page, signal), decodeWeather(JSON.parse(file)));
  }
  page.searchParams.set('weatherFile', 'https://other.example/replay.json');
  await assert.rejects(loadStartupWeather(page, signal), /alongside/);
  assert.equal(fetch.mock.callCount(), 2);
});

test('desktop replay fixture samples the same quick wind, edits and rewind in Lab', () => {
  const path = new URL('../../../crates/rumoca-lab-bevy/tests/weather-replay.json', import.meta.url);
  const timeline = decodeWeather(JSON.parse(readFileSync(path, 'utf8')));
  const quick = values => windSettings(values, '9', 'site');
  for (const [seconds, east, north, rain, visibility] of [
    [0, 5.4, 7.2, 0, 24000], [10 - 1e-10, 8, 7.2, 0, 24000], [20, 8, 7.2, 18, 950],
    [30, -5.4, 7, 5, 950], [45, -5.4, 7, 0, 12000], [0, 5.4, 7.2, 0, 24000],
  ]) {
    const {sampleTime} = ForecastClock({utc:timeline.epoch, seconds});
    const {utc, values} = weatherAt(timeline, sampleTime, clearWeather, quick);
    assert.equal(utc, 1783011600 + seconds);
    assert.ok(Math.abs(values.east - east) + Math.abs(values.north - north) < 1e-10);
    assert.deepEqual([values.rain, values.visibility], [rain, visibility]);
  }
});

test('pinned weather replays valid-time changes and timed overrides', () => {
  const snapshot = decodeWeather({version: 1, source: 'Recorded forecast', epoch: 100,
    frames: [
      {utc: 100, values: {...clearWeather, east: 4}},
      {utc: 110, values: {...clearWeather, east: -4, snow: 1}},
    ],
    overrides: [
      {time: 3, values: {rain: 18}},
      {time: 5, clear: true, values: {}},
    ]});
  const run = () => [0, 3, 5, 10, 30].map(time => weatherAt(snapshot, time, clearWeather));
  const values = run();
  assert.deepEqual(values, run());
  assert.deepEqual(values.map(state => state.next), [3, 5, 10, Infinity, Infinity]);
  assert.deepEqual(values.map(({values}) => [values.east, values.rain, values.snow]),
    [[4, 0, 0], [4, 18, 0], [4, 0, 0], [-4, 0, 1], [-4, 0, 1]]);
});

test('site weather uses the native clock, clear sky defaults and local wind before editing', () => {
  const site = {east:-2,north:3,low:.25,visibility:0};
  const timeline = {epoch:100,frames:[],overrides:[]};
  const {utc,values,next} = weatherAt(timeline,3.25,site);
  assert.equal(utc,103.25);
  assert.equal(next,Infinity);
  assert.deepEqual(values,{...site,kelvin:288.15,rain:0,snow:0,hail:0,middle:0,high:0,visibility:24000});
  assert.equal(weatherAt(timeline,3.25,{...site,visibility:350}).values.visibility,350);
  assert.equal(ForecastClock({utc,seconds:3.25}).epoch,100);
});

test('hourly report units and older weather records use the same physical field domains', () => {
  const report = HourlyForecast({celsius:-3,snowDepth:.7,lowPercent:25,middlePercent:0,highPercent:100});
  assert.deepEqual(report,{kelvin:270.15,snow:1,low:.25,middle:0,high:1});
  const values = {...report,rain:0,east:1,north:-1};
  const decode = edits => decodeWeather({version:1,frames:[{utc:0,values}],overrides:[{time:1,values:edits}]});
  const frame = decode({}).frames[0];
  assert.deepEqual(Object.keys(frame.values),weatherFields);
  assert.deepEqual(frame.values,{...values,hail:0,visibility:24000});
  for (const [key,value] of Object.entries({low:-.1,middle:1.1,high:-1,rain:-1,snow:-1,hail:-1,
    kelvin:0,visibility:0,east:Infinity,unknown:1})) {
    assert.throws(()=>decode({[key]:value}),new RegExp('Invalid weather field '+key));
  }
});

test('observation and edit boundaries honor file order, clears, quick settings and rewind', () => {
  const timeline = decodeWeather({version:1,epoch:90,
    frames:[{utc:100,values:clearWeather},{utc:110,values:{...clearWeather,east:2}}],
    overrides:[{time:20,values:{east:14}},{time:20,clear:true,values:{rain:5}},{time:20,values:{snow:2}}]});
  const sample = t => weatherAt(timeline,t,clearWeather,({east})=>({east:east+1}));
  const early = sample(0);
  assert.deepEqual([early.validUtc,early.next,early.values.east],[100,20,1]);
  assert.equal(sample(20-1e-10).values.east,1);
  const {sampleTime} = ForecastClock({utc:110,seconds:20-1e-10});
  const changed = sample(sampleTime);
  assert.deepEqual([changed.validUtc,changed.next],[110,Infinity]);
  assert.deepEqual(changed.values,{...clearWeather,east:3,rain:5,snow:2});
  assert.deepEqual(sample(0),early);
});

test('weather files reject missing and out-of-order observations', () => {
  assert.throws(() => decodeWeather({version: 1, frames: [{utc: 100, values: {rain: 1}}]}), /Invalid weather field/);
  assert.throws(() => decodeWeather({version: 1, frames: [{utc: 100, values: clearWeather},
    {utc: 99, values: clearWeather}]}), /must increase/);
});

test('wind controls preserve the other component of a forecast and use bearings from north', () => {
  const wind={east:3,north:4};
  assert.deepEqual(windSettings(wind,'site','site'),wind);
  const check=(speed,bearing,e,n)=>{
    const {east,north}=windSettings(wind,speed,bearing);
    assert.ok(Math.hypot(east-e,north-n)<1e-10);
  };
  check('10','site',6,8);
  check('site','90',-5,0);
  check('0','site',0,0);
  check('9','270',9,0);
  assert.equal(windSettings({east:0,north:0},'12','site').north,-12);
});

test('the Modelica forecast form converts display units and clamps at the declared limits', () => {
  const values={temperature:16.85,low:57,middle:210,wind:12,rain:-1,visibility:0};
  const {low,speed,...data}=numericFields(forecastForm,k=>values[k]);
  assert.deepEqual(data,{kelvin:290,middle:1,rain:0,visibility:1});
  assert(Math.abs(low-.57)<1e-12);
  assert(Math.abs(speed-12*1852/3600)<1e-12);
  assert.equal(new Set(forecastForm.map(field=>field.control)).size,forecastForm.length);
});

test('forecast source and clock ownership follow available observations and explicit UTC', () => {
  const mode = changes => ForecastMode({live:0,pinned:0,hasOrigin:0,clockSet:0,chosenUtc:0,
    editCount:0,clears:0,changes:0,elapsed:0,lastDue:0,...changes});
  assert.deepEqual(mode({live:1}),mode({}));
  assert.equal(mode({}).manual,1);
  assert.equal(mode({}).controlled,0);
  const live = {live:1,hasOrigin:1};
  assert.deepEqual(mode(live),{manual:0,fetch:1,showFile:0,syncClock:1,pollMs:900000,controlled:1,hasClock:1});
  assert.equal(mode({...live,chosenUtc:1}).syncClock,0);
  assert.deepEqual(mode({pinned:1,clockSet:1}),{
    manual:0,fetch:0,showFile:1,syncClock:0,pollMs:0,controlled:1,hasClock:1,
  });
  const clear = {editCount:2,clears:1,lastDue:5};
  assert.equal(mode({...clear,elapsed:5}).controlled,0);
  assert.equal(mode({...clear,elapsed:4}).controlled,1);
  assert.equal(mode({...clear,elapsed:6,changes:1}).controlled,1);
  assert.equal(mode({...clear,elapsed:6,pinned:1}).controlled,1);
});

test('weather edits start on a centisecond without slipping a tick at a rounded boundary', () => {
  const schedule=(elapsed,delaySeconds)=>OverrideTime({elapsed,delaySeconds}).due;
  assert.equal(OverrideTime({elapsed:0,delaySeconds:-.01}).accepted,0);
  assert.equal(OverrideTime({elapsed:0,delaySeconds:0}).accepted,1);
  assert.equal(schedule(.1,.2),.3);
  assert.equal(schedule(.999,0),1);
  assert.equal(schedule(40,.0001),40.01);
});

test('scheduled weather edits take precedence over quick settings until cleared', () => {
  const timeline={epoch:0,frames:[{utc:0,values:{...clearWeather,east:1}}],
    overrides:[{time:2,values:{rain:4,east:5}},{time:5,values:{},clear:true}]};
  const sample=time=>weatherAt(timeline,time,clearWeather,()=>({...conditions.storm,east:3})).values;
  assert.equal(sample(0).rain,18);
  assert.equal(sample(3).rain,4);
  assert.equal(sample(3).east,5);
  assert.equal(sample(6).east,3);
  assert.equal(sample(6).rain,18);
  assert.equal(timeline.frames[0].values.east,1);
});

test('cloud travel follows simulation time across wind edits, pause and rewind', () => {
  let priorEast=0,priorNorth=0,previous=0;
  function update(seconds,east,north,storm=0) {
    const motion=CloudTravel({seconds,previous,priorEast,priorNorth,east,north,storm});
    previous=seconds;
    priorEast=motion.driftEast;
    priorNorth=motion.driftNorth;
    return [priorEast,priorNorth,motion.flash];
  }
  assert.deepEqual(update(0,0,1,1),[0,0,1]);
  assert.deepEqual(update(4,0,1),[0,4,0]);
  assert.deepEqual(update(5,1,0),[1,4,0]);
  assert.deepEqual(update(5,20,40),[1,4,0]);
  assert.deepEqual(update(0,1,0),[0,0,0]);
});
