import assert from 'node:assert/strict';
import test from 'node:test';
import {openModelicaViewport} from '../viewer/modelica-viewport.mjs';
import {displayPass} from '../viewer/modelica-textures.mjs';
import {surfaces} from '../viewer/gui-f16-deck.mjs';
import {Group, Mesh, PerspectiveCamera, PlaneGeometry} from '../viewer/vendor/three.module.mjs';
import {mountCockpitDisplays} from '../viewer/worlds/city/flight-displays.mjs';
import {helmetLayer} from '../viewer/match-helmet.mjs';

function globals(t) {
  return (name, value) => {
    const before = Object.getOwnPropertyDescriptor(globalThis, name);
    Object.defineProperty(globalThis, name, {configurable: true, value});
    t.after(() => before ? Object.defineProperty(globalThis, name, before) : delete globalThis[name]);
  };
}

// A GPU that takes every command and says when a frame is finished only if told to.
async function fixture(t) {
  const finish = [], submitted = [];
  const recorder = answers => new Proxy({}, {get: (_, name) => name === 'then' ? undefined : answers[name] ?? (() => undefined)});
  const pass = recorder({});
  const queue = {
    writeBuffer() {}, submit: commands => submitted.push(commands),
    onSubmittedWorkDone: () => new Promise((resolve, reject) => finish.push({resolve, reject})),
  };
  const texture = {createView: () => ({}), destroy() {}};
  const device = recorder({
    queue, lost: new Promise(() => {}),
    createShaderModule: () => ({getCompilationInfo: async () => ({messages: []})}),
    createRenderPipelineAsync: async () => ({}),
    createBuffer: ({size}) => ({getMappedRange: () => new ArrayBuffer(size), unmap() {}, destroy() {}}),
    createTexture: () => texture,
    createCommandEncoder: () => ({beginRenderPass: () => pass, finish: () => ({})}),
  });
  const replace = globals(t);
  replace('navigator', {gpu: {requestAdapter: async () => ({requestDevice: async () => device}), getPreferredCanvasFormat: () => 'rgba8unorm'}});
  replace('devicePixelRatio', 1);
  for (const [name, keys] of Object.entries({GPUShaderStage: ['VERTEX'], GPUTextureUsage: ['RENDER_ATTACHMENT'],
    GPUBufferUsage: ['STORAGE', 'COPY_DST', 'VERTEX', 'INDEX']})) replace(name, Object.fromEntries(keys.map((key, i) => [key, 1 << i])));
  const canvas = {clientWidth: 80, clientHeight: 60, getContext: () => ({configure() {}, getCurrentTexture: () => texture})};
  const viewport = await openModelicaViewport(canvas, '', [], new AbortController().signal);
  const draw = () => viewport.draw([0, 0, 0, 1, 0, 0, 0], [], [0, 0, 0]);
  return {canvas, draw, submitted, finish};
}

test('the viewport submits no third frame until the GPU finishes one', async t => {
  const {draw, submitted, finish} = await fixture(t);
  assert.deepEqual([draw(), draw(), draw(), draw()], [true, true, false, false]);
  assert.equal(submitted.length, 2);
  finish[0].resolve();
  await new Promise(setImmediate);
  assert.deepEqual([draw(), draw()], [true, false]);
  finish[1].reject(new Error('device lost'));
  await new Promise(setImmediate);
  assert.equal(draw(), true, 'a frame that fails is not waited for');
});

test('a resized viewport is drawn at once', async t => {
  const {canvas, draw} = await fixture(t);
  draw(); draw();
  assert.equal(draw(), false);
  canvas.clientWidth = 100;
  assert.equal(draw(), true);
});

test('the visor consumes projected contacts only when the shared display pass is ready', t => {
  const replace = globals(t), controller = new AbortController();
  const memory = new WebAssembly.Memory({initial: 1});
  let ready = false, reads = 0, paints = 0, released = false;
  const context = {configure() {}, unconfigure() { released = true; }};
  const canvas = {getContext: () => context, setAttribute() {}, remove() {}};
  replace('document', {createElement: () => canvas});
  replace('devicePixelRatio', 2);
  const root = {closest: () => null, append() {}};
  const runtime = {visorView: () => [10, 15, 800, 600, 2, 2]};
  const display = helmetLayer(root, runtime, controller.signal);
  const projected = Float32Array.of(1, -2, -1, 1234, 3);
  const markers = {contactRows() { reads++; return projected; }};
  const deck = {
    memory, visor_contacts: () => 64, visor_size: () => 40,
    visor_draw(...args) {
      assert.deepEqual(args, [400, 300, 0, 300, 10, 15, projected.length, 800, 600, 2, 2, true]);
      assert.deepEqual(new Float32Array(memory.buffer, 64, projected.length), projected);
      return 128;
    },
  };
  const pass = {ready: () => ready, overlay(ctx, data) {
    assert.equal(ctx, context);
    assert.equal(data.byteOffset, 128);
    assert.equal(data.byteLength, 40);
    paints++;
  }};
  const frame = visible => display(visible && markers, 400, 300, new PerspectiveCamera(), {}, deck, pass);
  frame(true);
  assert.equal(reads, 0);
  ready = true;
  frame(true);
  assert.equal(canvas.hidden, false);
  ready = false;
  frame(true);
  assert.equal(reads, 1);
  assert.equal(paints, 1);
  frame(false);
  assert.equal(canvas.hidden, true);
  controller.abort();
  assert.equal(released, true);
});

test('cockpit surfaces share a device and one display submission through viewport changes', async t => {
  const replace = globals(t);
  const live = new Set(), batches = [];
  let lost, cpu = 0, pending = [];
  const device = {lost: new Promise(resolve => { lost = resolve; }), destroy: () => assert.fail('borrowed device')};
  class Canvas {
    cloneNode() { return Object.assign(new Canvas(), this); }
    getContext(kind) {
      assert.equal(kind, 'webgpu');
      return {canvas: this, configure: options => {
        assert.equal(options.device, device);
        assert.equal(options.alphaMode, 'premultiplied');
        live.add(this);
      }, unconfigure: () => live.delete(this)};
    }
  }
  replace('document', {createElement: () => new Canvas()});
  replace('navigator', {});
  replace('GPUTextureUsage', {RENDER_ATTACHMENT: 1, COPY_DST: 2, COPY_SRC: 4});
  const model = new Group(), camera = new PerspectiveCamera(), controller = new AbortController();
  for (const {mesh} of surfaces) model.add(Object.assign(new Mesh(new PlaneGeometry()), {name: mesh}));
  const pass = {
    device, paint(map, index, _, target) {
      assert.equal(map.image.width, surfaces[index].width);
      assert.equal(map.image.height, surfaces[index].height);
      if (target) assert.equal(target.canvas, map.image);
      pending.push(!!target);
    },
    flush() { batches.push(pending); pending = []; },
  };
  let visible = true;
  const api = {
    // A HUD tick is due, but only an invalidated target is due for a panel update.
    runtime: {displayFrame: inputs => visible ? [1, 1, inputs[6]] : [0, 0, 0]},
    update(_hover, _pressed, _east, _north, all, changed) {
      const layers = surfaces.map((_, i) => ({
        brightness: 1, paint: i === 0 || (all && changed), video: 0, radius: 0, angle: 0,
      }));
      return {state: {layers, gain: 1, contrast: 1, flood: 0, lamp: 0}, lamps: [], distance: 0};
    },
    displayList: i => i, pixels: () => { cpu++; },
  };
  const viewport = {selected: true};
  const deck = mountCockpitDisplays(model, model, () => 0, controller.signal, {}, {}, {}, {viewport});
  const frame = (changed = false) => deck.draw(camera, api, 0, 0, false, changed);
  frame();
  assert.equal(deck.displayPass(), null, 'wait for a loading viewport');
  pass.ready=()=>false;
  viewport.displays = pass;
  frame();
  assert.equal(batches.length,0,'a full viewport queue defers cockpit work');
  pass.ready=()=>true;
  frame();
  assert.deepEqual(batches.pop(), surfaces.map(() => false), 'first ready frame paints all surfaces');
  frame();
  assert.deepEqual(batches.pop(), [false], 'a clean HUD tick reuses the panel textures');
  pass.ready = () => false;
  frame(true);
  pass.ready = () => true;
  frame();
  assert.deepEqual(batches.pop(), surfaces.map(() => false), 'deferred input reaches the next ready frame');
  deck.draw(camera, undefined, 0, 0, false, false);
  frame();
  assert.deepEqual(batches.pop(), surfaces.map(() => false), 'reattaching the deck invalidates every surface');
  visible = false;
  frame();
  assert.equal(batches.length, 0);
  visible = true;
  frame();
  assert.deepEqual(batches.pop(), surfaces.map(() => false), 'returning to the cockpit refreshes all surfaces');
  const replacement = {...pass};
  viewport.displays = replacement;
  frame();
  assert.deepEqual(batches.pop(), surfaces.map(() => false), 'a replacement target needs its own textures');
  viewport.displays = undefined;
  frame();
  assert.equal(batches.length, 0);
  viewport.displays = replacement;
  frame();
  viewport.selected = false;
  viewport.displays = undefined;
  frame();
  assert.equal(deck.displayPass().device, device);
  assert.equal(live.size, surfaces.length);
  assert.deepEqual(batches, [surfaces.map(() => false), surfaces.map(() => true)]);
  assert.equal(cpu, 0);
  lost();
  await Promise.resolve();
  frame();
  assert.equal(cpu, surfaces.length, 'device loss restores software displays');
  assert.equal(live.size, 0);
  controller.abort();
});

test('moving charts use true heading on a rotated runway and follow each powered panel', t => {
  const replace=globals(t), controller=new AbortController();
  const model=new Group(), camera=new PerspectiveCamera(), requests=[], backgrounds=[];
  const credit={remove(){this.removed=true;}};
  const district={frame:{angle:Math.PI/2},flightMap:{
    credit:()=>credit,
    cockpit(...args){requests.push(args);return {canvas:map,revision:3};},
  }};
  const map={width:768,height:768};
  replace('document',{createElement:()=>({}),querySelector:()=>({append(){}})});
  const displays={paint(_,i,backdrop){backgrounds[i]=backdrop;},flush(){}};
  let active=true;
  const layers=surfaces.map(()=>({paint:1,brightness:1,angle:0,radius:0}));
  for(const index of [1,2])model.add(Object.assign(new Mesh(new PlaneGeometry()),{name:surfaces[index].mesh}));
  layers[1].radius=1852;
  layers[2].radius=5556;
  layers[2].angle=Math.PI/4;
  const api={
    runtime:{displayFrame:()=>[active,1,1],displayChart:(_angle,radius)=>[0,1,radius,0,0,0,4,14,21,.54]},
    update:()=>({state:{layers},lamps:[],distance:0}),
    displayList:i=>i,
  };
  const deck=mountCockpitDisplays(model,model,name=>name==='hudHeading'?315:-1,
    controller.signal,{},{},{},{district,viewport:{selected:true,displays}});
  const draw=()=>deck.draw(camera,api,0,0,false,false);
  assert.equal(deck.read('hudHeading'),45);
  assert.equal(deck.read('crashTime'),-1);
  draw();
  assert.deepEqual(requests,[[true,1852,0,1852,1],[true,5556,Math.PI/4,5556,2]]);
  assert.deepEqual(backgrounds[2].images,[{image:map,revision:3,rect:[0,0,1,1]}]);
  assert.deepEqual(backgrounds[2].turn,[1,0], 'live maps already rotate their runway labels');
  layers[2].radius=0;
  draw();
  assert.deepEqual(requests.at(-1),[false,0,0,0,2]);
  assert.equal(credit.hidden,false);
  active=false;
  draw();
  assert.deepEqual(requests.at(-1),[false,0,0,0,1]);
  assert.equal(credit.hidden,true);
  active=true;
  draw();
  controller.abort();
  assert.deepEqual(requests.at(-1),[false,0,0,0,1]);
  assert.ok(credit.removed);
});

test('a live chart refreshes only changed pixels on the same GPU texture', async t => {
  const replace=globals(t), uploads=[];
  replace('fetch',async()=>({ok:true,text:async()=>''}));
  replace('GPUTextureUsage',{RENDER_ATTACHMENT:1,TEXTURE_BINDING:2,COPY_SRC:4,COPY_DST:8});
  replace('GPUBufferUsage',{UNIFORM:1,COPY_DST:2,VERTEX:4});
  const pass={setPipeline(){},setBindGroup(){},setVertexBuffer(){},draw(){},end(){}};
  const device={
    queue:{writeBuffer(){},submit(){},copyExternalImageToTexture(_,target){uploads.push(target.texture);}},
    createRenderPipelineAsync:async()=>({getBindGroupLayout(){}}),
    createCommandEncoder:()=>({beginRenderPass:()=>pass,finish(){}}),
    createTexture:()=>({createView(){}}), createBuffer:({size})=>({size}),
    createShaderModule(){},createSampler(){},createBindGroup(){},
  };
  const deck=await displayPass(device,new AbortController().signal);
  const target={image:{width:512,height:512},addEventListener(){}};
  const image={width:768,height:768};
  for(const revision of [0,0,1,1,2]){
    deck.paint(target,[],{images:[{image,revision,rect:[0,0,1,1]}]});
    deck.flush();
  }
  assert.equal(uploads.length,3);
  assert.equal(new Set(uploads).size,1);
});
