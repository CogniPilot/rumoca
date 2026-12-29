import {groundParameters} from './microduck-ground.mjs';
import {coSimulationClock,requireDirectCoSimulation} from './fmi3/co-simulation.mjs';

// The direct browser runtime and the component use the same FMI 3 plant.
export async function prepareMicroduckDirect(base, files) {
  const asset = name => new URL(files[name].file, base);
  async function read(name) {
    const reply = await fetch(asset(name), {integrity: files[name].integrity});
    if (!reply.ok) throw Error('Could not load MicroDuck browser ' + name);
    return reply;
  }
  const [metadata, {default: create}, wasm] = await Promise.all([
    read('metadata').then(reply => reply.json()),
    import(asset('module')),
    read('wasm').then(reply => reply.headers.get('Content-Type')?.includes('application/wasm')
      ? WebAssembly.compileStreaming(reply) : reply.arrayBuffer().then(buffer => WebAssembly.compile(buffer))),
  ]);
  requireDirectCoSimulation(metadata,'MicroDuck');
  return async options => {
    const runtime = await create({wasmModule: wasm, instantiateWasm(imports, ready) {
      const instance = new WebAssembly.Instance(wasm, imports);
      ready(instance);
      return instance.exports;
    }});
    return bindInstance(runtime, metadata, options);
  };
}

function bindInstance(wasm, {token, variables}, {parameters, fixedValues}) {
  const fittedGround = Object.hasOwn(variables, 'plant.leftSoleContact.vertices');
  const lookup = name => {
    const direct = variables[name];
    if (direct) return [name, 0, direct];
    const indexed = name.match(/^(.*)\[([0-9,]+)\]$/);
    const variable = indexed && variables[indexed[1]];
    if (variable) {
      const indices = indexed[2].split(',').map(Number);
      const shape = variable[2];
      if (indices.length === shape.length && indices.every((n, i) => n >= 1 && n <= shape[i])) {
        return [indexed[1], shape.reduce((offset, width, i) => offset * width + indices[i] - 1, 0), variable];
      }
    }
    throw Error('Unknown MicroDuck browser FMI variable ' + name);
  };
  const check = (status, operation) => {
    if (status > 1) throw Error('MicroDuck browser FMI ' + operation + ' returned status ' + status);
  };
  const count = shape => shape.reduce((size, dim) => size * dim, 1);
  const buffer = () => wasm.HEAPF64.subarray(wasm._buffer() / 8);
  const readers = {Float64: wasm._read_real, Int64: wasm._read_integer, Boolean: wasm._read_boolean};
  const clock=coSimulationClock('MicroDuck',(time,size)=>wasm._advance(time,size));
  function initialize() {
    check(wasm.ccall('create_instance', 'number', ['string'], [token]), 'create');
    for (const [name, value] of Object.entries(groundParameters(parameters,fittedGround))) {
      const [, , [reference, kind, shape]] = lookup(name);
      if (kind !== 'Float64' || shape.length) throw Error('Unsupported MicroDuck browser parameter ' + name);
      check(wasm._set_real(reference, value), 'setting ' + name);
    }
    check(wasm._initialize(), 'initialize');
    for (const [name, expected] of Object.entries(fixedValues)) {
      const [, , [reference, kind, shape]] = lookup(name);
      check(readers[kind](reference, count(shape)), 'reading ' + name);
      if (shape.length || buffer()[0] !== expected) throw Error('MicroDuck browser fixed value mismatch ' + name);
    }
  }
  function bind(namesJSON) {
    const names = JSON.parse(namesJSON);
    const grouped = new Map();
    names.forEach((name, destination) => {
      const [parent, index, [reference, kind, shape]] = lookup(name);
      if (!grouped.has(parent)) grouped.set(parent, {reference, kind, size: count(shape), offsets: []});
      grouped.get(parent).offsets.push([index, destination]);
    });
    const floats = [], other = [];
    let floatSize = 0;
    for (const entry of grouped.values()) {
      if (entry.kind === 'Float64') {
        floats.push({...entry, base: floatSize});
        floatSize += entry.size;
      } else {
        other.push(entry);
      }
    }
    if (floats.length > 128 || floatSize > 16384) throw Error('MicroDuck browser binding exceeds FMI scratch capacity');
    return {floats, other, floatSize, size: names.length};
  }
  function write(binding, incoming) {
    if (incoming.length !== binding.size) throw Error('MicroDuck browser FMI binding length mismatch');
    for (const {reference, size, offsets} of binding.floats) {
      if (offsets.length !== size) throw Error('Partial MicroDuck browser FMI array write');
      if (size === 1) {
        check(wasm._set_real(reference, incoming[offsets[0][1]]), 'setting ' + reference);
      } else {
        const scratch = buffer();
        for (const [offset, index] of offsets) scratch[offset] = incoming[index];
        check(wasm._set_reals(reference, size), 'setting ' + reference);
      }
    }
    for (const {reference, kind, size, offsets} of binding.other) {
      if (kind !== 'Boolean' || offsets.length !== size) throw Error('Unsupported MicroDuck browser FMI input ' + reference);
      if (size === 1) check(wasm._set_boolean(reference, incoming[offsets[0][1]]), 'setting ' + reference);
      else {
        const scratch = buffer();
        for (const [offset,index] of offsets) scratch[offset] = incoming[index];
        check(wasm._set_booleans(reference,size), 'setting ' + reference);
      }
    }
  }
  function read(binding) {
    const outgoing = new Float64Array(binding.size);
    const {floats, other, floatSize} = binding;
    if (floats.length) {
      const referenceBase = wasm._reference_buffer() / 4;
      for (let i = 0; i < floats.length; i++) wasm.HEAPU32[referenceBase + i] = floats[i].reference;
      check(wasm._read_batch(floats.length, floatSize), 'reading Float64 batch');
      const scratch = buffer();
      for (const {offsets, base} of floats) {
        for (const [offset, index] of offsets) outgoing[index] = scratch[base + offset];
      }
    }
    for (const {reference, kind, size, offsets} of other) {
      check(readers[kind](reference, size), 'reading ' + reference);
      const scratch = buffer();
      for (const [offset, index] of offsets) outgoing[index] = scratch[offset];
    }
    return outgoing;
  }
  function reset() {
    wasm._free_current_instance();
    try { initialize(); clock.reset(); }
    catch (error) { wasm._free_current_instance(); throw error; }
  }
  reset();
  return {
    fittedGround,
    checkpoint:()=>({token,time:clock.time(),bytes:new Uint8Array(wasm.HEAPU32.buffer).slice()}),
    restore(state){
      const memory=new Uint8Array(wasm.HEAPU32.buffer);
      if(state.token!==token||state.bytes.length!==memory.length)throw Error('Incompatible MicroDuck reactor snapshot');
      memory.set(state.bytes);clock.reset(state.time);
    },
    dimensions: name => variables[name]?.[2],
    bind_inputs: bind,
    bind_outputs: bind,
    write_bound: write,
    read_bound: read,
    time: clock.time,
    advance_to: clock.advanceTo,
    reset,
    free() { wasm._free_current_instance(); },
  };
}
