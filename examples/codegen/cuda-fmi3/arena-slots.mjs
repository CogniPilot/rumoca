// Color fixed stack objects whose addresses and live ranges we can prove.
// LLVM lifetimes only govern access. A pointer's numerical value can still
// be observed while its object is dead, so an unrecognized use opts out.
const id = '%[-\\w.$]+';
const assignment = new RegExp('^\\s*(' + id + ') = (.*)$');
const label = /^([-\w.$]+):(?:\s*;.*)?$/;
const reference = new RegExp(id, 'g');
const address = new RegExp(', ptr (' + id + ')(?:,|$)');
const instructionSuffix = '(?: #[0-9]+)?(?:, ![-\\w.]+ ![0-9]+)*$';
const lifetime = new RegExp('^(?:(?:tail|notail) )?call void @llvm\\.lifetime\\.(start|end)\\.p0\\(i64 (\\d+), ptr (?:nonnull |noundef )*(' + id + ')\\)' + instructionSuffix);
const memoryIntrinsic = new RegExp('^(?:(?:tail|notail) )?call void @llvm\\.(memcpy(?:\\.inline)?\\.p0\\.p0|memmove\\.p0\\.p0|memset\\.p0)\\.i(?:32|64)\\((.*), i1 false\\)' + instructionSuffix);
const pointerArgument = new RegExp('^ptr (?:[-\\w()]+ )*(' + id + ')$');
const load = /^load (?!atomic |volatile )[^{,]+, ptr /;
const store = /^store (?:ptr|i\d+|half|float|double|<\d+ x (?:i\d+|float|double)>) [^,]+, ptr /;

function controlFlow(text) {
  const blocks = [], names = new Map(), uses = new Map();
  const makeBlock = () => {
    const block = {index: blocks.length, instructions: [], predecessors: [], next: [], events: []};
    blocks.push(block);
    return block;
  };
  let block = makeBlock();
  for (const [line, source] of text.split('\n').entries()) {
    const heading = label.exec(source);
    if (heading) {
      if (names.has(heading[1])) return undefined;
      if (block.instructions.length) block = makeBlock();
      names.set(heading[1], block.index);
      continue;
    }
    if (!source.trim() || source.trimStart().startsWith(';')) continue;
    if (!source.startsWith('  ')) return undefined;
    const parts = assignment.exec(source);
    const instruction = {line, block: block.index, result: parts?.[1], text: parts?.[2] ?? source.trim()};
    block.instructions.push(instruction);
    for (const pointer of new Set(instruction.text.match(reference))) {
      if (!uses.has(pointer)) uses.set(pointer, []);
      uses.get(pointer).push(instruction);
    }
  }
  for (const block of blocks) {
    const edgeNames = successors(block.instructions);
    if (edgeNames === undefined) return undefined;
    for (const edge of new Set(edgeNames)) {
      const next = names.get(edge);
      if (next === undefined || next === 0) return undefined;
      block.next.push(next);
      blocks[next].predecessors.push(block.index);
    }
  }
  return {blocks, uses};
}

function successors(instructions) {
  const last = instructions.at(-1)?.text ?? '';
  if (/^(ret |unreachable(?:,|$))/.test(last)) return [];
  const targets = text => {
    const edges = Array.from(text.matchAll(/\blabel %([-\w.$]+)(?=[\s,\]]|$)/g), match => match[1]);
    return edges.length === (text.match(/\blabel /g)?.length ?? 0) ? edges : [];
  };
  if (last.startsWith('br ')) {
    const edges = targets(last);
    return edges.length === (last.startsWith('br label ') ? 1 : 2) ? edges : undefined;
  }
  if (!last.startsWith(']') && !last.startsWith('switch ')) return undefined;
  const first = instructions.findLastIndex(({text}) => text.startsWith('switch '));
  if (first < 0) return undefined;
  const edges = targets(instructions.slice(first).map(({text}) => text).join(' '));
  return edges.length ? edges : undefined;
}

function observedUses(slot, uses) {
  const pending = [slot.name], seen = new Set(pending), accesses = new Set();
  let start, end;
  for (const pointer of pending) {
    for (const operation of uses.get(pointer) ?? []) {
      const {text, result} = operation;
      const occurrences = text.match(reference).filter(name => name === pointer).length;
      if (result && occurrences === 1 && text.startsWith('getelementptr ') && address.exec(text)?.[1] === pointer) {
        if (!seen.has(result)) {
          seen.add(result);
          pending.push(result);
        }
        continue;
      }
      const mark = lifetime.exec(text);
      if (mark) {
        if (+mark[2] !== slot.size || mark[3] !== slot.name || pointer !== slot.name) return undefined;
        if (mark[1] === 'start') {
          if (start) return undefined;
          start = operation;
        } else {
          if (end) return undefined;
          end = operation;
        }
        continue;
      }
      const direct = (load.test(text) || store.test(text)) &&
        address.exec(text)?.[1] === pointer && occurrences === 1;
      if (!direct && !intrinsicAccess(text, pointer, occurrences)) return undefined;
      accesses.add(operation);
    }
  }
  return start && end && {start, end, accesses};
}

function intrinsicAccess(text, pointer, occurrences) {
  const match = memoryIntrinsic.exec(text);
  if (!match || text.includes(' ["')) return false;
  const args = match[2].split(', ');
  if (args.length !== 3) return false;
  const pointerCount = match[1] === 'memset.p0' ? 1 : 2;
  const pointers = args.slice(0, pointerCount).map(arg => pointerArgument.exec(arg)?.[1]);
  return pointers.filter(name => name === pointer).length === occurrences;
}

// Union at joins bounds possible overlap. Intersection proves that accesses
// are live on every path. Iterate both through back edges to a fixed point.
function livePaths(blocks, all) {
  const reachable = new Set([0]);
  for (const index of reachable) for (const next of blocks[index].next) reachable.add(next);
  const order = [...reachable].map(index => blocks[index]);
  for (const block of order) {
    block.keep = all;
    block.gen = 0n;
    block.may = 0n;
    block.must = all;
    block.events.sort((a, b) => a.line - b.line);
    for (const event of block.events) {
      if (event.start === undefined) continue;
      block.keep &= ~event.slot.bit;
      block.gen = event.start ? block.gen | event.slot.bit : block.gen & ~event.slot.bit;
    }
  }
  let changed = true;
  while (changed) {
    changed = false;
    for (const block of order) {
      let may = 0n, must = block.index ? all : 0n;
      for (const from of block.predecessors) {
        if (!reachable.has(from)) continue;
        may |= blocks[from].may;
        must &= blocks[from].must;
      }
      block.mayIn = may;
      block.mustIn = must;
      may = (may & block.keep) | block.gen;
      must = (must & block.keep) | block.gen;
      changed ||= block.may !== may || block.must !== must;
      block.may = may;
      block.must = must;
    }
  }
  return order;
}

function conflictSlots(blocks, slots) {
  function conflict(live) {
    if (!live) return;
    for (const slot of slots) {
      if (live & slot.bit) slot.conflicts |= live;
    }
  }
  for (const block of blocks) {
    let may = block.mayIn, must = block.mustIn;
    // The may set can overestimate overlap at a join. That only costs space.
    conflict(may);
    for (const event of block.events) {
      const {slot} = event;
      if (event.start === undefined) {
        if (!(must & slot.bit)) slot.verified = false;
      } else if (event.start) {
        may |= slot.bit;
        must |= slot.bit;
        conflict(may);
      } else {
        may &= ~slot.bit;
        must &= ~slot.bit;
      }
    }
  }
}

// Allocate disjoint slots in their original order unless a pair can share.
// A shared slot uses the greatest size and alignment of any member.
export function shareArenaSlots(body, allocations) {
  if (allocations.length < 2 || !body.includes('@llvm.lifetime.start')) return undefined;
  const flow = controlFlow(body);
  if (!flow) return undefined;
  const candidates = [];
  for (const [index, allocation] of allocations.entries()) {
    const use = observedUses(allocation, flow.uses);
    if (!use) continue;
    const slot = {index, bit: 1n << BigInt(candidates.length), conflicts: 0n, verified: true, ...use};
    candidates.push(slot);
    const events = [[use.start, true], [use.end, false], ...Array.from(use.accesses, access => [access])];
    for (const [operation, start] of events) {
      flow.blocks[operation.block].events.push({slot, start, line: operation.line});
    }
  }
  if (candidates.length < 2) return undefined;
  const mask = (1n << BigInt(candidates.length)) - 1n;
  conflictSlots(livePaths(flow.blocks, mask), candidates);
  return color(allocations, candidates.filter(slot => slot.verified));
}

function color(allocations, candidates) {
  const groups = [], markers = new Set(), colored = new Set();
  candidates.sort((a, b) => allocations[b.index].size - allocations[a.index].size);
  for (const slot of candidates) {
    const group = groups.find(group => !(slot.conflicts & group.members));
    if (group) {
      group.members |= slot.bit;
      group.slots.push(slot);
    } else {
      groups.push({members: slot.bit, slots: [slot]});
    }
  }
  if (!groups.some(group => group.slots.length > 1)) return undefined;
  const spans = groups.map(({slots}) => {
    for (const slot of slots) {
      colored.add(slot.index);
      if (slots.length > 1) {
        markers.add(slot.start.line);
        markers.add(slot.end.line);
      }
    }
    return slots.map(({index}) => index);
  });
  for (const [index] of allocations.entries()) if (!colored.has(index)) spans.push([index]);
  spans.sort((a, b) => Math.min(...a) - Math.min(...b));
  const offsets = new Map();
  let end = 0;
  for (const span of spans) {
    const objects = span.map(index => allocations[index]);
    const alignment = Math.max(...objects.map(({alignment}) => alignment));
    const size = Math.max(...objects.map(({size}) => size));
    const start = Math.ceil(end / alignment) * alignment;
    for (const {name} of objects) offsets.set(name, start);
    end = start + size;
  }
  return {offsets, size: end, markers};
}
