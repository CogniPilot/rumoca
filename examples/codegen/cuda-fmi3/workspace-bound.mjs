// Bound the lane arena of the linked NVPTX module. Native stack and heap
// allocations are separate. An unrecognized call disables the estimate.
import {laneHeaderBytes} from './arena.mjs';

const definitions = /^define [^\n]*?@([-\w.$]+)\([^\n]* \{\n([\s\S]*?)^\}/gm;
const call = /^\s*(?:%[-\w.$]+ = )?(?:(?:musttail|tail|notail) )?(?:call|invoke|callbr)\b(.*)$/;
const runtimeLeaves = new Set(['malloc', 'free', '__nvvm_reflect']);
const llvmLeaves = /^llvm\.(?:lifetime\.(?:start|end)|memcpy|memmove|memset|fabs|is\.fpclass|maxnum|minnum|smin|smax|umin|umax|uadd\.sat|umul\.with\.overflow|sqrt|round|floor|ceil|trunc|copysign|ctlz|fshl|fma|trap)(?:\.\w+)*$/;
const nvvmLeaves = /^llvm\.nvvm\.(?:read\.ptx\.sreg|fabs|mul\.rn|add\.rn|d2i|lohi\.i2d|rcp\.approx|f2i\.rn|fma\.rn\.ftz\.f|sqrt\.(?:rn|approx)(?:\.ftz)?\.f|barrier0)(?:\.\w+)*$/;
const nvvmFloatLeaves = /^llvm\.nvvm\.(?:floor|fmin|fmax|saturate|round|rsqrt\.approx|ex2\.approx|div\.approx|fma\.rm)(?:\.ftz)?\.f$/;
const reserve = /%rmc\.arena = call ptr @rmc_reserve\(i64 (\d+)\)/;
const release = /^  call void @rmc_release\(i64 (\d+)\)\n/gm;

function leafAssembly(operand) {
  // Recognize the call-free PTX used by libdevice and the bulk copy helpers.
  const asm = operand.match(/\basm(?:\s+\w+)*\s+"([^"]*)"/)?.[1];
  if (asm === undefined) return false;
  const decoded = asm.replace(/\\([\da-fA-F]{2})/g, (_, hex) => String.fromCharCode(parseInt(hex, 16)));
  return decoded.replace(/[{}]/g, '').split(';').every(statement => {
    const line = statement.trim();
    return !line || /^(?:\.reg|bar\.sync|bar\.warp\.sync|isspacep\.global|rcp\.approx(?:\.ftz)?\.f32|(?:addc?|subc?|madc?|mov|mul|rsqrt|selp)(?:\.\w+)+)\s/.test(line);
  });
}

function dependencies(body, calleeSets) {
  const children = new Set();
  for (const line of body.split('\n')) {
    if (line.trimStart().startsWith(';') || !/\b(?:call|invoke|callbr)\s/.test(line)) continue;
    const operand = call.exec(line)?.[1];
    if (operand === undefined) return undefined;
    if (/\basm\b/.test(operand)) {
      if (!leafAssembly(operand)) return undefined;
      continue;
    }
    const signature = operand.replace(/\b(?:range|nofpclass|dereferenceable(?:_or_null)?)\([^()]*\)/g, '');
    const target = signature.match(/^[^@(]*?\s@([-\w.$]+)\(/)?.[1];
    const known = target ? [target] : calleeSets.get(signature.match(/, !callees !(\d+)(?:,|$)/)?.[1]);
    if (!known) return undefined;
    for (const name of known) children.add(name);
  }
  return children;
}

function leaf(name) {
  return name === 'llvm.assume' || name === 'llvm.experimental.noalias.scope.decl' ||
    runtimeLeaves.has(name) || llvmLeaves.test(name) ||
    nvvmLeaves.test(name) || nvvmFloatLeaves.test(name);
}

function workspaceGraph(ir, kernel) {
  const functions = new Map([...ir.matchAll(definitions)].map(([, name, body]) => [name, body]));
  if (!functions.has(kernel) || functions.size !== [...ir.matchAll(/^define /gm)].length) return undefined;
  // LLVM's !callees enumerates every target permitted at the annotated call.
  const calleeSets = new Map([...ir.matchAll(/^!(\d+) = !\{(ptr @[-\w.$]+(?:, ptr @[-\w.$]+)*)\}$/gm)]
    .map(([, id, targets]) => [id, targets.split(', ').map(target => target.slice(5))]));
  const done = new Map(), active = new Set();
  function visit(name) {
    if (done.has(name)) return done.get(name).bytes;
    if (active.has(name)) return undefined;
    const body = functions.get(name);
    if (body === undefined) return leaf(name) ? 0 : undefined;
    const children = dependencies(body, calleeSets);
    if (!children) return undefined;
    const frameSize = body.match(reserve)?.[1];
    if ([...body.matchAll(/@rmc_reserve\(/g)].length !== Number(frameSize !== undefined)) return undefined;
    const frame = Number(frameSize ?? 0);
    active.add(name);
    let nested = 0;
    for (const child of children) {
      const bytes = visit(child);
      if (bytes === undefined) return undefined;
      nested = Math.max(nested, bytes);
    }
    active.delete(name);
    const bytes = frame + nested;
    if (!Number.isSafeInteger(bytes)) return undefined;
    done.set(name, {frame, children, bytes});
    return bytes;
  }
  const peak = visit(kernel);
  if (peak === undefined) return undefined;
  const bytes = peak + laneHeaderBytes;
  const indirectStackCalls = [...calleeSets.values()].some(targets =>
    targets.some(name => name === 'rmc_reserve' || name === 'rmc_release'));
  return Number.isSafeInteger(bytes) ? {functions, done, bytes, indirectStackCalls} : undefined;
}

export function laneWorkspaceBound(ir, kernel) {
  return workspaceGraph(ir, kernel)?.bytes;
}

export function planLaneWorkspace(ir, kernel) {
  const graph = workspaceGraph(ir, kernel);
  if (!graph) return {};
  return {workspaceBytes: graph.bytes, staticIr: placeFrames(ir, kernel, graph)};
}

function placeFrames(ir, kernel, {functions, done, bytes, indirectStackCalls}) {
  if (indirectStackCalls || ir.includes('@rmc_fixed_frame')) return undefined;
  const offsets = new Map([[kernel, 0]]);
  const placements = new Map();
  // The graph is recorded in child-first order. A frame starts after every
  // ancestor that can be live on an incoming call path.
  for (const [name, {frame, children}] of [...done].reverse()) {
    const offset = offsets.get(name);
    const end = offset + frame;
    if (!Number.isSafeInteger(end) || end + laneHeaderBytes > bytes) return undefined;
    const body = functions.get(name);
    const releases = [...body.matchAll(release)];
    if (frame !== 0) {
      if (!releases.length || releases.length !== [...body.matchAll(/^  ret /gm)].length ||
          releases.some(match => Number(match[1]) !== frame)) return undefined;
      placements.set(name, [offset + laneHeaderBytes, end + laneHeaderBytes]);
    }
    if (children.has('rmc_reserve') !== (frame !== 0) ||
        children.has('rmc_release') !== (frame !== 0) ||
        [...body.matchAll(/@rmc_release\(/g)].length !== releases.length) return undefined;
    for (const child of children) {
      if (done.has(child)) offsets.set(child, Math.max(offsets.get(child) ?? 0, end));
    }
  }
  if (!placements.size) return undefined;
  return ir.replace(definitions, (definition, name) => {
    const placement = placements.get(name);
    if (!placement) return definition;
    const [offset, end] = placement;
    return definition
      .replace(reserve, `%rmc.arena = call ptr @rmc_fixed_frame(i64 ${offset}, i64 ${end})`)
      .replace(release, '');
  }) + fixedFrame;
}

const fixedFrame = `
define internal ptr @rmc_fixed_frame(i64 %offset, i64 %end) alwaysinline {
  %stride = load volatile i64, ptr addrspace(1) @rmc_stride
  %fits = icmp uge i64 %stride, %end
  br i1 %fits, label %ok, label %bad
bad:
  call void @llvm.trap()
  unreachable
ok:
  %lane = call ptr @rmc_lane_ptr()
  %frame = getelementptr i8, ptr %lane, i64 %offset
  ret ptr %frame
}
`;
