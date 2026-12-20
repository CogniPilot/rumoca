import {shareArenaSlots} from './arena-slots.mjs';

// Place fixed-size entry-block aggregates on a bounded stack per active CUDA lane.
export const laneHeaderBytes = 256;

export function lowerLaneWorkspace(input, blockCopies = false, groupedObjects) {
  let functions = 0;
  let maxFrame = 0;
  const definitions = /^define ([^\n]*) \{\n([\s\S]*?)^\}/gm;
  const aggregate = /^(  )(%[a-zA-Z0-9._-]+) = alloca \[(\d+) x (double|float|i8|i16|i32|i64|ptr)\], align (\d+)(?:, [^\n]+)?$/gm;
  const bytes = {double:8, float:4, i8:1, i16:2, i32:4, i64:8, ptr:8};
  const alignUp = (n, alignment) => Math.ceil(n / alignment) * alignment;
  const ir = input.replace(definitions, (original, heading, body) => {
    // A kernel starts before its launch guard has established arena ownership.
    if (heading.startsWith('ptx_kernel ') || body.includes('musttail call')) return original;
    const prefix = body.match(/^[^ \n][^\n]*:\s*(?:;[^\n]*)?\n/)?.[0] ?? '';
    const statements = body.slice(prefix.length);
    const nextBlock = statements.search(/^[^ ;\n][^\n]*:/m);
    const entry = nextBlock < 0 ? statements : statements.slice(0, nextBlock);
    const offsets = new Map();
    const allocations = [];
    let size = 0;
    for (const [, , name, count, type, align] of entry.matchAll(aggregate)) {
      const alignment = Number(align);
      const length = bytes[type] * Number(count);
      if (length < 32 || alignment > laneHeaderBytes) continue;
      const offset = alignUp(size, alignment);
      allocations.push({name, size: length, alignment});
      offsets.set(name, offset);
      size = offset + length;
    }
    if (size === 0) return original;
    const packed = shareArenaSlots(statements, allocations);
    const usePacked = packed && alignUp(packed.size, laneHeaderBytes) < alignUp(size, laneHeaderBytes);
    const frame = alignUp(usePacked ? packed.size : size, laneHeaderBytes);
    const layout = usePacked ? packed.offsets : offsets;
    if (groupedObjects) {
      const name = heading.match(/@([-\w.$]+)\(/)?.[1];
      if (name) groupedObjects.set(name, allocations.map(object => ({
        offset: layout.get(object.name), length: object.size, alignment: object.alignment,
      })));
    }
    const loweredEntry = entry.replace(aggregate, (line, indent, name) => layout.has(name)
      ? indent + name + ' = getelementptr i8, ptr %rmc.arena, i64 ' + layout.get(name)
      : line);
    const tail = nextBlock < 0 ? '' : statements.slice(nextBlock);
    let lowered = loweredEntry + tail;
    if (usePacked) lowered = lowered.split('\n').filter((_, line) => !packed.markers.has(line)).join('\n');
    lowered = lowered.replace(/^  ret (.+)$/gm,
      '  call void @rmc_release(i64 ' + frame + ')\n  ret $1');
    maxFrame = Math.max(maxFrame, frame);
    functions++;
    return 'define ' + heading + ' {\n' + prefix +
      '  %rmc.arena = call ptr @rmc_reserve(i64 ' + frame + ')\n' + lowered + '}';
  });
  const declared = process.env.RMC_SHARED_ARENA_DEVICE ? ir.replace(/^declare [^\n]*@rmc_arena_init\(\)[^\n]*\n/m, '') : ir;
  return {ir: declared + '\n' + deviceStack(blockCopies), functions, maxFrame};
}

// Every thread owns an arena stack: the lanes of one world each run passes
// of a scheduled fold in their own frames.
const threadLane = `%nt = call i32 @llvm.nvvm.read.ptx.sreg.ntid.x()
  %tx = call i32 @llvm.nvvm.read.ptx.sreg.tid.x()
  %i = mul i32 %bx,%nt
  %ix = add i32 %i,%tx
  %lane = zext i32 %ix to i64`;
// EXPERIMENT (SPMD): the lanes of one world share its arena; they write identical values.
const worldLane = lanes => `%nt = call i32 @llvm.nvvm.read.ptx.sreg.ntid.x()
  %tx = call i32 @llvm.nvvm.read.ptx.sreg.tid.x()
  %i = mul i32 %bx,%nt
  %ix = add i32 %i,%tx
  %in = load volatile i32, ptr addrspace(3) @rmc_spmd_inside
  %inside = icmp ne i32 %in, 0
  %rk = urem i32 %ix,${lanes}
  %iw = sub i32 %ix,%rk
  %sel = select i1 %inside, i32 %ix, i32 %iw
  %lane = zext i32 %sel to i64`;

// EXPERIMENT (RMC_SHARED_ARENA_DEVICE): each thread's arena is a slice of
// the block's dynamic shared memory; the kernel clears its header at entry.
const sharedStack = `@rmc_arena_smem = external addrspace(3) global [0 x i8], align 16
@rmc_scratch = addrspace(4) externally_initialized global ptr null, align 8
@rmc_stride = addrspace(4) externally_initialized global i64 0, align 8
define internal ptr @rmc_lane_ptr(){
  %tx = call i32 @llvm.nvvm.read.ptx.sreg.tid.x()
  %lane = zext i32 %tx to i64
  %stride = load i64, ptr addrspace(4) @rmc_stride
  %offset = mul i64 %lane,%stride
  %base = addrspacecast ptr addrspace(3) @rmc_arena_smem to ptr
  %p = getelementptr i8,ptr %base,i64 %offset
  ret ptr %p
}
define void @rmc_arena_init(){
  %lane = call ptr @rmc_lane_ptr()
  store volatile i64 0,ptr %lane
  ret void
}`;
// The host binds both values before launch. Every thread reads the same
// constant-memory locations, while the arena itself lives in global memory.
const deviceStack = blockCopies => process.env.RMC_SHARED_ARENA_DEVICE ? sharedStack + reserveRelease : `@rmc_scratch = addrspace(4) externally_initialized global ptr null, align 8
@rmc_stride = addrspace(4) externally_initialized global i64 0, align 8
define internal ptr @rmc_lane_ptr(){
  %bx = call i32 @llvm.nvvm.read.ptx.sreg.ctaid.x()
  ${blockCopies ? '%lane = zext i32 %bx to i64' : process.env.RMC_SPMD_LANES ? worldLane(Number(process.env.RMC_SPMD_LANES)) : threadLane}
  %stride = load i64, ptr addrspace(4) @rmc_stride
  %offset = mul i64 %lane,%stride
  %base = load ptr, ptr addrspace(4) @rmc_scratch
  %p = getelementptr i8,ptr %base,i64 %offset
  ret ptr %p
}
` + reserveRelease;
const reserveRelease = `
define internal ptr @rmc_reserve(i64 %size){
  %lane = call ptr @rmc_lane_ptr()
  %sp = load volatile i64, ptr %lane
  %end = add i64 %sp,%size
  %last = add i64 %end,${laneHeaderBytes}
  %stride = load i64, ptr addrspace(4) @rmc_stride
  %overflow = icmp ugt i64 %last,%stride
  br i1 %overflow,label %bad,label %ok
bad:
  call void @llvm.trap()
  unreachable
ok:
  store volatile i64 %end,ptr %lane
  %offset = add i64 %sp,${laneHeaderBytes}
  %p = getelementptr i8,ptr %lane,i64 %offset
  ret ptr %p
}
define internal void @rmc_release(i64 %size){
  %lane = call ptr @rmc_lane_ptr()
  %sp = load volatile i64,ptr %lane
  %end = sub i64 %sp,%size
  store volatile i64 %end,ptr %lane
  ret void
}`;
