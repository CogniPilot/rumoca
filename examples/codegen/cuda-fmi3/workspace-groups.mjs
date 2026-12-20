// Use one physical mapping for all functions that can reuse logical offsets.
const definitions = /^define [^\n]*?@([-\w.$]+)\([^\n]* \{\n([\s\S]*?)^\}/gm;
const frame = /^  %rmc\.arena = call ptr @rmc_fixed_frame\(i64 (\d+), i64 (\d+)\)$/m;
const slot = /^  (%[-\w.$]+) = getelementptr i8, ptr %rmc\.arena, i64 (\d+)$/gm;

export function groupLaneWorkspace(ir, objectsByFrame, workspaceBytes) {
  if (!ir || ir.includes('@rmc_group_lanes') || ir.includes('@rmc_group_frame')) return undefined;
  const frames = new Map();
  for (const [, name, body] of ir.matchAll(definitions)) {
    const bounds = body.match(frame);
    if (!bounds) continue;
    const [start, end] = bounds.slice(1).map(Number);
    const objects = objectsByFrame.get(name);
    const slots = [...body.matchAll(slot)];
    // Only the slot bases may use the frame address. The original allocation
    // lengths keep each contiguous object inside one band.
    if (!objects?.length || objects.length !== slots.length ||
        [...body.matchAll(/%rmc\.arena\b/g)].length !== slots.length + 1) return undefined;
    const entries = [];
    for (const [index, [, variable, offset]] of slots.entries()) {
      const object = objects[index];
      const first = start + object.offset;
      const last = first + object.length;
      if (Number(offset) !== object.offset || first % object.alignment || last > end) return undefined;
      entries.push({variable, first, last, alignment: object.alignment});
    }
    frames.set(name, entries);
  }
  if (!frames.size) return undefined;
  const objects = [...frames.values()].flat();
  const alignment = objects.reduce((max, object) => Math.max(max, object.alignment), 1);
  objects.sort((a, b) => a.first - b.first);
  const bands = [];
  for (const object of objects) {
    const start = Math.floor(object.first / alignment) * alignment;
    const end = Math.ceil(object.last / alignment) * alignment;
    if (end > workspaceBytes) return undefined;
    const previous = bands.at(-1);
    if (previous && start < previous.end) {
      previous.end = Math.max(previous.end, end);
      object.band = previous;
    } else {
      object.band = {start, end};
      bands.push(object.band);
    }
  }
  return ir.replace(definitions, (definition, name) => {
    const placement = frames.get(name);
    if (!placement) return definition;
    let index = 0;
    return definition.replace(frame, [
      `  %rmc.group = call {ptr, i64, i64} @rmc_group_frame(i64 ${workspaceBytes})`,
      '  %rmc.arena = extractvalue {ptr, i64, i64} %rmc.group, 0',
      '  %rmc.group.width = extractvalue {ptr, i64, i64} %rmc.group, 1',
      '  %rmc.group.thread = extractvalue {ptr, i64, i64} %rmc.group, 2',
    ].join('\n')).replace(slot, () => {
      const object = placement[index];
      const prefix = `%rmc.group.slot${index++}`;
      const {start, end} = object.band;
      return [
        `  ${prefix}.band = mul i64 %rmc.group.width, ${start}`,
        `  ${prefix}.lane = mul i64 %rmc.group.thread, ${end - start}`,
        `  ${prefix}.offset = add i64 ${prefix}.band, ${prefix}.lane`,
        `  ${prefix}.element = add i64 ${prefix}.offset, ${object.first - start}`,
        `  ${object.variable} = getelementptr i8, ptr %rmc.arena, i64 ${prefix}.element`,
      ].join('\n');
    });
  }) + groupFrame;
}

const groupFrame = `
@rmc_group_lanes = addrspace(4) externally_initialized global i64 0, align 8

define internal {ptr, i64, i64} @rmc_group_frame(i64 %end) alwaysinline {
  %stride = load i64, ptr addrspace(4) @rmc_stride
  %count = load i64, ptr addrspace(4) @rmc_group_lanes
  %block.raw = call i32 @llvm.nvvm.read.ptx.sreg.ctaid.x()
  %width.raw = call i32 @llvm.nvvm.read.ptx.sreg.ntid.x()
  %thread.raw = call i32 @llvm.nvvm.read.ptx.sreg.tid.x()
  %block = zext i32 %block.raw to i64
  %width = zext i32 %width.raw to i64
  %thread = zext i32 %thread.raw to i64
  %first = mul i64 %block, %width
  %lane = add i64 %first, %thread
  %frame.fits = icmp uge i64 %stride, %end
  %lane.fits = icmp ult i64 %lane, %count
  %fits = and i1 %frame.fits, %lane.fits
  br i1 %fits, label %ok, label %bad
bad:
  call void @llvm.trap()
  unreachable
ok:
  %available = sub i64 %count, %first
  %full = icmp uge i64 %available, %width
  %lanes = select i1 %full, i64 %width, i64 %available
  %base = load ptr, ptr addrspace(4) @rmc_scratch
  %block.offset = mul i64 %first, %stride
  %frame = getelementptr i8, ptr %base, i64 %block.offset
  %r0 = insertvalue {ptr, i64, i64} poison, ptr %frame, 0
  %r1 = insertvalue {ptr, i64, i64} %r0, i64 %lanes, 1
  %result = insertvalue {ptr, i64, i64} %r1, i64 %thread, 2
  ret {ptr, i64, i64} %result
}
`;
