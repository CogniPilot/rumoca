// Keep scalar and volatile operations on LLVM's ordinary lowering path.
export function lowerBulkCopies(ir, sites = undefined) {
  const call = /\bcall void @llvm\.memcpy\.p0\.p0\.i64\(([^\n]*?), i64 ([^,]+), i1 false\)/g;
  const fill = /\bcall void @llvm\.memset\.p0\.i64\(([^\n]*?), i8 ([^,]+), i64 ([^,]+), i1 false\)/g;
  // MEASUREMENT (RMC_COPY_SITES): each call site gets its own non-inlined
  // copy of the helper, so a profiler attributes the traffic per site.
  const wrappers = [];
  const site = (helper, signature, args, line) => {
    if (!sites) return 'call void @' + helper + '(' + args + ')';
    const name = helper + '_s' + wrappers.length;
    sites.push({name, dbg: line.match(/!dbg (![0-9]+)/)?.[1] ?? null});
    wrappers.push('define internal void @' + name + signature + ' noinline {\n  call void @' + helper +
      signature.replace(/\b(ptr|i8|i64) (%[a-z]+)/g, '$1 $2') + '\n  ret void\n}');
    return 'call void @' + name + '(' + args + ')';
  };
  const lines = ir.split('\n').map(line => line.replace(call, (original, pointers, count) => {
    if (Number(count) < 96) return original;
    return site('rmc_cuda_copy', '(ptr %d, ptr %s, i64 %n)', pointers + ', i64 ' + count, line);
  }).replace(fill, (original, pointer, value, count) => {
    if (Number(count) < 96) return original;
    return site('rmc_cuda_fill', '(ptr %d, i8 %v, i64 %n)', pointer + ', i8 ' + value + ', i64 ' + count, line);
  }));
  return lines.join('\n') + '\ndeclare void @rmc_cuda_copy(ptr, ptr, i64)\ndeclare void @rmc_cuda_fill(ptr, i8, i64)\n' +
    wrappers.join('\n') + '\n';
}
