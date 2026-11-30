import assert from 'node:assert/strict';
import {test} from 'node:test';
import {lowerLaneWorkspace} from './arena.mjs';
import {laneWorkspaceBound, planLaneWorkspace} from './workspace-bound.mjs';

const fn = (name, body) => `define void @${name}() {
${body}
  ret void
}
`;
const reserve = bytes => `  %rmc.arena = call ptr @rmc_reserve(i64 ${bytes})`;
const call = target => `  call void ${target}()`;
const arena = fn('rmc_reserve', '') + fn('rmc_release', '');
const release = bytes => `  call void @rmc_release(i64 ${bytes})`;
const framed = (name, bytes, ...instructions) =>
  fn(name, [reserve(bytes), ...instructions, release(bytes)].join('\n'));

test('the largest nested path determines bytes per lane', () => {
  const ir = arena + fn('step', [reserve(256), call('@advance'), call('@output')].join('\n')) +
    fn('advance', [reserve(512), call('@refresh')].join('\n')) +
    fn('refresh', reserve(256)) + fn('output', reserve(768));
  assert.equal(laneWorkspaceBound(ir, 'step'), 1280);
});

test('LLVM assumptions and noalias scope metadata use no lane workspace', () => {
  const ir = arena + fn('step', [reserve(256), '  call void @llvm.experimental.noalias.scope.decl(metadata !0)',
    '  call void @llvm.assume(i1 true) [ "align"(ptr %rmc.arena, i64 8) ]'].join('\n'));
  assert.equal(laneWorkspaceBound(ir, 'step'), 512);
});

test('indirect calls with exhaustive LLVM metadata include every target', () => {
  const ir = arena + fn('step', '  call void %function(), !callees !0') +
    fn('a', reserve(256)) + fn('b', reserve(1024)) + '!0 = !{ptr @a, ptr @b}\n';
  assert.equal(laneWorkspaceBound(ir, 'step'), 1280);
});

test('unknown calls, recursion and unknown arena operations omit the bound', () => {
  for (const body of [call('%callback'), call('@external'), call('@step'),
    '  %ptr = call ptr @rmc_reserve(i64 %bytes)',
    '  call void asm sideeffect "call some_function;", ""()']) {
    assert.equal(laneWorkspaceBound(arena + fn('step', body), 'step'), undefined, body);
  }
});

test('nothing is inferred from a partially parsed module', () => {
  assert.equal(laneWorkspaceBound(fn('step', '') + 'define void @"quoted"() {\n  ret void\n}\n',
    'step'), undefined);
  assert.equal(laneWorkspaceBound(fn('step', ''), 'absent'), undefined);
});

test('static frames use the largest incoming call path including indirect targets', () => {
  const ir = arena + framed('step', 256, call('@a'), call('@b')) +
    framed('a', 256, call('@shared')) +
    framed('b', 1024, '  call void %callee(), !callees !0') +
    framed('shared', 512) + framed('other', 256) +
    '!0 = !{ptr @shared, ptr @other}\n';
  const {workspaceBytes, staticIr} = planLaneWorkspace(ir, 'step');
  assert.equal(workspaceBytes, 2048);
  assert.match(staticIr, /@shared\(\) \{\n  %rmc\.arena = call ptr @rmc_fixed_frame\(i64 1536, i64 2048\)/);
  assert.match(staticIr, /@other\(\) \{\n  %rmc\.arena = call ptr @rmc_fixed_frame\(i64 1536, i64 1792\)/);
  assert.match(staticIr, /icmp uge i64 %stride, %end/);
  assert.match(staticIr, /load i64, ptr addrspace\(4\) @rmc_stride/);
  assert.doesNotMatch(staticIr, /call [^@]*@rmc_(?:reserve|release)\(/);
});

test('CUDA arena configuration is read from host-bound constant memory', () => {
  const {ir} = lowerLaneWorkspace(fn('step', ''));
  assert.match(ir, /^@rmc_scratch = addrspace\(4\) externally_initialized global ptr null/m);
  assert.match(ir, /^@rmc_stride = addrspace\(4\) externally_initialized global i64 0/m);
  assert.match(ir, /load ptr, ptr addrspace\(4\) @rmc_scratch/);
  assert.match(ir, /load i64, ptr addrspace\(4\) @rmc_stride/);
  assert.match(ir, /store volatile i64 %end,ptr %lane/);
});

test('static frames retain the dynamic path when the rewrite cannot prove placement', () => {
  assert.deepEqual(planLaneWorkspace(arena + framed('step', 256, call('%callee')), 'step'), {});
  const missingRelease = arena + fn('step', reserve(256));
  const wrongRelease = arena + fn('step', [reserve(256), release(512)].join('\n'));
  const indirectRelease = arena + framed('step', 256, '  call void %release(), !callees !0') +
    '!0 = !{ptr @rmc_release}\n';
  for (const ir of [missingRelease, wrongRelease, indirectRelease]) {
    assert.deepEqual(planLaneWorkspace(ir, 'step'), {workspaceBytes: 512, staticIr: undefined});
  }
});
