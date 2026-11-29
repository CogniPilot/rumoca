import assert from 'node:assert/strict';
import {test} from 'node:test';
import {laneWorkspaceBound} from './workspace-bound.mjs';

const fn = (name, body) => `define void @${name}() {
${body}
  ret void
}
`;
const reserve = bytes => `  %rmc.arena = call ptr @rmc_reserve(i64 ${bytes})`;
const call = target => `  call void ${target}()`;
const arena = fn('rmc_reserve', '') + fn('rmc_release', '');

test('the largest nested path determines bytes per lane', () => {
  const ir = arena + fn('step', [reserve(256), call('@advance'), call('@output')].join('\n')) +
    fn('advance', [reserve(512), call('@refresh')].join('\n')) +
    fn('refresh', reserve(256)) + fn('output', reserve(768));
  assert.equal(laneWorkspaceBound(ir, 'step'), 1280);
});

test('LLVM noalias scope metadata uses no lane workspace', () => {
  const ir = arena + fn('step', reserve(256) + '\n  call void @llvm.experimental.noalias.scope.decl(metadata !0)');
  assert.equal(laneWorkspaceBound(ir, 'step'), 512);
});

test('LLVM alignment assumptions use no lane workspace', () => {
  const ir = arena + fn('step', reserve(256) + '\n  call void @llvm.assume(i1 true) [ "align"(ptr %rmc.arena, i64 4) ]');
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
