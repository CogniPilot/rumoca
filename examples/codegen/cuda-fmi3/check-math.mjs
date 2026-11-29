import assert from 'node:assert/strict';
import {execFileSync} from 'node:child_process';
import {test} from 'node:test';
import {fileURLToPath} from 'node:url';

test('device math keeps each width and can reuse the new calls across memory writes', () => {
  const unary = ['sin', 'cos', 'tan', 'asin', 'acos', 'atan',
    'sinh', 'cosh', 'tanh', 'exp', 'log', 'log10'];
  const binary = ['atan2', 'pow'];
  const source = [];
  const symbols = [];
  for (const [type, suffix] of [['double', ''], ['float', 'f']]) {
    const calls = [
      ...unary.map(name => [name + suffix, 'x']),
      ...binary.map(name => [name + suffix, 'x, y']),
    ];
    for (const [name, args] of calls) {
      const pure = suffix === 'f' || ['atan', 'sinh', 'cosh'].includes(name);
      symbols.push({name: '__nv_' + name, pure});
      source.push(`
        ${type} check_${name}(${type} x, ${type} y, volatile ${type} *out) {
          _Static_assert(_Generic(${name}(${args}), ${type}: 1, default: 0),
                         "${name} result width");
          *out = ${name}(${args});
          return ${name}(${args});
        }
      `);
    }
  }
  const include = fileURLToPath(new URL('freestanding/', import.meta.url));
  const ir = execFileSync(process.env.CLANG ?? 'clang',
    ['--target=nvptx64-nvidia-cuda', '-march=sm_86', '-ffreestanding', '-I' + include,
      '-x', 'c', '-std=c11', '-O2', '-S', '-emit-llvm', '-o', '-', '-'],
    {input: '#include <math.h>\n' + source.join('\n'), encoding: 'utf8'});
  for (const {name, pure} of symbols) {
    const calls = ir.match(new RegExp('call (?:double|float) @' + name + '\\(', 'g'));
    assert.ok(calls?.length, name);
    if (pure) assert.equal(calls.length, 1, name);
  }
});
