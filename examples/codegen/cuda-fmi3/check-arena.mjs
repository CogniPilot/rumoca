import assert from 'node:assert/strict';
import {test} from 'node:test';
import {lowerLaneWorkspace} from './arena.mjs';
import {laneWorkspaceBound} from './workspace-bound.mjs';

const mark = (kind, name, size = 512) =>
  `  call void @llvm.lifetime.${kind}.p0(i64 ${size}, ptr nonnull %${name})`;
const store = name => `  store i8 7, ptr %${name}, align 1`;
const region = (name, operation = store(name)) => [mark('start', name), operation, mark('end', name)];
const lower = ops => lowerLaneWorkspace([
  'define void @step(i1 %branch, ptr %dst) {',
  'entry:',
  '  %first = alloca [512 x i8], align 16',
  '  %second = alloca [512 x i8], align 32',
  ...ops,
  '}',
].join('\n'));

test('sequential aggregates share an aligned slot and shrink the workspace bound', () => {
  const result = lower([
    ...region('first', [
      '  %in = getelementptr inbounds i8, ptr %first, i64 24',
      store('in'),
      '  call void @llvm.memcpy.p0.p0.i64(ptr %dst, ptr align 8 dereferenceable(8) %in, i64 8, i1 false)',
    ].join('\n')),
    ...region('second'),
    '  ret void',
  ]);
  assert.equal(result.maxFrame, 512);
  // The linked module normalizes the generated runtime function headings.
  assert.equal(laneWorkspaceBound(result.ir.replaceAll('){', ') {'), 'step'), 768);
  assert.match(result.ir, /%first = getelementptr i8, ptr %rmc.arena, i64 0/);
  assert.match(result.ir, /%second = getelementptr i8, ptr %rmc.arena, i64 0/);
  assert.doesNotMatch(result.ir, /call void @llvm\.lifetime\./);
});

test('mutually exclusive branches can use the same slot', () => {
  const result = lower([
    '  br i1 %branch, label %left, label %right',
    'left:',
    ...region('first'),
    '  br label %join',
    'right:',
    ...region('second'),
    '  br label %join',
    'join:',
    '  ret void',
  ]);
  assert.equal(result.maxFrame, 512);
});

test('objects live over a back edge still interfere with temporaries', () => {
  const result = lower([
    mark('start', 'first'),
    '  br label %loop',
    'loop:',
    ...region('second'),
    store('first'),
    '  br i1 %branch, label %loop, label %done',
    'done:',
    mark('end', 'first'),
    '  ret void',
  ]);
  assert.equal(result.maxFrame, 1024);
  assert.match(result.ir, /%second = getelementptr i8, ptr %rmc.arena, i64 512/);
});

test('a memory access must be live on every incoming path', () => {
  const result = lower([
    '  br i1 %branch, label %start, label %join',
    'start:',
    mark('start', 'first'),
    '  br label %join',
    'join:',
    store('first'),
    mark('end', 'first'),
    ...region('second'),
    '  ret void',
  ]);
  assert.equal(result.maxFrame, 1024);
});

test('unproved lifetimes and escapes keep separate storage', () => {
  for (const operation of [
    '  %address = ptrtoint ptr %first to i64',
    '  %equal = icmp eq ptr %first, %second',
    '  store ptr %first, ptr %dst',
    '  store volatile i8 7, ptr %first',
    '  call void @llvm.memset.p0.i64(ptr %first, i8 0, i64 512, i1 true)',
    '  call void @llvm.memset.p0.i64(ptr %first, i8 0, i64 512, i1 false) [ "deopt"(ptr %first) ]',
  ]) {
    const result = lower([...region('first'), operation, ...region('second'), '  ret void']);
    assert.equal(result.maxFrame, 1024, operation);
    assert.match(result.ir, /call void @llvm\.lifetime\.start/);
  }
  const result = lower([
    mark('start', 'first', 256), store('first'), mark('end', 'first', 256),
    ...region('second'),
    '  ret void',
  ]);
  assert.equal(result.maxFrame, 1024);
});

test('an unsupported switch target keeps the original layout', () => {
  const result = lower([
    ...region('first'),
    '  switch i1 %branch, label %next [',
    '    i1 true, label %"with space"',
    '  ]',
    '"with space":',
    '  br label %next',
    'next:',
    ...region('second'),
    '  ret void',
  ]);
  assert.equal(result.maxFrame, 1024);
});
