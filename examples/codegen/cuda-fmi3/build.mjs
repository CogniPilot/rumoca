// Compile the generated FMI step, including its solver and event iteration, for CUDA.
import {execFileSync} from 'node:child_process';
import {createHash} from 'node:crypto';
import {copyFileSync, mkdirSync, readFileSync, unlinkSync, writeFileSync} from 'node:fs';
import {dirname, join, resolve} from 'node:path';
import {fileURLToPath} from 'node:url';
import {lowerBulkCopies} from './bulk-copy.mjs';
import {lowerLaneWorkspace} from './arena.mjs';
import {checkNumericInstance} from './layout.mjs';
import {planLaneWorkspace} from './workspace-bound.mjs';
import {groupLaneWorkspace} from './workspace-groups.mjs';

const [fmu, output, ...options] = process.argv.slice(2);
const blockCopies = options.includes('--block-copies');
const resident = options.includes('--resident-buffers');
const packetWorkers = options.includes('--packet-workers');
const packets = packetWorkers || options.includes('--packet-buffers');
const retainPacketStatus = options.includes('--retain-packet-status');
const localScratch = options.includes('--local-scratch');
const groupedWorkspace = options.includes('--grouped-workspace');
const entries = ['--block-copies', '--resident-buffers', '--packet-buffers', '--packet-workers'];
const unknown = options.find(option => !['--local-scratch', '--retain-packet-status', '--grouped-workspace'].includes(option) && !entries.includes(option));
if (unknown) throw Error('Unknown CUDA build option: ' + unknown);
if (entries.filter(option => options.includes(option)).length > 1) throw Error('Choose one CUDA step entry.');
if (retainPacketStatus && !options.includes('--packet-buffers')) throw Error('--retain-packet-status requires --packet-buffers.');
if (groupedWorkspace && (blockCopies || localScratch)) {
  throw Error('Grouped workspace requires a per-thread CUDA entry and global arena.');
}
const kernel = packetWorkers ? 'rmc_fmi3_packet_workers_v1' : retainPacketStatus ? 'rmc_fmi3_packet_sequence_v1' : packets ? 'rmc_fmi3_packet_threads_v1' : resident ? 'rmc_fmi3_step_resident_v1' :
  blockCopies ? 'rmc_fmi3_step_block' : 'rmc_fmi3_step';
if (!fmu || !output) throw Error('Usage: node build.mjs EXTRACTED_FMU OUTPUT_DIRECTORY [' + entries.join('|') + '] [--retain-packet-status] [--local-scratch|--grouped-workspace]');

const here = dirname(fileURLToPath(import.meta.url));
const source = resolve(fmu, 'sources');
const out = resolve(output);
const modelHeader = readFileSync(join(source, 'model.h'), 'utf8');
const callRealBits = Number(modelHeader.match(/^#define RMC_FMI_CALL_REAL_BITS (32|64)$/m)?.[1] ?? 64);
const xml = readFileSync(resolve(fmu, 'modelDescription.xml'), 'utf8');
if (!xml.includes('<CoSimulation') || !xml.includes('fmiVersion="3.')) {
  throw Error('Expected an FMI 3 co-simulation component.');
}
if (/<(?:String|Binary)\s/.test(xml)) throw Error('CUDA export requires numeric FMI variables.');
const token = xml.match(/instantiationToken="([^"]+)"/)?.[1];
if (!token) throw Error('Missing FMI instantiation token.');

const {LLVM_BIN, CUDA_LIBDEVICE, FMI_INCLUDE} = process.env;
if (!LLVM_BIN || !CUDA_LIBDEVICE || !FMI_INCLUDE) {
  throw Error('Set LLVM_BIN, CUDA_LIBDEVICE and FMI_INCLUDE.');
}
const clang = process.env.CLANG ?? 'clang';
const arch = process.env.CUDA_ARCH ?? 'sm_86';
const optimization = process.env.PTXAS_OPT_LEVEL ?? '3';
if (!/^[0-3]$/.test(optimization)) throw Error('PTXAS_OPT_LEVEL must be 0, 1, 2, or 3.');
const run = (executable, ...args) => execFileSync(executable, args, {stdio: 'inherit'});
const artifact = name => join(out, name);
mkdirSync(out, {recursive: true});

const hostDefines = ['RMC_FMI3_INLINE_FACTORS', 'RMC_FMI3_NO_FALLBACK_REPORTS'];
const deviceFlags = ['--target=nvptx64-nvidia-cuda', '-march=' + arch, '-x', 'c', '-std=c11',
  '-DNDEBUG', ...hostDefines.map(name => '-D' + name), '-DRMC_CUDA_NUMERIC_LANE',
  ...(blockCopies ? ['-DRMC_CUDA_BLOCK_COPIES'] : []),
  ...(packetWorkers ? ['-DRMC_CUDA_PACKET_WORKERS'] : []),
  ...(retainPacketStatus ? ['-DRMC_CUDA_RETAIN_PACKET_STATUS'] : []), '-ffreestanding',
  '-I' + join(here, 'freestanding'), '-I' + here, '-I' + source, '-I' + FMI_INCLUDE];
const layout = execFileSync(clang, [...deviceFlags, '-Xclang', '-ast-dump=json', '-fsyntax-only',
  join(source, 'model.h')], {encoding: 'utf8', maxBuffer: 128 * 1024 * 1024});
checkNumericInstance(JSON.parse(layout));

const entryFile = artifact('rmc_cuda_step.c');
const generatedEntry = readFileSync(join(source, 'rmc_cuda_step.c.inc'), 'utf8');
const bufferEntry = packets ? 'packet.c' : resident ? 'resident.c' : null;
writeFileSync(entryFile, bufferEntry ? generatedEntry + '\n#include "' + bufferEntry + '"\n' : generatedEntry);
const units = ['rmc_assign', 'rmc_functions', 'rmc_rows', 'rmc_isolators', 'rmc_jacobian'];
const sources = [entryFile, ...units.map(unit => join(source, unit + '.c')), join(here, 'support.c')];
const intermediates = sources.map((path, index) => {
  const destination = artifact('unit-' + index + '.ll');
  run(clang, ...deviceFlags, '-O2', '-ffp-contract=off', '-fno-math-errno',
      '-S', '-emit-llvm', path, '-o', destination);
  return destination;
});

const entry = readFileSync(intermediates[0], 'utf8');
const marked = entry.replace(new RegExp('^define [^\\n@]*void @' + kernel + '\\(', 'm'), 'define ptx_kernel void @' + kernel + '(');
if (marked === entry) throw Error('No FMI CUDA entry in generated source.');
writeFileSync(intermediates[0], marked);

run(join(LLVM_BIN, 'llvm-link'), ...intermediates, CUDA_LIBDEVICE, '-o', artifact('linked.bc'));
run(join(LLVM_BIN, 'opt'), '-passes=internalize,globaldce,default<O2>',
    '-internalize-public-api-list=' + kernel + ',rmc_fmi3_token,rmc_fmi3_instance_bytes,rmc_fmi3_workspace_bytes',
    artifact('linked.bc'), '-o', artifact('optimized.bc'));
run(join(LLVM_BIN, 'llvm-dis'), artifact('optimized.bc'), '-o', artifact('optimized.ll'));
const optimized = readFileSync(artifact('optimized.ll'), 'utf8');
const groupedObjects = groupedWorkspace ? new Map() : undefined;
const workspace = localScratch ? null : lowerLaneWorkspace(optimized, blockCopies, groupedObjects);
writeFileSync(artifact('arena.ll'), lowerBulkCopies(workspace?.ir ?? optimized));
run(clang, '--target=nvptx64-nvidia-cuda', '-march=' + arch, '-O2', '-ffreestanding',
    ...(blockCopies ? ['-DRMC_CUDA_BLOCK_COPIES'] : []), '-emit-llvm', '-c', join(here, 'bulk-copy.c'), '-o', artifact('bulk-copy.bc'));
const copyModules = [artifact('bulk-copy.bc')];
if (blockCopies) {
  run(clang, '--target=nvptx64-nvidia-cuda', '-march=' + arch, '-O2', '-ffreestanding',
      '-emit-llvm', '-c', join(here, 'block-copy.c'), '-o', artifact('block-copy.bc'));
  copyModules.push(artifact('block-copy.bc'));
}
run(join(LLVM_BIN, 'llvm-link'), artifact('arena.ll'), ...copyModules, '-o', artifact('arena.bc'));
let workspaceMetadata = {workspaceStorage: 'cuda-local'};
if (workspace) {
  const linkedArena = artifact('linked-arena.ll');
  run(join(LLVM_BIN, 'llvm-dis'), artifact('arena.bc'), '-o', linkedArena);
  const {workspaceBytes, staticIr} = planLaneWorkspace(readFileSync(linkedArena, 'utf8'), kernel);
  const emitted = groupedWorkspace ? groupLaneWorkspace(staticIr, groupedObjects, workspaceBytes) : staticIr;
  if (groupedWorkspace && !emitted) throw Error('Could not prove a grouped CUDA workspace layout.');
  if (emitted) {
    writeFileSync(linkedArena, emitted);
    run(join(LLVM_BIN, 'opt'), '-passes=always-inline,verify', linkedArena, '-o', artifact('arena.bc'));
  }
  unlinkSync(linkedArena);
  workspaceMetadata = {
    workspaceStorage: 'global-arena',
    workspacePointer: 'rmc_scratch',
    workspaceStride: 'rmc_stride',
    ...(packetWorkers ? {workspaceSlots: 'cuda-workers'} : {}),
    ...(groupedWorkspace ? {workspaceLanes: 'rmc_group_lanes'} : {}),
    functionsWithWorkspace: workspace.functions,
    maxFrame: workspace.maxFrame,
    workspaceBytes,
  };
}
run(join(LLVM_BIN, 'llc'), '-O2', '-mtriple=nvptx64-nvidia-cuda', '-mcpu=' + arch, '-mattr=+ptx80',
    artifact('arena.bc'), '-o', artifact('ensemble.ptx'));
run(process.env.PTXAS ?? 'ptxas', '-O' + optimization, '-v', '-arch=' + arch,
    artifact('ensemble.ptx'), '-o', artifact('ensemble.cubin'));
if (packets) copyFileSync(join(here, 'packet.h'), artifact('rmc_cuda_packet.h'));
const sha256 = createHash('sha256').update(readFileSync(artifact('ensemble.cubin'))).digest('hex');
writeFileSync(artifact('ensemble.json'), JSON.stringify({
  hostDefines,
  token, arch, sha256, kernel, ...(blockCopies ? {blocksPerInstance: 1, threadsPerBlock: 33} : {}),
  ...workspaceMetadata,
  callRealBits,
  ptxasOptimization: Number(optimization),
}, null, 2) + '\n');
