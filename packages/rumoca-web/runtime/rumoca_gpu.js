// Rumoca WebGPU RK4 driver.
//
// Canonical WGSL/WebGPU execution adapter for the GPU simulation path. The
// compiler emits per-state derivative kernels via the `wgsl-ode` target
// (WASM `prepare_gpu_simulation`). This module wraps a
// fixed-step classic RK4 integrator around the derivative kernels. The RK4
// stage/combine algebra runs in the two small hand-written kernels below.
//
// Explicit states integrate on the GPU. Certified periodic discrete assignments
// update the P buffer on their Modelica clock; live input writes touch only input slots.
//
// Owned by `packages/rumoca-web`, staged into npm as `@cognipilot/rumoca/gpu`,
// and consumed by the mdBook live examples from the same package base as the
// WASM glue.

const GPU_STAGE_WGSL = `
struct StageUniforms { scale: f32, n: u32, _pad0: u32, _pad1: u32 }
@group(0) @binding(0) var<storage, read> base: array<f32>;
@group(0) @binding(1) var<storage, read> k: array<f32>;
@group(0) @binding(2) var<storage, read_write> dst: array<f32>;
@group(0) @binding(3) var<uniform> su: StageUniforms;

// dst[i] = base[i] + scale * k[i]   (first n slots only)
@compute @workgroup_size(64)
fn axpy(@builtin(global_invocation_id) gid: vec3<u32>) {
    let i = gid.x;
    if (i >= su.n) { return; }
    dst[i] = base[i] + su.scale * k[i];
}
`;

const GPU_COMBINE_WGSL = `
struct CombineUniforms { h6: f32, n: u32, _pad0: u32, _pad1: u32 }
@group(0) @binding(0) var<storage, read> k1: array<f32>;
@group(0) @binding(1) var<storage, read> k2: array<f32>;
@group(0) @binding(2) var<storage, read> k3: array<f32>;
@group(0) @binding(3) var<storage, read> k4: array<f32>;
@group(0) @binding(4) var<storage, read_write> ystate: array<f32>;
@group(0) @binding(5) var<uniform> cu: CombineUniforms;

// y[i] += (h/6) * (k1 + 2 k2 + 2 k3 + k4)[i]
@compute @workgroup_size(64)
fn combine(@builtin(global_invocation_id) gid: vec3<u32>) {
    let i = gid.x;
    if (i >= cu.n) { return; }
    ystate[i] = ystate[i]
        + cu.h6 * (k1[i] + 2.0 * k2[i] + 2.0 * k3[i] + k4[i]);
}
`;

const GPU_STAGE_WORKGROUP_SIZE = 64;
const UINT32_MAX = 0xFFFF_FFFF;

async function compileGpuModule(device, code, label) {
    const module = device.createShaderModule({ code, label });
    const info = await module.getCompilationInfo();
    const errors = info.messages.filter((m) => m.type === 'error');
    if (errors.length > 0) {
        throw new Error(`${label} WGSL error: ${errors[0].message}`);
    }
    return module;
}

function integerField(value, field, label, minValue = 0) {
    const parsed = value?.[field];
    if (!Number.isSafeInteger(parsed) || parsed < minValue) {
        throw new Error(
            `${label} has invalid ${field} metadata (${value?.[field]}).`
        );
    }
    return parsed;
}

function safePositiveInteger(value, label) {
    if (!Number.isSafeInteger(value) || value < 1) {
        throw new Error(`${label} has invalid integer metadata (${value}).`);
    }
    return value;
}

function finiteNumberField(value, field, label) {
    const parsed = value?.[field];
    if (typeof parsed !== 'number' || !Number.isFinite(parsed)) {
        throw new Error(`${label} has invalid ${field} metadata (${value?.[field]}).`);
    }
    return parsed;
}

function u32Value(value, label) {
    if (!Number.isSafeInteger(value) || value < 0 || value > UINT32_MAX) {
        throw new Error(`${label}=${value} cannot be represented as a WGSL u32.`);
    }
    return value;
}

function hasOwn(value, field) {
    return value !== null
        && typeof value === 'object'
        && Object.prototype.hasOwnProperty.call(value, field);
}

function pSlotIndex(slot) {
    if (!slot || typeof slot !== 'object') {
        return null;
    }
    if (slot.P && Number.isSafeInteger(slot.P.index)) {
        return slot.P.index;
    }
    if (slot.kind === 'P' && Number.isSafeInteger(slot.index)) {
        return slot.index;
    }
    return null;
}

export function gpuPIndexForName(prep, name) {
    const bindings = prep?.var_layout?.bindings || prep?.layout?.bindings || {};
    return pSlotIndex(bindings[name]);
}

function gpuLiveInputBindings(prep, names) {
    const inputNames = Array.isArray(names) && names.length > 0
        ? names
        : (Array.isArray(prep?.input_names) ? prep.input_names : []);
    const bindings = [];
    for (const name of inputNames) {
        const index = gpuPIndexForName(prep, name);
        if (Number.isSafeInteger(index)) {
            bindings.push({ name, index });
        }
    }
    return bindings;
}

function liveInputValue(source, name) {
    if (typeof source === 'function') {
        return source(name);
    }
    if (source && typeof source === 'object') {
        return source[name];
    }
    return undefined;
}

function abortError(message = 'Stopped') {
    if (typeof DOMException === 'function') {
        return new DOMException(message, 'AbortError');
    }
    const error = new Error(message);
    error.name = 'AbortError';
    return error;
}

function throwIfAborted(signal) {
    if (signal?.aborted) {
        throw abortError();
    }
}

function wgslUsesRuntimeTime(wgsl) {
    const withoutDummyReads = String(wgsl || '').replace(/_\s*=\s*u\.time\s*;/g, '');
    return /\bu\.time\b/.test(withoutDummyReads);
}

function signedIntegerField(value, field, label) {
    const parsed = value?.[field];
    if (!Number.isSafeInteger(parsed)) {
        throw new Error(
            `${label} has invalid ${field} metadata (${value?.[field]}).`
        );
    }
    return parsed;
}

function checkedMetadataAdd(left, right, label) {
    const value = left + right;
    if (!Number.isSafeInteger(value)) {
        throw new Error(`${label} overflows JavaScript safe integer metadata range.`);
    }
    return value;
}

function checkedMetadataMul(left, right, label) {
    const value = left * right;
    if (!Number.isSafeInteger(value)) {
        throw new Error(`${label} overflows JavaScript safe integer metadata range.`);
    }
    return value;
}

function checkedWorkgroupCount(
    rows,
    workgroupSize,
    label,
    maxWorkgroups,
    usage = 'dispatch',
) {
    const limit = safePositiveInteger(maxWorkgroups, `${label} workgroup limit`);
    const groups = Math.floor((rows - 1) / workgroupSize) + 1;
    if (!Number.isSafeInteger(groups) || groups < 1) {
        throw new Error(`${label} ${usage} workgroup count is invalid.`);
    }
    if (groups > limit) {
        throw new Error(
            `${label} ${usage} needs ${groups} workgroups, exceeding `
            + `device limit ${limit}.`
        );
    }
    return groups;
}

function storageByteSize(elementCount, label) {
    const bytes = checkedMetadataMul(elementCount, 4, `${label} byte size`);
    return Math.max(16, bytes);
}

function deviceWorkgroupLimit(device) {
    return safePositiveInteger(
        device?.limits?.maxComputeWorkgroupsPerDimension,
        'GPU device maxComputeWorkgroupsPerDimension',
    );
}

function positiveFiniteStep(value, label) {
    if (value <= 0) {
        throw new Error(`GPU simulation ${label}=${value} must be greater than zero.`);
    }
    if (!Number.isFinite(value)) {
        throw new Error(`GPU simulation ${label} is not finite.`);
    }
    return value;
}

export function gpuRk4StepPlan(tStart, tEnd, outputDt, internalDt) {
    if (tEnd < tStart) {
        throw new Error(`GPU simulation t_end=${tEnd} is before t_start=${tStart}.`);
    }
    positiveFiniteStep(outputDt, 'output dt');
    positiveFiniteStep(internalDt, 'internal_dt');
    const duration = tEnd - tStart;
    if (duration === 0) {
        return { outputCount: 0, internalSteps: 0, outputDt, internalDt };
    }
    const rawOutputs = duration / outputDt;
    if (!Number.isFinite(rawOutputs)) {
        throw new Error('GPU simulation output count is not finite.');
    }
    const outputCount = Math.max(1, Math.ceil(rawOutputs - 1e-9));
    if (!Number.isSafeInteger(outputCount)) {
        throw new Error('GPU simulation output count exceeds JavaScript safe integer range.');
    }

    let internalSteps = 0;
    let from = tStart;
    for (let output = 1; output <= outputCount; output++) {
        const target = Math.min(tEnd, tStart + output * outputDt);
        const interval = Math.max(0, target - from);
        const intervalSteps = interval > 0
            ? Math.max(1, Math.ceil(interval / internalDt - 1e-9))
            : 0;
        internalSteps += intervalSteps;
        if (!Number.isSafeInteger(internalSteps)) {
            throw new Error('GPU simulation internal step count exceeds JavaScript safe integer range.');
        }
        from = target;
    }
    return { outputCount, internalSteps, outputDt, internalDt };
}

function workgroupTotal(kernels, label) {
    return kernels.reduce(
        (total, kernel, index) => checkedMetadataAdd(
            total,
            kernel.workgroups,
            `${label}[${index}] workgroup total`,
        ),
        0,
    );
}

function markOutputSlot(covered, slot, label, rows, outputName) {
    if (!Number.isSafeInteger(slot) || slot < 0 || slot >= rows) {
        throw new Error(
            `${label} writes ${outputName} output ${slot} outside layout.rows=${rows}.`
        );
    }
    const previous = covered.get(slot);
    if (previous !== undefined) {
        throw new Error(
            `${label} overlaps ${outputName} output ${slot} already written by `
            + `${previous}.`
        );
    }
    covered.set(slot, label);
}

function firstMissingOutputSlot(rows, covered) {
    if (covered.size === rows) {
        return -1;
    }
    for (let slot = 0; slot < rows; slot++) {
        if (!covered.has(slot)) {
            return slot;
        }
    }
    return -1;
}

function outputMap(value, shape, label) {
    if (typeof value.output_map !== 'object' || value.output_map === null) {
        throw new Error(`${label} is missing native output_map metadata.`);
    }
    const start = integerField(value.output_map, 'start', `${label} output_map`);
    if (!Array.isArray(value.output_map.strides)) {
        throw new Error(`${label} output_map is missing strides metadata.`);
    }
    const strides = new Array(shape.length).fill(0);
    const seen = new Array(shape.length).fill(false);
    for (let termIndex = 0; termIndex < value.output_map.strides.length; termIndex++) {
        const term = value.output_map.strides[termIndex];
        const termLabel = `${label} output_map.strides[${termIndex}]`;
        const dimension = integerField(term, 'dimension', termLabel);
        const stride = signedIntegerField(term, 'stride', termLabel);
        if (dimension >= shape.length) {
            throw new Error(
                `${termLabel} targets dimension ${dimension}, but domain rank is `
                + `${shape.length}.`
            );
        }
        if (seen[dimension]) {
            throw new Error(`${termLabel} duplicates dimension ${dimension}.`);
        }
        seen[dimension] = true;
        strides[dimension] = stride;
    }
    return { start, strides };
}

function visitNativeOutputSlots(kernel, family, label, rows, outputName, visitSlot) {
    const kernelRows = integerField(kernel, 'rows', label);
    const familyRows = integerField(family, 'rows', `${label} native family`);
    if (familyRows !== kernelRows) {
        throw new Error(
            `${label} row count ${kernelRows} does not match native family rows `
            + `${familyRows}.`
        );
    }
    if (!Array.isArray(family.domain_shape) || family.domain_shape.length === 0) {
        throw new Error(`${label} native family is missing domain_shape metadata.`);
    }
    const shape = family.domain_shape.map((_, dim) => (
        integerField(family.domain_shape, dim, `${label} domain_shape`, 1)
    ));
    const domainRows = shape.reduce((product, dim, dimIndex) => (
        checkedMetadataMul(product, dim, `${label} domain_shape[${dimIndex}] product`)
    ), 1);
    if (domainRows !== kernelRows) {
        throw new Error(
            `${label} rows=${kernelRows} does not match domain_shape product `
            + `${domainRows}.`
        );
    }
    const kernelOutputMap = outputMap(kernel, shape, label);
    const familyOutputMap = outputMap(family, shape, `${label} native family`);
    if (familyOutputMap.start !== kernelOutputMap.start) {
        throw new Error(
            `${label} output_map.start ${kernelOutputMap.start} does not match native family `
            + `start ${familyOutputMap.start}.`
        );
    }
    if (kernelOutputMap.strides.some((stride, dim) => stride !== familyOutputMap.strides[dim])) {
        throw new Error(`${label} output_map.strides do not match native family metadata.`);
    }

    for (let row = 0; row < kernelRows; row++) {
        let remainder = row;
        let slot = kernelOutputMap.start;
        for (let dim = shape.length - 1; dim >= 0; dim--) {
            const index = remainder % shape[dim];
            remainder = Math.floor(remainder / shape[dim]);
            const term = checkedMetadataMul(
                index,
                kernelOutputMap.strides[dim],
                `${label} output_map dimension ${dim}`,
            );
            slot = checkedMetadataAdd(slot, term, `${label} output_map slot`);
        }
        if (slot < 0 || slot >= rows) {
            throw new Error(
                `${label} writes ${outputName} output ${slot} outside layout.rows=${rows}.`
            );
        }
        visitSlot(slot);
    }
}

function scalarOutputSlots(kernel, label) {
    const kernelRows = integerField(kernel, 'rows', label);
    if (!Array.isArray(kernel.output_indices)) {
        throw new Error(`${label} is missing scalar output_indices metadata.`);
    }
    if (kernel.output_indices.length !== kernelRows) {
        throw new Error(
            `${label} output_indices length ${kernel.output_indices.length} `
            + `does not match rows=${kernelRows}.`
        );
    }
    return kernel.output_indices.map((slot, slotIndex) => {
        if (!Number.isSafeInteger(slot)) {
            throw new Error(
                `${label} output_indices[${slotIndex}] has invalid slot metadata (${slot}).`
            );
        }
        return slot;
    });
}

function stringField(value, field, label) {
    const fieldValue = value?.[field];
    if (typeof fieldValue !== 'string' || fieldValue.length === 0) {
        throw new Error(`${label} has invalid ${field} metadata.`);
    }
    return fieldValue;
}

function stringArrayField(value, field, label) {
    const fieldValue = value?.[field];
    if (!Array.isArray(fieldValue) || fieldValue.length === 0) {
        throw new Error(`${label} has invalid ${field} metadata.`);
    }
    return fieldValue.map((entry, index) => {
        if (typeof entry !== 'string' || entry.length === 0) {
            throw new Error(`${label}.${field}[${index}] has invalid prefix metadata.`);
        }
        return entry;
    });
}

function sameStrings(left, right) {
    return left.length === right.length
        && left.every((entry, index) => entry === right[index]);
}

function validatedEntryPrefixes(block, options) {
    const {
        layoutLabel,
        expectedNativeEntryPrefixes,
        expectedScalarEntryPrefix,
    } = options;
    if (Object.prototype.hasOwnProperty.call(block ?? {}, 'kernel_prefix')) {
        throw new Error(`${layoutLabel} has stale kernel_prefix metadata.`);
    }
    const prefixes = block?.entry_prefixes;
    if (typeof prefixes !== 'object' || prefixes === null) {
        throw new Error(`${layoutLabel} has invalid entry_prefixes metadata.`);
    }
    const nativeEntryPrefixes = stringArrayField(
        prefixes, 'native', `${layoutLabel} entry_prefixes`);
    const scalarEntryPrefix = stringField(
        prefixes, 'scalar', `${layoutLabel} entry_prefixes`);
    if (!sameStrings(nativeEntryPrefixes, expectedNativeEntryPrefixes)) {
        throw new Error(
            `${layoutLabel} native entry_prefixes must be `
            + `${expectedNativeEntryPrefixes.join(', ')}; got `
            + `${nativeEntryPrefixes.join(', ')}.`
        );
    }
    if (scalarEntryPrefix !== expectedScalarEntryPrefix) {
        throw new Error(
            `${layoutLabel} scalar entry_prefix must be ${expectedScalarEntryPrefix}; `
            + `got ${scalarEntryPrefix}.`
        );
    }
    return { nativeEntryPrefixes, scalarEntryPrefix };
}

function validatedKernelSchedule(block, options) {
    const {
        layoutLabel,
        kernelEntryLabel,
        outputName,
        nativeEntryPrefixes: expectedNativeEntryPrefixes,
        scalarEntryPrefix: expectedScalarEntryPrefix,
        denseOutputRequired,
        allowEmptySchedule = false,
        staleManifestHint = '',
    } = options;
    const { nativeEntryPrefixes, scalarEntryPrefix } = validatedEntryPrefixes(block, {
        layoutLabel,
        expectedNativeEntryPrefixes,
        expectedScalarEntryPrefix,
    });
    const rows = integerField(block, 'rows', layoutLabel);
    const layoutWorkgroupSize = integerField(block, 'workgroup_size', layoutLabel, 1);
    const chunkSize = integerField(block, 'chunk_size', layoutLabel, 1);
    if (chunkSize !== layoutWorkgroupSize) {
        throw new Error(
            `${layoutLabel} chunk_size=${chunkSize} does not match `
            + `workgroup_size=${layoutWorkgroupSize}.`
        );
    }
    if (!Array.isArray(block.kernels)) {
        throw new Error(
            `${layoutLabel} has invalid kernels metadata.${staleManifestHint}`
        );
    }
    const kernelCount = integerField(block, 'kernel_count', layoutLabel);
    if (kernelCount !== block.kernels.length) {
        throw new Error(
            `${layoutLabel} kernel_count=${kernelCount} does not match `
            + `${block.kernels.length} ${outputName} kernel entries.`
        );
    }
    const scalarChunkCount = integerField(block, 'chunks', layoutLabel);
    if (hasOwn(block, 'native_families') && !Array.isArray(block.native_families)) {
        throw new Error(`${layoutLabel} has invalid native_families metadata.`);
    }
    const nativeFamilies = Array.isArray(block.native_families) ? block.native_families : [];
    if (block.kernels.length === 0) {
        if (!allowEmptySchedule || rows !== 0) {
            throw new Error(
                `${layoutLabel} manifest has no kernel inventory.${staleManifestHint}`
            );
        }
        if (scalarChunkCount !== 0 || nativeFamilies.length !== 0) {
            throw new Error(
                `${layoutLabel} empty ${outputName} inventory must not report `
                + 'scalar chunks or native families.'
            );
        }
        return [];
    }
    const covered = new Map();
    const entries = new Set();
    let nativeIndex = 0;
    let scalarKernelCount = 0;
    const schedule = block.kernels.map((kernel) => {
        const entry = typeof kernel?.entry === 'string' ? kernel.entry : '';
        const label = `${kernelEntryLabel} ${kernel?.entry}`;
        const kernelRows = integerField(kernel, 'rows', label, 1);
        const workgroupSize = integerField(kernel, 'workgroup_size', label, 1);
        if (workgroupSize !== layoutWorkgroupSize) {
            throw new Error(
                `${label} workgroup_size=${workgroupSize} does not match `
                + `${layoutLabel} workgroup_size=${layoutWorkgroupSize}.`
            );
        }
        if (entry.length === 0) {
            throw new Error(`${label} has invalid entry metadata.`);
        }
        if (entries.has(entry)) {
            throw new Error(`${label} duplicates ${outputName} kernel entry ${entry}.`);
        }
        entries.add(entry);
        const hasTensorOutput = hasOwn(kernel, 'output_map');
        const hasScalarOutput = hasOwn(kernel, 'start_slot')
            || hasOwn(kernel, 'output_indices');
        if (hasTensorOutput && hasScalarOutput) {
            throw new Error(
                `${label} mixes native tensor output metadata with scalar chunk metadata.`
            );
        }
        if (hasTensorOutput) {
            if (!nativeEntryPrefixes.some((prefix) => entry.startsWith(prefix))) {
                throw new Error(
                    `${label} native entry must start with one of `
                    + `${nativeEntryPrefixes.join(', ')}; got ${entry}.`
                );
            }
            const family = nativeFamilies[nativeIndex];
            if (!family) {
                throw new Error(
                    `${kernelEntryLabel} ${entry} has no matching native family metadata.`
                );
            }
            visitNativeOutputSlots(
                kernel,
                family,
                `${kernelEntryLabel} ${entry}`,
                rows,
                outputName,
                (slot) => {
                    markOutputSlot(
                        covered, slot, `${kernelEntryLabel} ${entry}`, rows, outputName);
                },
            );
            nativeIndex += 1;
        } else {
            if (!entry.startsWith(scalarEntryPrefix)) {
                throw new Error(
                    `${label} scalar chunk entry must start with ${scalarEntryPrefix}; `
                    + `got ${entry}.`
                );
            }
            integerField(kernel, 'start_slot', `${kernelEntryLabel} ${entry}`);
            scalarKernelCount += 1;
            for (const slot of scalarOutputSlots(kernel, `${kernelEntryLabel} ${entry}`)) {
                markOutputSlot(
                    covered, slot, `${kernelEntryLabel} ${entry}`, rows, outputName);
            }
        }
        return { entry, rows: kernelRows, workgroupSize };
    });
    if (nativeIndex !== nativeFamilies.length) {
        throw new Error(
            `${layoutLabel} has ${nativeFamilies.length} native families but scheduled `
            + `${nativeIndex} native ${outputName} kernels.`
        );
    }
    if (scalarChunkCount !== scalarKernelCount) {
        throw new Error(
            `${layoutLabel} chunks=${scalarChunkCount} does not match `
            + `${scalarKernelCount} scalar ${outputName} kernel entries.`
        );
    }
    if (denseOutputRequired) {
        const gap = firstMissingOutputSlot(rows, covered);
        if (gap !== -1) {
            throw new Error(
                `${layoutLabel} schedule does not cover ${outputName} output ${gap}; `
                + 'GPU RK4 requires a dense derivative vector.'
            );
        }
    }
    return schedule;
}

// The typed-function workspace the refresh entry reads at `binding`: one
// 32-bit word per issued cell. Null when the shader declares none.
export function gpuTypedWorkspace(layout) {
    const workspace = layout?.typed_workspace;
    if (workspace == null) return null;
    const binding = safePositiveInteger(workspace.binding, 'GPU typed workspace binding');
    const words = safePositiveInteger(workspace.cells_per_lane, 'GPU typed workspace cells');
    if (!layout.algebraic_refresh) {
        throw new Error('GPU typed workspace declared without an algebraic refresh entry.');
    }
    return {binding, words};
}

// The lane status the refresh keeps in its typed workspace: the cell of its
// three words (faulted calls, first fault site, its refresh row), and where
// each fault site and each refresh row is in the model's source. The lane
// steps at a fixed size, so every evaluation is an accepted one and the first
// fault since the run began is the one to report. Null when the shader keeps
// none.
export function gpuLaneStatus(layout) {
    const status = layout?.lane_status;
    if (status == null) return null;
    const workspace = gpuTypedWorkspace(layout);
    if (workspace == null) {
        throw new Error('GPU lane status declared without a typed workspace.');
    }
    const cell = status.cell;
    if (!Number.isSafeInteger(cell) || cell < 0 || cell + 3 > workspace.words) {
        throw new Error(`GPU lane status cell ${cell} is outside the typed workspace.`);
    }
    if (!Array.isArray(status.fault_sites) || !Array.isArray(status.rows)) {
        throw new Error('GPU lane status needs its fault sites and refresh rows.');
    }
    if (!Number.isSafeInteger(status.argument_fault)) {
        throw new Error('GPU lane status needs its argument-fault site.');
    }
    return {cell, sites: status.fault_sites, rows: status.rows, argumentFault: status.argument_fault};
}

// The message for the status words `[faults, site, row]`, or null when no
// call faulted.
export function gpuLaneFaultMessage(status, words) {
    const [faults, site, row] = words;
    if (faults === 0) return null;
    const what = site === status.argumentFault
        ? 'a call argument is not an Integer or Boolean value'
        : `a checked operation faulted at ${status.sites[site - 1] ?? 'an unknown site'}`;
    const calls = faults === 1 ? '1 call' : `${faults} calls`;
    return `GPU refresh: ${what}, evaluating the equation at ${status.rows[row] ?? 'an unknown row'} `
        + `(${calls} faulted).`;
}

// Normalize and validate the derivative kernel schedule in the wgsl-ode
// layout. Native kernels write through generated WGSL output maps, so the host
// only dispatches them; it still validates the maps before building pipelines
// because the RK4 path assumes a dense derivative vector matching state order.
export function derivativeKernelSchedule(layout) {
    return validatedKernelSchedule(layout, {
        layoutLabel: 'GPU layout',
        kernelEntryLabel: 'GPU kernel',
        outputName: 'derivative',
        nativeEntryPrefixes: ['derivative_rhs_map', 'derivative_rhs_stencil'],
        scalarEntryPrefix: 'derivative_rhs_chunk',
        denseOutputRequired: true,
        staleManifestHint: ' The WASM package predates stencil emission. '
            + 'Rebuild it from the wgsl-backend sources '
            + '(wasm-pack build crates/rumoca-bind-wasm).',
    });
}

export function gpuKernelDispatchPlan(
    schedule,
    label = 'GPU kernel schedule',
    maxWorkgroups = Number.MAX_SAFE_INTEGER,
) {
    if (!Array.isArray(schedule) || schedule.length === 0) {
        throw new Error(`${label} has no kernels to dispatch.`);
    }
    return schedule.map((kernel, index) => {
        const entry = stringField(kernel, 'entry', `${label}[${index}]`);
        const rows = integerField(kernel, 'rows', `${label}[${index}]`, 1);
        const workgroupSize = integerField(
            kernel, 'workgroupSize', `${label}[${index}]`, 1);
        return {
            entry,
            rows,
            workgroupSize,
            workgroups: checkedWorkgroupCount(
                rows,
                workgroupSize,
                `${label}[${index}] ${entry}`,
                maxWorkgroups,
            ),
        };
    });
}

// Acquire a WebGPU adapter, throwing actionable errors when WebGPU is
// unavailable. Returns a GPUAdapter suitable for `runGpuSimulation`.
export async function probeGpu() {
    if (!navigator.gpu) {
        throw new Error(
            'GPU requested but WebGPU is not available in this '
            + 'browser. Uncheck GPU to run on the CPU (WASM) path.'
        );
    }
    const adapter = await navigator.gpu.requestAdapter()
        || await navigator.gpu.requestAdapter({ forceFallbackAdapter: true });
    if (!adapter) {
        throw new Error(
            'GPU requested but no WebGPU adapter was found. '
            + 'On Linux Chrome, WebGPU is off by default: enable '
            + 'chrome://flags/#enable-unsafe-webgpu (or launch with '
            + '--enable-unsafe-webgpu --enable-features=Vulkan) and '
            + 'reload. Or uncheck GPU to run on the CPU (WASM) path.'
        );
    }
    return adapter;
}

// Advance by integer tick index; accumulating dt drifts on long runs.
export function gpuPeriodicClock(metadata, start) {
    if (!metadata) return null;
    const rational = (pair, label) => {
        if (!Array.isArray(pair) || pair.length !== 2 || !pair.every(Number.isSafeInteger)
            || pair[1] <= 0) throw new Error(`Invalid GPU clock ${label}.`);
        return pair[0] / pair[1];
    };
    const period = rational(metadata.period, 'period');
    const phase = rational(metadata.phase, 'phase');
    if (!(period > 0) || !['absolute', 'simulation_start'].includes(metadata.anchor)) {
        throw new Error('Invalid GPU periodic clock.');
    }
    const origin = phase + (metadata.anchor === 'absolute' ? 0 : start);
    const tol = (t) => 8 * Number.EPSILON * Math.max(1, Math.abs(t));
    let tick = Math.max(0, Math.ceil((start - origin - tol(start)) / period));
    let next = origin + tick * period;
    return {
        get next() { return next; },
        consume(time) {
            if (next > time + tol(time)) return false;
            const previous = next;
            next = origin + (++tick) * period;
            if (!(next > previous + tol(previous)) || !Number.isSafeInteger(tick)) {
                throw new Error('GPU sample interval is below clock resolution.');
            }
            return true;
        },
    };
}

// Build a reusable GPU program for a prepared model: a WebGPU device, the
// compiled WGSL modules, compute pipelines, device buffers, and bind groups,
// plus a per-run `simulate(prep, onPhase)` closure.
//
// Everything built here is fully determined by the rendered shader and layout
// (i.e. the model source) and never by parameter *values*, so a parameter-only
// re-run can reuse the whole program and just re-upload y0/p0. `runGpuSimulation`
// caches the program keyed on `prep.wgsl`; call this directly only if you want
// to manage the program lifetime yourself.
//
//   adapter : GPUAdapter (from `probeGpu`)
//   prep    : the parsed JSON from WASM `prepare_gpu_simulation`
//             ({ wgsl, layout, n_states, y0, p0, t_start, t_end, dt, internal_dt })
//   onPhase : optional (message, fraction|null) progress callback
//
// Returns { device, simulate } where `simulate(prepNow, onPhaseNow)` runs the
// RK4 loop and resolves to a result shaped like `simulate_model`.
export async function buildGpuProgram(adapter, prep, onPhase = () => {}) {
    const layout = prep.layout || {};
    const nStates = integerField(prep, 'n_states', 'GPU preparation');
    const yLen = integerField(layout, 'y_len', 'GPU layout', 1);
    const rows = integerField(layout, 'rows', 'GPU layout');
    const pLen = integerField(layout, 'p_len', 'GPU layout');
    const runtimeEventRoots = integerField(layout, 'runtime_event_roots', 'GPU layout');
    if (runtimeEventRoots > 0) throw new Error('GPU periodic execution cannot locate event roots.');
    u32Value(nStates, 'GPU preparation n_states');
    if (rows === 0 || nStates === 0) {
        throw new Error('Model has no continuous states to integrate on the GPU.');
    }
    if (rows !== nStates) {
        throw new Error(
            `GPU path expects one derivative row per state (rows=${rows}, `
            + `states=${nStates}); this model is not supported yet.`
        );
    }
    const derivativeSchedule = derivativeKernelSchedule(layout);

    const device = await adapter.requestDevice();
    const maxWorkgroups = deviceWorkgroupLimit(device);
    const kernelList = gpuKernelDispatchPlan(
        derivativeSchedule, 'GPU derivative kernel schedule', maxWorkgroups);
    onPhase('Parsing GPU kernels (WGSL)', null);
    const derModule = await compileGpuModule(device, prep.wgsl, 'wgsl-ode');
    const stageModule = await compileGpuModule(device, GPU_STAGE_WGSL, 'rk4-stage');
    const combineModule = await compileGpuModule(device, GPU_COMBINE_WGSL, 'rk4-combine');

    let pipelinesBuilt = 0;
    const clockInfo = layout.periodic_tick;
    const totalPipelines = kernelList.length + 2 + Number(Boolean(clockInfo)) + Number(Boolean(layout.algebraic_refresh));
    onPhase(`Building GPU pipelines (0/${totalPipelines})`, 0);
    const recordPipelineBuilt = (pipeline) => {
        pipelinesBuilt += 1;
        onPhase(
            `Building GPU pipelines (${pipelinesBuilt}/${totalPipelines})`,
            pipelinesBuilt / totalPipelines
        );
        return pipeline;
    };
    const derPipelines = await Promise.all(
        kernelList.map((kernel) => device.createComputePipelineAsync({
            layout: 'auto',
            compute: { module: derModule, entryPoint: kernel.entry },
        }).then(recordPipelineBuilt))
    );
    const refreshPipeline = layout.algebraic_refresh ? await device.createComputePipelineAsync({
        layout: 'auto', compute: {module: derModule, entryPoint: layout.algebraic_refresh},
    }).then(recordPipelineBuilt) : null;
    const tickPipeline = clockInfo ? await device.createComputePipelineAsync({
        layout: 'auto', compute: { module: derModule, entryPoint: clockInfo.entry },
    }).then(recordPipelineBuilt) : null;
    const axpyPipeline = await device.createComputePipelineAsync({
        layout: 'auto', compute: { module: stageModule, entryPoint: 'axpy' },
    }).then(recordPipelineBuilt);
    const combinePipeline = await device.createComputePipelineAsync({
        layout: 'auto', compute: { module: combineModule, entryPoint: 'combine' },
    }).then(recordPipelineBuilt);

    const storage = (len, label) => device.createBuffer({
        label,
        size: storageByteSize(len, label),
        usage: GPUBufferUsage.STORAGE | GPUBufferUsage.COPY_DST | GPUBufferUsage.COPY_SRC,
    });
    const yBuf = storage(yLen, 'y');
    const yStage = storage(yLen, 'y-stage');
    const pBuf = storage(Math.max(pLen, 1), 'p');
    const kBufs = [0, 1, 2, 3].map((i) => storage(rows, `k${i + 1}`));

    const timeUniforms = [0, 1, 2, 3].map(() => device.createBuffer({
        size: 16, usage: GPUBufferUsage.UNIFORM | GPUBufferUsage.COPY_DST,
    }));
    const axpyUniforms = [0.5, 0.5, 1.0].map((scale) => {
        const buffer = device.createBuffer({
            size: 16, usage: GPUBufferUsage.UNIFORM | GPUBufferUsage.COPY_DST,
        });
        return buffer;
    });
    const combineUniform = device.createBuffer({
        size: 16, usage: GPUBufferUsage.UNIFORM | GPUBufferUsage.COPY_DST,
    });

    const derBind = (yIn, kOut, timeUniform) => derPipelines.map((pipe) => device.createBindGroup({
        layout: pipe.getBindGroupLayout(0),
        entries: [
            { binding: 0, resource: { buffer: yIn } },
            { binding: 1, resource: { buffer: pBuf } },
            { binding: 2, resource: { buffer: kOut } },
            { binding: 3, resource: { buffer: timeUniform } },
        ],
    }));
    // Each stage refreshes its own trial state at its own stage time.
    // The refresh dispatches run in queue order, so they share one workspace.
    const typedWorkspace = gpuTypedWorkspace(layout);
    const workspaceBuffer = typedWorkspace
        ? storage(typedWorkspace.words, 'typed workspace') : null;
    const workspaceEntries = typedWorkspace ? [{
        binding: typedWorkspace.binding,
        resource: {buffer: workspaceBuffer},
    }] : [];
    const laneStatus = gpuLaneStatus(layout);
    const refreshBind = (state, time) => refreshPipeline && device.createBindGroup({
        layout: refreshPipeline.getBindGroupLayout(0),
        entries: [
            {binding: 1, resource: {buffer: pBuf}},
            {binding: 3, resource: {buffer: time}},
            {binding: 5, resource: {buffer: state}},
            ...workspaceEntries,
        ],
    });
    const refreshBinds = [yBuf, yStage, yStage, yStage].map(
        (state, stage) => refreshBind(state, timeUniforms[stage]));
    const refresh = (enc, bind) => {
        if (!bind) return;
        const pass = enc.beginComputePass();
        pass.setPipeline(refreshPipeline);
        pass.setBindGroup(0, bind);
        pass.dispatchWorkgroups(1);
        pass.end();
    };
    const tickBind = tickPipeline ? device.createBindGroup({
        layout: tickPipeline.getBindGroupLayout(0),
        entries: [
            {binding: 0, resource: {buffer: yBuf}},
            {binding: 3, resource: {buffer: timeUniforms[0]}},
            {binding: 4, resource: {buffer: pBuf}},
        ],
    }) : null;
    const submitTick = (time) => {
        writeTime(timeUniforms[0], time);
        const enc = device.createCommandEncoder();
        refresh(enc, refreshBinds[0]);
        const pass = enc.beginComputePass();
        pass.setPipeline(tickPipeline);
        pass.setBindGroup(0, tickBind);
        pass.dispatchWorkgroups(1);
        pass.end();
        device.queue.submit([enc.finish()]);
    };
    const derBinds = [
        derBind(yBuf, kBufs[0], timeUniforms[0]),   // k1 = f(t, y)
        derBind(yStage, kBufs[1], timeUniforms[1]), // k2 = f(t + h/2, y + h/2 k1)
        derBind(yStage, kBufs[2], timeUniforms[2]), // k3 = f(t + h/2, y + h/2 k2)
        derBind(yStage, kBufs[3], timeUniforms[3]), // k4 = f(t + h, y + h k3)
    ];
    const axpyBind = (kBuf, uniform) => device.createBindGroup({
        layout: axpyPipeline.getBindGroupLayout(0),
        entries: [
            { binding: 0, resource: { buffer: yBuf } },
            { binding: 1, resource: { buffer: kBuf } },
            { binding: 2, resource: { buffer: yStage } },
            { binding: 3, resource: { buffer: uniform } },
        ],
    });
    const axpyBinds = [
        axpyBind(kBufs[0], axpyUniforms[0]),
        axpyBind(kBufs[1], axpyUniforms[1]),
        axpyBind(kBufs[2], axpyUniforms[2]),
    ];
    const combineBind = device.createBindGroup({
        layout: combinePipeline.getBindGroupLayout(0),
        entries: [
            { binding: 0, resource: { buffer: kBufs[0] } },
            { binding: 1, resource: { buffer: kBufs[1] } },
            { binding: 2, resource: { buffer: kBufs[2] } },
            { binding: 3, resource: { buffer: kBufs[3] } },
            { binding: 4, resource: { buffer: yBuf } },
            { binding: 5, resource: { buffer: combineUniform } },
        ],
    });

    const stageGroups = checkedWorkgroupCount(
        nStates,
        GPU_STAGE_WORKGROUP_SIZE,
        'GPU RK4 stage',
        maxWorkgroups,
    );
    const dispatchDer = (enc, stage) => {
        refresh(enc, refreshBinds[stage]);
        const pass = enc.beginComputePass();
        derPipelines.forEach((pipe, c) => {
            pass.setPipeline(pipe);
            pass.setBindGroup(0, derBinds[stage][c]);
            pass.dispatchWorkgroups(kernelList[c].workgroups);
        });
        pass.end();
    };
    const dispatchStage = (enc, pipeline, bind) => {
        const pass = enc.beginComputePass();
        pass.setPipeline(pipeline);
        pass.setBindGroup(0, bind);
        pass.dispatchWorkgroups(stageGroups);
        pass.end();
    };

    const yReadBytes = checkedMetadataMul(yLen, 4, 'y readback byte size');
    // The lane status follows the sample in the readback.
    const statusBytes = laneStatus ? 12 : 0;
    const readback = device.createBuffer({
        size: Math.max(16, yReadBytes + statusBytes),
        usage: GPUBufferUsage.COPY_DST | GPUBufferUsage.MAP_READ,
    });
    const writeTime = (buffer, t) => device.queue.writeBuffer(
        buffer, 0, new Float32Array([t, 0, 0, 0]));
    const writeStepUniforms = (h) => {
        for (let i = 0; i < axpyUniforms.length; i++) {
            const data = new ArrayBuffer(16);
            new Float32Array(data, 0, 1)[0] = [0.5, 0.5, 1.0][i] * h;
            new Uint32Array(data, 4, 1)[0] = nStates;
            device.queue.writeBuffer(axpyUniforms[i], 0, data);
        }
        const data = new ArrayBuffer(16);
        new Float32Array(data, 0, 1)[0] = h / 6.0;
        new Uint32Array(data, 4, 1)[0] = nStates;
        device.queue.writeBuffer(combineUniform, 0, data);
    };
    const writeStageTimes = (t, h) => {
        writeTime(timeUniforms[0], t);
        writeTime(timeUniforms[1], t + h / 2);
        writeTime(timeUniforms[2], t + h / 2);
        writeTime(timeUniforms[3], t + h);
    };
    const encodeRk4Step = (enc, copyOutput) => {
        dispatchDer(enc, 0);
        dispatchStage(enc, axpyPipeline, axpyBinds[0]);
        dispatchDer(enc, 1);
        dispatchStage(enc, axpyPipeline, axpyBinds[1]);
        dispatchDer(enc, 2);
        dispatchStage(enc, axpyPipeline, axpyBinds[2]);
        dispatchDer(enc, 3);
        dispatchStage(enc, combinePipeline, combineBind);
        if (copyOutput && !refreshPipeline) {
            enc.copyBufferToBuffer(yBuf, 0, readback, 0, yReadBytes);
        }
    };
    const copyRefreshedOutput = (time) => {
        writeTime(timeUniforms[0], time);
        const enc = device.createCommandEncoder();
        refresh(enc, refreshBinds[0]);
        enc.copyBufferToBuffer(yBuf, 0, readback, 0, yReadBytes);
        if (laneStatus) {
            enc.copyBufferToBuffer(
                workspaceBuffer, 4 * laneStatus.cell, readback, yReadBytes, statusBytes);
        }
        device.queue.submit([enc.finish()]);
    };
    let lastStepDt = NaN;
    const submitRk4Step = (t, h, copyOutput) => {
        if (h !== lastStepDt) {
            writeStepUniforms(h);
            lastStepDt = h;
        }
        writeStageTimes(t, h);
        const enc = device.createCommandEncoder();
        encodeRk4Step(enc, copyOutput);
        device.queue.submit([enc.finish()]);
    };

    // Per-run execution. Only y0/p0 change when a parameter slider moves, so
    // this re-uploads them and steps the RK4 loop; the device, modules,
    // pipelines, buffers, and bind groups above are reused untouched.
    async function simulate(prepNow, onPhaseNow = () => {}, options = {}) {
        const now = () => performance.now();
        const profile = {
            uploadMs: 0,
            liveInputMs: 0,
            uniformWriteMs: 0,
            encodeSubmitMs: 0,
            readbackMs: 0,
            sampleCopyMs: 0,
            shapeMs: 0,
            submits: 0,
            readbacks: 0,
            batchedIntervals: 0,
            unbatchedSteps: 0,
            derivativeDispatches: 0,
            stageDispatches: 0,
            periodicTicks: 0,
            algebraicDispatches: 0,
        };
        const signal = options?.signal;
        throwIfAborted(signal);
        const tStart = finiteNumberField(prepNow, 't_start', 'GPU preparation');
        const tEnd = finiteNumberField(prepNow, 't_end', 'GPU preparation');
        const outputDt = finiteNumberField(prepNow, 'dt', 'GPU preparation');
        const internalDt = hasOwn(prepNow, 'internal_dt')
            ? finiteNumberField(prepNow, 'internal_dt', 'GPU preparation')
            : outputDt;
        const stepPlan = gpuRk4StepPlan(tStart, tEnd, outputDt, internalDt);
        const y0 = new Float32Array(prepNow.y0 || []);
        const pValues = new Float32Array(prepNow.p0 || []);
        let tMeasure = now();
        device.queue.writeBuffer(yBuf, 0, y0);
        device.queue.writeBuffer(yStage, 0, y0);
        device.queue.writeBuffer(pBuf, 0, pValues);
        if (laneStatus) {
            device.queue.writeBuffer(workspaceBuffer, 4 * laneStatus.cell, new Uint32Array(3));
        }
        profile.uploadMs += now() - tMeasure;

        const liveInputSource = options?.liveInputs;
        const liveInputBindings = liveInputSource
            ? gpuLiveInputBindings(prepNow, options.liveInputNames)
            : [];
        const writeLiveInputs = () => {
            if (liveInputBindings.length === 0) {
                return;
            }
            const liveStart = now();
            for (const binding of liveInputBindings) {
                const value = Number(liveInputValue(liveInputSource, binding.name));
                if (!Number.isFinite(value)) {
                    continue;
                }
                if (pValues[binding.index] !== value) {
                    pValues[binding.index] = value;
                    device.queue.writeBuffer(pBuf, 4 * binding.index, pValues.subarray(binding.index, binding.index + 1));
                }
            }
            profile.liveInputMs += now() - liveStart;
        };
        writeLiveInputs();

        const clock = gpuPeriodicClock(prepNow.layout.periodic_tick, tStart);
        const applyTick = (time) => {
            if (clock?.consume(time)) {
                submitTick(time);
                profile.periodicTicks++;
                profile.submits++;
            }
        };
        applyTick(tStart);
        const times = [tStart];
        const readSample = async () => {
            const readStart = now();
            await readback.mapAsync(GPUMapMode.READ);
            profile.readbackMs += now() - readStart;
            profile.readbacks += 1;
            try {
                throwIfAborted(signal);
                const copyStart = now();
                const sample = Array.from(new Float32Array(readback.getMappedRange(0, yReadBytes)));
                profile.sampleCopyMs += now() - copyStart;
                if (laneStatus) {
                    const words = Array.from(
                        new Uint32Array(readback.getMappedRange(yReadBytes, statusBytes)));
                    const fault = gpuLaneFaultMessage(laneStatus, words);
                    if (fault) throw new Error(fault);
                }
                return sample;
            } finally {
                readback.unmap();
            }
        };
        if (refreshPipeline) {
            copyRefreshedOutput(tStart);
            profile.submits++;
        }
        const samples = [refreshPipeline ? await readSample() : Array.from(y0)];
        let completedSteps = 0;
        onPhaseNow(`Simulating on WebGPU (0/${stepPlan.internalSteps} RK4 steps)`, 0);
        const wallStart = performance.now();
        const canBatchInterval =
            !clock && !wgslUsesRuntimeTime(prepNow.wgsl || prep.wgsl)
            && !options?.liveInputs;

        let t = tStart;
        const timeTol = Math.max(1e-9, Math.abs(tEnd - tStart) * 1e-12);
        for (let output = 1; output <= stepPlan.outputCount; output++) {
            throwIfAborted(signal);
            const target = Math.min(tEnd, tStart + output * outputDt);
            const interval = target - t;
            const batchSteps = Math.round(interval / internalDt);
            const batchable = canBatchInterval
                && batchSteps > 0
                && Math.abs(batchSteps * internalDt - interval) <= Math.max(timeTol, 1e-9);
            if (batchable) {
                writeLiveInputs();
                if (internalDt !== lastStepDt) {
                    const uniformStart = now();
                    writeStepUniforms(internalDt);
                    profile.uniformWriteMs += now() - uniformStart;
                    lastStepDt = internalDt;
                }
                const encodeStart = now();
                const enc = device.createCommandEncoder();
                for (let step = 0; step < batchSteps; step++) {
                    throwIfAborted(signal);
                    encodeRk4Step(enc, step === batchSteps - 1);
                    completedSteps += 1;
                }
                device.queue.submit([enc.finish()]);
                profile.encodeSubmitMs += now() - encodeStart;
                profile.submits += 1;
                profile.batchedIntervals += 1;
                profile.derivativeDispatches += batchSteps * 4 * kernelList.length;
                profile.stageDispatches += batchSteps * 4;
                t = target;
            } else {
                while (t < target) {
                    throwIfAborted(signal);
                    const boundary = Math.min(target, clock?.next ?? Infinity);
                    const stepEnd = t + internalDt;
                    const roundoff = 8 * Number.EPSILON * Math.max(1, Math.abs(boundary));
                    const next = stepEnd >= boundary - roundoff ? boundary : stepEnd;
                    if (next <= t) throw new Error('GPU integration step cannot advance time.');
                    const h = next - t;
                    const copyOutput = next === target;
                    writeLiveInputs();
                    const submitStart = now();
                    submitRk4Step(t, h, copyOutput);
                    profile.encodeSubmitMs += now() - submitStart;
                    profile.submits += 1;
                    profile.unbatchedSteps += 1;
                    profile.derivativeDispatches += 4 * kernelList.length;
                    profile.stageDispatches += 4;
                    t = next;
                    applyTick(t);
                    completedSteps += 1;
                }
            }
            if (refreshPipeline) {
                copyRefreshedOutput(target);
                profile.submits++;
            }
            samples.push(await readSample());
            times.push(target);
            if (output % 5 === 0 || output === stepPlan.outputCount) {
                onPhaseNow(
                    `Simulating on WebGPU (${completedSteps} RK4 steps)`,
                    output / stepPlan.outputCount
                );
            }
        }
        if (refreshPipeline) {
            profile.algebraicDispatches = 4 * completedSteps + profile.periodicTicks + samples.length;
        }
        const gpuSeconds = (performance.now() - wallStart) / 1000;

        // Shape the result like simulate_model so plots and viz scripts work unchanged.
        const shapeStart = now();
        const reportNames = prepNow.variable_names ?? prepNow.state_names;
        const names = Array.isArray(reportNames)
            ? reportNames.slice(0, yLen)
            : [];
        for (let i = 0; i < yLen; i++) {
            if (!names[i]) names[i] = `y[${i}]`;
        }
        const allData = [times];
        for (let i = 0; i < yLen; i++) {
            allData.push(samples.map((row) => row[i]));
        }
        profile.shapeMs += now() - shapeStart;
        const eventNote = clock ? ' · sampled events' : '';
        return {
            payload: {
                names,
                allData,
                nStates,
                simDetails: {
                    actual: { t_start: tStart, t_end: times[times.length - 1], points: times.length, variables: names.length },
                    requested: {
                        solver: `wgsl-ode RK4 (f32)${eventNote}`,
                        t_start: tStart,
                        t_end: tEnd,
                        dt: outputDt,
                        internal_dt: internalDt,
                    },
                },
            },
            metrics: {
                simulateSeconds: gpuSeconds,
                derivativeKernels: kernelList.length,
                derivativeWorkgroups: workgroupTotal(
                    kernelList, 'GPU derivative kernel schedule'),
                profile,
            },
        };
    }

    return { device, simulate };
}

// Module-level fallback cache for callers that do not supply their own. Pass an
// explicit per-instance `cache` object (e.g. one per widget) when running
// independent models concurrently so they do not evict each other.
const sharedGpuCache = {};

// Integrate a prepared model on the GPU with fixed-step RK4, reusing a compiled
// program across runs.
//
//   adapter : GPUAdapter (from `probeGpu`)
//   prep    : the parsed JSON from WASM `prepare_gpu_simulation`
//   onPhase : optional (message, fraction|null) progress callback
//   cache   : caller-owned `{ program?, wgsl? }` holder; defaults to a shared
//             module-level cache
//
// The program (device, modules, pipelines, buffers, bind groups) is fully
// determined by `prep.wgsl`, so a parameter-only re-run (same shader, new
// y0/p0) reuses the cached program and skips the shader recompile + pipeline
// rebuild entirely. A source edit re-renders the shader (new key -> rebuild,
// destroying the old device). If a reused device is lost (context loss, tab
// backgrounding), the cache is dropped so the next run rebuilds from a fresh
// device.
//
// Returns { payload: { names, allData, nStates, simDetails }, metrics } shaped
// like `simulate_model` so plots/viz scripts work unchanged.
export async function runGpuSimulation(
    adapter,
    prep,
    onPhase = () => {},
    cache = sharedGpuCache,
    options = {},
) {
    if (!cache.program || cache.wgsl !== prep.wgsl) {
        if (cache.program) {
            try { cache.program.device.destroy(); } catch (err) { /* device already lost */ }
            cache.program = null;
        }
        cache.program = await buildGpuProgram(adapter, prep, onPhase);
        cache.wgsl = prep.wgsl;
    }
    try {
        return await cache.program.simulate(prep, onPhase, options);
    } catch (err) {
        // A reused device can be lost (context loss, tab backgrounding).
        // Drop the cache so the next run rebuilds from a fresh device,
        // restoring the self-healing the per-run rebuild used to give.
        cache.program = null;
        cache.wgsl = null;
        throw err;
    }
}

// Run a compiler-issued Real value function with an independent invocation
// for each update. The caller owns parameters and the names of result slots.
export async function buildGpuValueProgram(adapter, prep) {
    if (prep?.profile !== 'wgsl-value-function-f32-v1') {
        throw new Error('GPU preparation did not return a callable Real value function.');
    }
    const layout = prep.var_layout;
    const pCount = integerField(layout, 'p_scalars', 'GPU value layout');
    const yCount = integerField(layout, 'y_scalars', 'GPU value layout', 1);
    const pLanes = Math.max(pCount, 1);
    const resultBytes = checkedMetadataMul(yCount, 4, 'GPU value output bytes');
    const device = await adapter.requestDevice();
    try {
        const wgsl = prep.wgsl + `
@group(0) @binding(0) var<storage, read> rumoca_inputs: array<f32>;
@group(0) @binding(1) var<storage, read_write> rumoca_outputs: array<f32>;
@compute @workgroup_size(1) fn rumoca_value_update() {
    var p: array<f32, ${pLanes}>;
    for (var i = 0u; i < ${pLanes}u; i++) { p[i] = rumoca_inputs[i]; }
    let next = rumoca_evaluate(p, 0.0);
    for (var i = 0u; i < ${yCount}u; i++) { rumoca_outputs[i] = next[i]; }
}`;
        const module = await compileGpuModule(device, wgsl, 'Callable value function');
        const pipeline = await device.createComputePipelineAsync({
            layout: 'auto', compute: { module, entryPoint: 'rumoca_value_update' },
        });
        const input = device.createBuffer({
            size: storageByteSize(pLanes, 'GPU value input'),
            usage: GPUBufferUsage.STORAGE | GPUBufferUsage.COPY_DST,
        });
        const output = device.createBuffer({
            size: storageByteSize(yCount, 'GPU value output'),
            usage: GPUBufferUsage.STORAGE | GPUBufferUsage.COPY_SRC,
        });
        const readback = device.createBuffer({
            size: resultBytes, usage: GPUBufferUsage.MAP_READ | GPUBufferUsage.COPY_DST,
        });
        const bindGroup = device.createBindGroup({
            layout: pipeline.getBindGroupLayout(0),
            entries: [
                { binding: 0, resource: { buffer: input } },
                { binding: 1, resource: { buffer: output } },
            ],
        });
        let busy = false;
        return {
            async evaluate(parameters) {
                if (parameters.length !== pCount || !parameters.every(value => Number.isFinite(Math.fround(value)))) {
                    throw new Error('GPU value inputs must match the prepared finite f32 slots.');
                }
                if (busy) throw new Error('GPU value update is already in progress.');
                busy = true;
                try {
                    device.queue.writeBuffer(input, 0, pCount ? new Float32Array(parameters) : new Float32Array(1));
                    const commands = device.createCommandEncoder();
                    const pass = commands.beginComputePass();
                    pass.setPipeline(pipeline);
                    pass.setBindGroup(0, bindGroup);
                    pass.dispatchWorkgroups(1);
                    pass.end();
                    commands.copyBufferToBuffer(output, 0, readback, 0, resultBytes);
                    device.queue.submit([commands.finish()]);
                    await readback.mapAsync(GPUMapMode.READ);
                    const values = new Float32Array(readback.getMappedRange()).slice();
                    readback.unmap();
                    if (!values.every(Number.isFinite)) throw new Error('GPU value function returned a nonfinite result.');
                    return values;
                } finally {
                    busy = false;
                }
            },
            free: () => device.destroy(),
        };
    } catch (error) {
        device.destroy();
        throw error;
    }
}
