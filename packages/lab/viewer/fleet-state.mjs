import {PeerTimeline} from "./fleet-timeline.mjs";

// A state frame carries catalog records. The catalog owns payload semantics;
// the joined room supplies the sender identity and the accepted authority.
export const stateAction = 'system-state';
export const stateVersion = 1;
const recordHeaderBytes = 24;
const maxFrameBytes = 65535;
const maxRecords = 32;
const maxIdentifierLength = 64;
const identifier = /^[a-zA-Z0-9][a-zA-Z0-9._:-]*$/;
const encoder = new TextEncoder();
const decoder = new TextDecoder("utf-8", {ignoreBOM: true});
const unsigned = (value, max) => Number.isInteger(value) && value >= 0 && value <= max;
const validId = value => typeof value === 'string' &&
  value.length <= maxIdentifierLength && identifier.test(value);

function validHeader({entity, model, revision, generation, sequence, sampledAt}) {
  return validId(entity) && validId(model) &&
    unsigned(revision, 0xffff) && unsigned(generation, 0xffffffff) &&
    unsigned(sequence, 0xffffffff) && Number.isFinite(sampledAt) && sampledAt >= 0 && sampledAt <= Number.MAX_SAFE_INTEGER;
}

export function packStateFrame(records) {
  if (!Array.isArray(records) || !records.length || records.length > maxRecords) return;
  let size = 2;
  const ids = new Set();
  for (const record of records) {
    if (!record || !validHeader(record) || ids.has(record.entity) ||
        !(record.payload instanceof Uint8Array) || !record.payload.length) return;
    ids.add(record.entity);
    size += recordHeaderBytes + record.entity.length + record.model.length + record.payload.length;
    if (size > maxFrameBytes) return;
  }

  const bytes = new Uint8Array(size);
  const view = new DataView(bytes.buffer);
  bytes[0] = stateVersion;
  bytes[1] = records.length;
  let offset = 2;
  for (const {entity, model, revision, generation, sequence, sampledAt, payload} of records) {
    bytes[offset] = entity.length;
    bytes[offset + 1] = model.length;
    view.setUint16(offset + 2, revision, true);
    view.setUint32(offset + 4, generation, true);
    view.setUint32(offset + 8, sequence, true);
    view.setFloat64(offset + 12, sampledAt, true);
    view.setUint32(offset + 20, payload.length, true);
    offset += recordHeaderBytes;
    bytes.set(encoder.encode(entity), offset);
    offset += entity.length;
    bytes.set(encoder.encode(model), offset);
    offset += model.length;
    bytes.set(payload, offset);
    offset += payload.length;
  }
  return bytes;
}

// The resolver checks the joined peer and locally accepted epoch, then
// returns the schema and previous accepted record for this entity. Neither it
// nor the schema decoder changes renderer or authority state.
export function readStateFrame(bytes, peerId, resolve) {
  if (!(bytes instanceof Uint8Array) || bytes.length < 2 ||
      bytes.length > maxFrameBytes || bytes[0] !== stateVersion ||
      bytes[1] < 1 || bytes[1] > maxRecords) return;
  const view = new DataView(bytes.buffer, bytes.byteOffset, bytes.byteLength);
  const records = [];
  const ids = new Set();
  let offset = 2;
  for (let i = 0; i < bytes[1]; i++) {
    if (offset + recordHeaderBytes > bytes.length) return;
    const entityLength = bytes[offset];
    const modelLength = bytes[offset + 1];
    const revision = view.getUint16(offset + 2, true);
    const generation = view.getUint32(offset + 4, true);
    const sequence = view.getUint32(offset + 8, true);
    const sampledAt = view.getFloat64(offset + 12, true);
    const length = view.getUint32(offset + 20, true);
    offset += recordHeaderBytes;
    if (!entityLength || !modelLength || entityLength > maxIdentifierLength ||
        modelLength > maxIdentifierLength || !length ||
        offset + entityLength + modelLength + length > bytes.length) return;

    const entity = decoder.decode(bytes.subarray(offset, offset + entityLength));
    offset += entityLength;
    const model = decoder.decode(bytes.subarray(offset, offset + modelLength));
    offset += modelLength;
    const record = {entity, model, revision, generation, sequence, sampledAt};
    if (!validHeader(record) || ids.has(entity)) return;
    ids.add(entity);

    const binding = resolve(peerId, record);
    if (!binding || binding.generation !== generation || binding.schema.revision !== revision ||
        length > binding.schema.maxBytes) return;
    const previous = binding.previous;
    if (previous && generation < previous.generation) return;
    if (previous && generation === previous.generation &&
        (previous.model !== model || previous.revision !== revision ||
         sequence <= previous.sequence || sampledAt <= previous.sampledAt)) return;
    const fields = binding.schema.read(bytes.subarray(offset, offset + length), record);
    if (fields === undefined) return;
    records.push({...record, fields});
    offset += length;
  }

  if (offset === bytes.length) return records;
}

// Call only after readStateFrame has validated the whole frame. Presentation
// holds discrete state at the same sample time as interpolated fields; its
// clock does not update the accepted snapshot used by physics.
export class StatePresentation {
  constructor(periodMs, minimumDelay) {
    this.periodMs = periodMs;
    this.minimumDelay = minimumDelay;
  }

  accept(record, arrival) {
    if (record.generation !== this.timeline?.latest?.data?.generation)
      this.timeline = new PeerTimeline(undefined, this.periodMs, this.minimumDelay);
    return this.timeline.receiveAt(record, record.sampledAt, arrival);
  }

  at(now) {
    if (!this.timeline) return;
    const {left, right, fraction} = this.timeline.presentationAt(now);
    return {
      left: left.fields,
      right: right.fields,
      fraction,
      discrete: (fraction < 1 ? left : right).fields,
      sampledAt: this.timeline.presentationTime,
    };
  }

  get latest() {
    return this.timeline?.latest?.data;
  }
}
