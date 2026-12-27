#!/usr/bin/env bun
"use strict";

// Offline ImprovedTerseObjectUpdate audit for NetworkCapture v1 files.
//
// Usage:
//   bun tools/nrpcap_avmotion_audit.js CAPTURE.nrpcap [--json result.json]
//
// The capture reader deliberately skips HTTP/EQ payloads without allocating
// them. LLUDP decoding and the ObjectUpdate/Compressed offsets mirror
// tools/nrpcap_avatar_audit.py and src/Viewer/UdpCircuit.hs.

const fs = require("node:fs");
const path = require("node:path");

const MAGIC = Buffer.from([0x4e, 0x52, 0x50, 0x43, 0x41, 0x50, 0x00, 0x00]);
const HEADER_BYTES = 32;
const PACKET_HEADER_BYTES = 6;
const FLAG_ZEROCODED = 0x80;
const FLAG_ACK = 0x10;
const PCODE_AVATAR = 47;
const POPULATED_EPSILON = 0.01;

function fail(message) {
  throw new Error(message);
}

function need(buffer, offset, size, what) {
  if (offset < 0 || size < 0 || offset + size > buffer.length) {
    fail(`truncated ${what}: need [${offset},${offset + size}), have ${buffer.length}`);
  }
}

function u16(buffer, offset) {
  need(buffer, offset, 2, "u16");
  return buffer.readUInt16LE(offset);
}

function u32(buffer, offset) {
  need(buffer, offset, 4, "u32");
  return buffer.readUInt32LE(offset);
}

function f32(buffer, offset) {
  need(buffer, offset, 4, "f32");
  return buffer.readFloatLE(offset);
}

function dequantizeU16(raw, lo, hi) {
  return lo + (raw / 65535.0) * (hi - lo);
}

function uuidText(buffer, offset) {
  need(buffer, offset, 16, "uuid");
  const hex = buffer.subarray(offset, offset + 16).toString("hex");
  return `${hex.slice(0, 8)}-${hex.slice(8, 12)}-${hex.slice(12, 16)}-${hex.slice(16, 20)}-${hex.slice(20)}`;
}

function skipVar1(buffer, offset, what) {
  need(buffer, offset, 1, `${what} length`);
  const end = offset + 1 + buffer[offset];
  need(buffer, offset, end - offset, what);
  return end;
}

function skipVar2(buffer, offset, what) {
  const end = offset + 2 + u16(buffer, offset);
  need(buffer, offset, end - offset, what);
  return end;
}

function zeroDecode(packet) {
  if (packet.length <= PACKET_HEADER_BYTES) return packet;
  const out = Buffer.allocUnsafe(65542);
  packet.copy(out, 0, 0, PACKET_HEADER_BYTES);
  let src = PACKET_HEADER_BYTES;
  let dst = PACKET_HEADER_BYTES;
  while (src < packet.length) {
    const byte = packet[src++];
    if (byte !== 0) {
      out[dst++] = byte;
    } else if (src >= packet.length) {
      out[dst++] = 0;
    } else {
      const count = packet[src++];
      if (dst + count > out.length) fail("zero-coded packet expands beyond 65536-byte body");
      out.fill(0, dst, dst + count);
      dst += count;
    }
  }
  return out.subarray(0, dst);
}

function decodePacket(rawPacket) {
  need(rawPacket, 0, PACKET_HEADER_BYTES, "LLUDP packet header");
  const flags = rawPacket[0];
  let packet = rawPacket;
  if ((flags & FLAG_ACK) !== 0) {
    const ackCount = packet[packet.length - 1];
    const ackStart = packet.length - 1 - 4 * ackCount;
    if (ackStart < PACKET_HEADER_BYTES) fail("appended ACK list overlaps packet header");
    packet = packet.subarray(0, ackStart);
  }
  if ((flags & FLAG_ZEROCODED) !== 0) packet = zeroDecode(packet);
  // Byte 5 (plain) counts extra-header bytes AFTER the message number, inside the
  // zero-coded part: skipped after the number, before the payload.
  const extra = packet[5];
  const after = (width) => {
    need(packet, PACKET_HEADER_BYTES + width, extra, "extra header");
    return packet.subarray(PACKET_HEADER_BYTES + width + extra);
  };
  need(packet, PACKET_HEADER_BYTES, 1, "message id");
  const high = packet[PACKET_HEADER_BYTES];
  if (high !== 0xff) {
    return { opcode: `High${high}`, payload: after(1) };
  }
  need(packet, PACKET_HEADER_BYTES, 2, "medium message id");
  const medium = packet[PACKET_HEADER_BYTES + 1];
  if (medium !== 0xff) {
    return { opcode: `Medium${medium}`, payload: after(2) };
  }
  need(packet, PACKET_HEADER_BYTES, 4, "low message id");
  const low = packet.readUInt16BE(PACKET_HEADER_BYTES + 2);
  return { opcode: `Low${low}`, payload: after(4) };
}

class CaptureReader {
  constructor(filename) {
    this.filename = filename;
    this.fd = fs.openSync(filename, "r");
    this.position = 0;
    this.size = fs.fstatSync(this.fd).size;
  }

  read(size, what) {
    if (this.position + size > this.size) {
      fail(`truncated ${what} at capture offset ${this.position}`);
    }
    const result = Buffer.allocUnsafe(size);
    let done = 0;
    while (done < size) {
      const got = fs.readSync(this.fd, result, done, size - done, this.position + done);
      if (got === 0) fail(`short read of ${what} at capture offset ${this.position + done}`);
      done += got;
    }
    this.position += size;
    return result;
  }

  skip(size, what) {
    if (this.position + size > this.size) {
      fail(`truncated ${what} at capture offset ${this.position}`);
    }
    this.position += size;
  }

  close() {
    fs.closeSync(this.fd);
  }
}

class AvatarStream {
  constructor(uuid, lid) {
    this.uuid = uuid;
    this.lid = lid;
    this.fullUpdates = 0;
    this.compressedUpdates = 0;
    this.terseUpdates = 0;
    this.fullDataUpdates = 0;
    this.changedUpdates = 0;
    this.fractionalPositions = 0;
    this.velocityPopulated = 0;
    this.accelerationPopulated = 0;
    this.firstNs = null;
    this.lastNs = null;
    this.lastPosition = null;
    this.lastVelocityPopulated = false;
    this.gaps = [];
    this.moveDeltas = [];
    this.changedGaps = [];
    this.velocityActiveGaps = [];
    this.velocityActiveDeltas = [];
    this.walkingLikeGaps = [];
    this.minComponentDelta = Infinity;
    this.minPositionUlp = Infinity;
    this.maxPositionUlp = 0;
    this.minVelocityNorm = Infinity;
    this.minAccelerationNorm = Infinity;
  }

  noteTerse(wallNs, position, velocity, acceleration, hasFullData) {
    this.terseUpdates++;
    let gap = null;
    if (this.firstNs === null) this.firstNs = wallNs;
    if (this.lastNs !== null && wallNs > this.lastNs) {
      gap = Number(wallNs - this.lastNs) * 1e-9;
      this.gaps.push(gap);
    }
    this.lastNs = wallNs;

    const vNorm = hasFullData ? Math.hypot(...velocity) : 0;
    const aNorm = hasFullData ? Math.hypot(...acceleration) : 0;
    const velocityIsPopulated = vNorm > POPULATED_EPSILON;

    const frac = position.some((v) => Math.abs(v - Math.round(v)) > 1.0e-5);
    if (frac) this.fractionalPositions++;
    for (const value of position) {
      // Region positions are normally O(1..256)m. Ignore exact/near zero here:
      // float32's subnormal ULP at zero is real but not representative of the
      // precision carried for an in-region avatar coordinate.
      const ulp = Math.abs(value) >= 1.0 ? float32Ulp(value) : NaN;
      if (ulp > 0 && Number.isFinite(ulp)) {
        this.minPositionUlp = Math.min(this.minPositionUlp, ulp);
        this.maxPositionUlp = Math.max(this.maxPositionUlp, ulp);
      }
    }

    if (this.lastPosition !== null) {
      const dx = position[0] - this.lastPosition[0];
      const dy = position[1] - this.lastPosition[1];
      const dz = position[2] - this.lastPosition[2];
      const distance = Math.hypot(dx, dy, dz);
      if (distance > 0) {
        this.changedUpdates++;
        this.moveDeltas.push(distance);
        if (gap !== null) this.changedGaps.push(gap);
        // Position-selected motion lane. The lower bound rejects stationary
        // float jitter; the upper bound rejects teleports/region-coordinate
        // discontinuities without filtering on the gap being measured.
        if (gap !== null && distance >= 0.01 && distance <= 3.0) {
          this.walkingLikeGaps.push(gap);
        }
        for (const delta of [Math.abs(dx), Math.abs(dy), Math.abs(dz)]) {
          if (delta > 0) this.minComponentDelta = Math.min(this.minComponentDelta, delta);
        }
      }
      if (gap !== null && (velocityIsPopulated || this.lastVelocityPopulated)) {
        this.velocityActiveGaps.push(gap);
        this.velocityActiveDeltas.push(distance);
      }
    }
    this.lastPosition = position;
    this.lastVelocityPopulated = velocityIsPopulated;

    if (hasFullData) {
      this.fullDataUpdates++;
      this.minVelocityNorm = Math.min(this.minVelocityNorm, vNorm);
      this.minAccelerationNorm = Math.min(this.minAccelerationNorm, aNorm);
      if (velocityIsPopulated) this.velocityPopulated++;
      if (aNorm > POPULATED_EPSILON) this.accelerationPopulated++;
    }
  }
}

const floatScratch = Buffer.allocUnsafe(4);
function float32Ulp(value) {
  if (!Number.isFinite(value)) return NaN;
  floatScratch.writeFloatLE(Math.abs(value), 0);
  const bits = floatScratch.readUInt32LE(0);
  if (bits >= 0x7f7fffff) return Infinity;
  floatScratch.writeUInt32LE(bits + 1, 0);
  return floatScratch.readFloatLE(0) - Math.abs(value);
}

function percentile(values, q) {
  if (values.length === 0) return null;
  const sorted = [...values].sort((a, b) => a - b);
  const index = (sorted.length - 1) * q;
  const lo = Math.floor(index);
  const hi = Math.ceil(index);
  if (lo === hi) return sorted[lo];
  const weight = index - lo;
  return sorted[lo] * (1 - weight) + sorted[hi] * weight;
}

function finiteOrNull(value) {
  return Number.isFinite(value) ? value : null;
}

function distribution(values) {
  return {
    n: values.length,
    min: values.length ? Math.min(...values) : null,
    p50: percentile(values, 0.50),
    p90: percentile(values, 0.90),
    p95: percentile(values, 0.95),
    p99: percentile(values, 0.99),
    max: values.length ? Math.max(...values) : null,
  };
}

function noteIdentity(state, lid, uuid, pcode, source) {
  if (pcode !== PCODE_AVATAR) {
    state.identityByLid.delete(lid);
    return null;
  }
  const key = `${uuid}:${lid}`;
  let stream = state.streams.get(key);
  if (!stream) {
    stream = new AvatarStream(uuid, lid);
    state.streams.set(key, stream);
  }
  state.identityByLid.set(lid, stream);
  if (source === "full") stream.fullUpdates++;
  else stream.compressedUpdates++;
  return stream;
}

function parseObjectDataPosition(data) {
  if (data.length === 76 || data.length === 140) {
    return [f32(data, 16), f32(data, 20), f32(data, 24)];
  }
  if (data.length === 60 || data.length === 124) {
    return [f32(data, 0), f32(data, 4), f32(data, 8)];
  }
  return null;
}

function parseFullObjects(payload, state) {
  need(payload, 0, 11, "ObjectUpdate header");
  const count = payload[10];
  let off = 11;
  for (let index = 0; index < count; index++) {
    const start = off;
    need(payload, start, 40, `ObjectUpdate block ${index + 1} fixed fields`);
    const lid = u32(payload, start);
    const uuid = uuidText(payload, start + 5);
    const pcode = payload[start + 25];

    const objectDataLength = payload[start + 40];
    need(payload, start + 41, objectDataLength, `ObjectUpdate block ${index + 1} ObjectData`);
    const objectData = payload.subarray(start + 41, start + 41 + objectDataLength);
    const stream = noteIdentity(state, lid, uuid, pcode, "full");
    if (stream) parseObjectDataPosition(objectData); // Bounds-check the position layout production consumes.

    off = start + 41 + objectDataLength;
    need(payload, off, 8 + 23, `ObjectUpdate block ${index + 1} ParentID/volume`);
    off += 8 + 23;
    off = skipVar2(payload, off, "TextureEntry");
    off = skipVar1(payload, off, "TextureAnim");
    off = skipVar2(payload, off, "NameValue");
    off = skipVar2(payload, off, "Data");
    off = skipVar1(payload, off, "Text");
    need(payload, off, 4, "TextColor");
    off += 4;
    off = skipVar1(payload, off, "MediaURL");
    off = skipVar1(payload, off, "PSBlock");
    off = skipVar1(payload, off, "ExtraParams");
    need(payload, off, 66, `ObjectUpdate block ${index + 1} fixed tail`);
    off += 66;
  }
  if (off !== payload.length) fail(`ObjectUpdate has ${payload.length - off} trailing bytes`);
}

function parseCompressedObjects(payload, state) {
  need(payload, 0, 11, "ObjectUpdateCompressed header");
  const count = payload[10];
  let off = 11;
  for (let index = 0; index < count; index++) {
    need(payload, off, 6, `ObjectUpdateCompressed block ${index + 1} header`);
    const length = u16(payload, off + 4);
    need(payload, off + 6, length, `ObjectUpdateCompressed block ${index + 1}`);
    const blob = payload.subarray(off + 6, off + 6 + length);
    need(blob, 0, 84, `ObjectUpdateCompressed block ${index + 1} fixed fields`);
    const uuid = uuidText(blob, 0);
    const lid = u32(blob, 16);
    const pcode = blob[20];
    noteIdentity(state, lid, uuid, pcode, "compressed");
    // Position is an exact float32 triple at blob offsets 40/44/48.
    f32(blob, 40); f32(blob, 44); f32(blob, 48);
    off += 6 + length;
  }
  if (off !== payload.length) {
    fail(`ObjectUpdateCompressed has ${payload.length - off} trailing bytes`);
  }
}

function parseTerseObjects(payload, wallNs, state) {
  need(payload, 0, 11, "ImprovedTerseObjectUpdate header");
  const count = payload[10];
  let off = 11;
  for (let index = 0; index < count; index++) {
    need(payload, off, 1, `terse block ${index + 1} length`);
    const length = payload[off];
    need(payload, off + 1, length, `terse block ${index + 1}`);
    const blob = payload.subarray(off + 1, off + 1 + length);
    state.terseObjects++;
    if (blob.length >= 6) {
      const lid = u32(blob, 0);
      const avatarFlag = blob[5] !== 0;
      const posOff = avatarFlag ? 22 : 6;
      const stream = state.identityByLid.get(lid);
      if (stream && blob.length >= posOff + 12) {
        const position = [f32(blob, posOff), f32(blob, posOff + 4), f32(blob, posOff + 8)];
        const velOff = posOff + 12;
        const accelOff = velOff + 6;
        const rotOff = accelOff + 6;
        const angVelOff = rotOff + 8;
        const hasFullData = blob.length >= angVelOff + 6;
        let velocity = [0, 0, 0];
        let acceleration = [0, 0, 0];
        if (hasFullData) {
          velocity = [
            dequantizeU16(u16(blob, velOff), -128, 128),
            dequantizeU16(u16(blob, velOff + 2), -128, 128),
            dequantizeU16(u16(blob, velOff + 4), -128, 128),
          ];
          acceleration = [
            dequantizeU16(u16(blob, accelOff), -64, 64),
            dequantizeU16(u16(blob, accelOff + 2), -64, 64),
            dequantizeU16(u16(blob, accelOff + 4), -64, 64),
          ];
        }
        stream.noteTerse(wallNs, position, velocity, acceleration, hasFullData);
        state.avatarTerseObjects++;
      } else if (avatarFlag && !stream) {
        state.unmappedAvatarFlagTerse++;
      }
    }
    off += 1 + length;
    const textureLength = u16(payload, off);
    need(payload, off + 2, textureLength, `terse block ${index + 1} TextureEntry`);
    off += 2 + textureLength;
  }
  if (off !== payload.length) {
    fail(`ImprovedTerseObjectUpdate has ${payload.length - off} trailing bytes`);
  }
}

function auditCapture(filename) {
  const state = {
    capture: path.resolve(filename),
    captureBytes: fs.statSync(filename).size,
    records: 0,
    udpRecv: 0,
    messages: new Map(),
    identityByLid: new Map(),
    streams: new Map(),
    terseObjects: 0,
    avatarTerseObjects: 0,
    unmappedAvatarFlagTerse: 0,
  };
  const reader = new CaptureReader(filename);
  try {
    const header = reader.read(HEADER_BYTES, "nrpcap header");
    if (!header.subarray(0, 8).equals(MAGIC)) fail("bad nrpcap magic");
    if (u32(header, 8) !== 1) fail(`unsupported nrpcap version ${u32(header, 8)}`);

    while (reader.position < reader.size) {
      const recordOffset = reader.position;
      const tag = reader.read(1, "record tag")[0];
      state.records++;
      if (tag === 0xff) {
        reader.skip(13, "frame marker");
        continue;
      }
      if (tag > 0x04) fail(`unknown record tag 0x${tag.toString(16)} at ${recordOffset}`);
      const envelope = reader.read(14, "record envelope");
      const wallNs = envelope.readBigUInt64LE(4);
      const headerLength = u16(envelope, 12);
      reader.skip(headerLength, "record subheader");
      const payloadLength = u32(reader.read(4, "payload length"), 0);
      if (tag !== 0x00) {
        reader.skip(payloadLength, "non-UDP-receive payload");
        continue;
      }
      state.udpRecv++;
      const packet = reader.read(payloadLength, "UDP receive payload");
      const decoded = decodePacket(packet);
      state.messages.set(decoded.opcode, (state.messages.get(decoded.opcode) || 0) + 1);
      if (decoded.opcode === "High12") parseFullObjects(decoded.payload, state);
      else if (decoded.opcode === "High13") parseCompressedObjects(decoded.payload, state);
      else if (decoded.opcode === "High15") parseTerseObjects(decoded.payload, wallNs, state);
    }
  } finally {
    reader.close();
  }
  return summarize(state);
}

function summarize(state) {
  const streams = [...state.streams.values()];
  const observed = streams.filter((stream) => stream.terseUpdates > 0);
  const moving = observed.filter((stream) => stream.changedUpdates >= 2);
  const pooledGaps = moving.flatMap((stream) => stream.gaps);
  const pooledDeltas = moving.flatMap((stream) => stream.moveDeltas);
  const changedGaps = moving.flatMap((stream) => stream.changedGaps);
  const velocityActiveGaps = moving.flatMap((stream) => stream.velocityActiveGaps);
  const velocityActiveDeltas = moving.flatMap((stream) => stream.velocityActiveDeltas);
  const walkingLikeGaps = moving.flatMap((stream) => stream.walkingLikeGaps);
  const fullData = observed.reduce((sum, stream) => sum + stream.fullDataUpdates, 0);
  const velocityPopulated = observed.reduce((sum, stream) => sum + stream.velocityPopulated, 0);
  const accelerationPopulated = observed.reduce((sum, stream) => sum + stream.accelerationPopulated, 0);
  const fractionalPositions = observed.reduce((sum, stream) => sum + stream.fractionalPositions, 0);
  const terseUpdates = observed.reduce((sum, stream) => sum + stream.terseUpdates, 0);
  const minComponentDelta = Math.min(...moving.map((stream) => stream.minComponentDelta));
  const minUlp = Math.min(...observed.map((stream) => stream.minPositionUlp));
  const maxUlp = Math.max(0, ...observed.map((stream) => stream.maxPositionUlp));
  const minVelocityNorm = Math.min(...observed.map((stream) => stream.minVelocityNorm));
  const minAccelerationNorm = Math.min(...observed.map((stream) => stream.minAccelerationNorm));

  const rows = observed
    .map((stream) => {
      const duration = stream.firstNs !== null && stream.lastNs > stream.firstNs
        ? Number(stream.lastNs - stream.firstNs) * 1e-9 : 0;
      return {
        uuid: stream.uuid,
        lid: stream.lid,
        terse_updates: stream.terseUpdates,
        changed_updates: stream.changedUpdates,
        full_updates: stream.fullUpdates,
        compressed_updates: stream.compressedUpdates,
        duration_s: duration,
        mean_rate_hz: duration > 0 ? (stream.terseUpdates - 1) / duration : null,
        gap_s: distribution(stream.gaps),
        move_delta_m: distribution(stream.moveDeltas),
        min_component_delta_m: finiteOrNull(stream.minComponentDelta),
        fractional_position_share: stream.terseUpdates > 0
          ? stream.fractionalPositions / stream.terseUpdates : null,
        velocity_populated_share: stream.fullDataUpdates > 0
          ? stream.velocityPopulated / stream.fullDataUpdates : null,
        acceleration_populated_share: stream.fullDataUpdates > 0
          ? stream.accelerationPopulated / stream.fullDataUpdates : null,
      };
    })
    .sort((a, b) => b.changed_updates - a.changed_updates || b.terse_updates - a.terse_updates);

  return {
    schema: "opengirl-avmotion-wire-audit-v1",
    capture: state.capture,
    capture_bytes: state.captureBytes,
    records: state.records,
    udp_recv_records: state.udpRecv,
    relevant_message_counts: {
      ObjectUpdate_High12: state.messages.get("High12") || 0,
      ObjectUpdateCompressed_High13: state.messages.get("High13") || 0,
      ImprovedTerseObjectUpdate_High15: state.messages.get("High15") || 0,
    },
    avatar_identities_mapped: streams.length,
    avatar_streams_observed: observed.length,
    moving_avatar_streams: moving.length,
    terse_objects_all_classes: state.terseObjects,
    terse_avatar_objects_mapped: state.avatarTerseObjects,
    terse_avatar_flag_objects_unmapped: state.unmappedAvatarFlagTerse,
    wire_position_encoding: "IEEE-754 little-endian float32 x/y/z (not quantized)",
    observed_position_ulp_m: { min: finiteOrNull(minUlp), max: finiteOrNull(maxUlp) },
    observed_min_nonzero_component_delta_m: finiteOrNull(minComponentDelta),
    fractional_position_share: terseUpdates > 0 ? fractionalPositions / terseUpdates : null,
    moving_avatar_gap_s: distribution(pooledGaps),
    changed_position_gap_s: distribution(changedGaps),
    velocity_active_gap_s: distribution(velocityActiveGaps),
    velocity_active_delta_m: distribution(velocityActiveDeltas),
    walking_like_gap_s: distribution(walkingLikeGaps),
    moving_avatar_move_delta_m: distribution(pooledDeltas),
    moving_avatar_gap_counts: {
      over_1s: pooledGaps.filter((x) => x > 1).length,
      over_4s: pooledGaps.filter((x) => x > 4).length,
      over_10s: pooledGaps.filter((x) => x > 10).length,
    },
    move_delta_counts: {
      over_0_25m: pooledDeltas.filter((x) => x > 0.25).length,
      over_1m: pooledDeltas.filter((x) => x > 1).length,
    },
    full_data_avatar_terse_updates: fullData,
    velocity_populated_threshold_mps: POPULATED_EPSILON,
    velocity_populated_share: fullData > 0 ? velocityPopulated / fullData : null,
    acceleration_populated_threshold_mps2: POPULATED_EPSILON,
    acceleration_populated_share: fullData > 0 ? accelerationPopulated / fullData : null,
    observed_min_velocity_norm_mps: finiteOrNull(minVelocityNorm),
    observed_min_acceleration_norm_mps2: finiteOrNull(minAccelerationNorm),
    avatar_streams: rows,
  };
}

function fmt(value, digits = 4) {
  return value === null || value === undefined ? "n/a" : Number(value).toFixed(digits);
}

function printSummary(result) {
  console.log(`capture=${result.capture}`);
  console.log(`bytes=${result.capture_bytes} records=${result.records} udpRecv=${result.udp_recv_records}`);
  console.log(`messages High12=${result.relevant_message_counts.ObjectUpdate_High12} High13=${result.relevant_message_counts.ObjectUpdateCompressed_High13} High15=${result.relevant_message_counts.ImprovedTerseObjectUpdate_High15}`);
  console.log(`avatars mapped=${result.avatar_identities_mapped} observed=${result.avatar_streams_observed} moving=${result.moving_avatar_streams}`);
  console.log(`terse objects all=${result.terse_objects_all_classes} mappedAvatar=${result.terse_avatar_objects_mapped} unmappedAvatarFlag=${result.terse_avatar_flag_objects_unmapped}`);
  console.log(`position=${result.wire_position_encoding}`);
  console.log(`position precision observedULP=${fmt(result.observed_position_ulp_m.min, 9)}..${fmt(result.observed_position_ulp_m.max, 9)}m minChangedComponent=${fmt(result.observed_min_nonzero_component_delta_m, 9)}m fractionalShare=${fmt(result.fractional_position_share, 5)}`);
  const g = result.moving_avatar_gap_s;
  console.log(`moving gaps n=${g.n} p50=${fmt(g.p50)}s p90=${fmt(g.p90)}s p95=${fmt(g.p95)}s p99=${fmt(g.p99)}s max=${fmt(g.max)}s >1=${result.moving_avatar_gap_counts.over_1s} >4=${result.moving_avatar_gap_counts.over_4s} >10=${result.moving_avatar_gap_counts.over_10s}`);
  const cg = result.changed_position_gap_s;
  console.log(`changed-position gaps n=${cg.n} p50=${fmt(cg.p50)}s p90=${fmt(cg.p90)}s p95=${fmt(cg.p95)}s p99=${fmt(cg.p99)}s max=${fmt(cg.max)}s`);
  const vg = result.velocity_active_gap_s;
  const vd = result.velocity_active_delta_m;
  console.log(`velocity-active gaps n=${vg.n} p50=${fmt(vg.p50)}s p90=${fmt(vg.p90)}s p95=${fmt(vg.p95)}s p99=${fmt(vg.p99)}s max=${fmt(vg.max)}s; deltas p50=${fmt(vd.p50)}m p95=${fmt(vd.p95)}m`);
  const wg = result.walking_like_gap_s;
  console.log(`walking-like (0.01..3m transition) gaps n=${wg.n} p50=${fmt(wg.p50)}s p90=${fmt(wg.p90)}s p95=${fmt(wg.p95)}s p99=${fmt(wg.p99)}s max=${fmt(wg.max)}s`);
  const d = result.moving_avatar_move_delta_m;
  console.log(`moving deltas n=${d.n} p50=${fmt(d.p50)}m p90=${fmt(d.p90)}m p95=${fmt(d.p95)}m p99=${fmt(d.p99)}m max=${fmt(d.max)}m >0.25=${result.move_delta_counts.over_0_25m} >1=${result.move_delta_counts.over_1m}`);
  console.log(`fullData=${result.full_data_avatar_terse_updates} velocityPopulated(>${result.velocity_populated_threshold_mps}m/s)=${fmt(result.velocity_populated_share, 5)} accelerationPopulated(>${result.acceleration_populated_threshold_mps2}m/s^2)=${fmt(result.acceleration_populated_share, 5)}`);
  console.log(`quantization floors observed minVelocityNorm=${fmt(result.observed_min_velocity_norm_mps, 9)}m/s minAccelerationNorm=${fmt(result.observed_min_acceleration_norm_mps2, 9)}m/s^2`);
  console.log("top moving avatar streams:");
  console.log("uuid                                 lid        terse changed rateHz gapP50 gapP95 deltaP50 deltaP95 velPop accPop");
  for (const row of result.avatar_streams.slice(0, 20)) {
    console.log(`${row.uuid} ${String(row.lid).padStart(10)} ${String(row.terse_updates).padStart(5)} ${String(row.changed_updates).padStart(7)} ${fmt(row.mean_rate_hz, 2).padStart(6)} ${fmt(row.gap_s.p50, 2).padStart(6)} ${fmt(row.gap_s.p95, 2).padStart(6)} ${fmt(row.move_delta_m.p50, 3).padStart(8)} ${fmt(row.move_delta_m.p95, 3).padStart(8)} ${fmt(row.velocity_populated_share, 2).padStart(6)} ${fmt(row.acceleration_populated_share, 2).padStart(6)}`);
  }
}

function main(argv) {
  if (argv.length < 1 || argv.includes("--help") || argv.includes("-h")) {
    console.log("Usage: bun tools/nrpcap_avmotion_audit.js CAPTURE.nrpcap [--json result.json]");
    return argv.length < 1 ? 1 : 0;
  }
  const capture = argv[0];
  let jsonPath = null;
  for (let i = 1; i < argv.length; i++) {
    if (argv[i] === "--json" && i + 1 < argv.length) jsonPath = argv[++i];
    else fail(`unknown argument ${argv[i]}`);
  }
  const result = auditCapture(capture);
  printSummary(result);
  if (jsonPath) {
    fs.writeFileSync(jsonPath, JSON.stringify(result, null, 2) + "\n");
    console.log(`json=${path.resolve(jsonPath)}`);
  }
  return 0;
}

try {
  process.exitCode = main(process.argv.slice(2));
} catch (error) {
  console.error(`nrpcap_avmotion_audit: ${error.stack || error.message || error}`);
  process.exitCode = 1;
}
