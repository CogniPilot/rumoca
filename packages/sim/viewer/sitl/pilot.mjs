// The page's commands to the plant Worker's Betaflight pilot, in a shared Int32Array (the plant's clock never
// yields to messages). command: 0 disarmed, 1 flying at heightCm; roll, pitch and yaw are stick offsets in µs.
export const pilotSlots = {command: 0, heightCm: 1, roll: 2, pitch: 3, yaw: 4, length: 5};
