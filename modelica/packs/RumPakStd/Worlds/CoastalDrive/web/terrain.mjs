export function shoreEast(shore, north) {
  const t = Math.max(0, Math.min(shore.samples.length - 1, (north - shore.start) / shore.step));
  const i = Math.min(shore.samples.length - 2, Math.floor(t));
  return shore.samples[i] + (t - i) * (shore.samples[i + 1] - shore.samples[i]);
}
