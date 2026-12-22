const clamp = value => Math.max(0, Math.min(1, value));
const smooth = value => value * value * (3 - 2 * value);

export function shoreEast(easternCoast, north) {
  return easternCoast.coastBase + easternCoast.coastAmplitude * Math.sin(north / easternCoast.coastWavelength);
}

// Coordinates are east and north. Constants are read from Coastal.Layout.mo at staging time.
export function terrainHeight(layout, east, north) {
  if (Math.abs(east) <= layout.avenueHalfSpan && Math.abs(north) <= layout.sideStreetHalfSpan) {
    return Math.abs(east) >= layout.curbOffset && Math.abs(north) >= layout.curbOffset ? layout.sidewalkRise : 0;
  }
  const shore = shoreEast(layout, north);
  const inland = clamp((shore - east - layout.beachWidth) / 132);
  const rise = clamp((north - layout.hillStart) / layout.hillRamp);
  const roll = 0.62 + 0.38 * Math.sin((north - 100) / 240);
  return layout.hillHeight * roll * smooth(rise) * smooth(inland)
    + Math.max(-4, Math.min(0, (shore - east) * layout.beachSlope));
}
