
// Generated from Rumoca.Rendering.LevelOfDetail. Rebuild with build-render-lod.mjs.
const {min, max, floor} = Math;
export function nearWeight(pixels, center, band) {
  const p = [pixels, center, band, 0, 0], y = [];
  y[0] = min(1.0, max(0.0, ((0.5) + (((((p[0]) - (p[1]))) / (max(1.0, p[2])))))));
  y[1] = ((((floor(p[3])) * (0.06711056))) + (((floor(p[4])) * (0.00583715))));
  y[3] = ((((y[0]) * (y[0]))) * (((3.0) - (((2.0) * (y[0]))))));
  y[2] = ((52.9829189) * (((y[1]) - (floor(y[1])))));
  y[4] = ((y[2]) - (floor(y[2])));
  return y[3];
}
export const pixelThreshold = `
float lodThreshold(vec2 pixel) {
  float p[5] = float[5](0.,0.,1.,pixel.x,pixel.y);
  float y[5];
  y[0] = min(1.0, max(0.0, ((0.5) + (((((p[0]) - (p[1]))) / (max(1.0, p[2])))))));
  y[1] = ((((floor(p[3])) * (0.06711056))) + (((floor(p[4])) * (0.00583715))));
  y[3] = ((((y[0]) * (y[0]))) * (((3.0) - (((2.0) * (y[0]))))));
  y[2] = ((52.9829189) * (((y[1]) - (floor(y[1])))));
  y[4] = ((y[2]) - (floor(y[2])));
  return y[4];
}`;
