// Compose the Modelica value function beside the viewport's other generated kernels.
export async function loadWaterOptics(signal) {
  const url = new URL('./assets/modelica-render/water-optics.wgsl', import.meta.url);
  const response = await fetch(url, {signal});
  if (!response.ok) throw new Error('The Modelica water optics shader is unavailable.');
  const source = (await response.text()).replace(/\brumoca_/g, 'water_optics_');
  return source + `
fn water_optics(speed: f32, slope: f32, cosine: f32) -> vec2<f32> {
    var inputs: array<f32, water_optics_p_count>;
    inputs[water_optics_p_speed] = speed;
    inputs[water_optics_p_slope] = slope;
    inputs[water_optics_p_cosine] = cosine;
    let weights = water_optics_evaluate(inputs, 0.0);
    return vec2<f32>(weights[water_optics_y_fresnel], weights[water_optics_y_sceneWeight]);
}
`;
}
