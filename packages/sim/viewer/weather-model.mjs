export async function loadWeatherModel(signal) {
  const response = await fetch(new URL('./assets/modelica-render/weather.wasm', import.meta.url), {signal});
  if (!response.ok) throw new Error('The Modelica weather runtime is unavailable.');
  const {instance: {exports: model}} = await WebAssembly.instantiate(await response.arrayBuffer());
  const inputs = new Float64Array(model.memory.buffer, model.weather_inputs(), 10);
  const outputs = new Float64Array(model.memory.buffer, model.weather_outputs(), 9);
  return (sample, utc, origin) => {
    const {east, north, rain, snow, low, middle, high} = sample;
    inputs.set([east, north, rain, snow, low, middle, high, utc, origin?.latitude ?? 0, origin?.longitude ?? 0]);
    if (model.weather_evaluate() !== 0) throw new Error('Modelica weather evaluation failed.');
    const [speed, bearing, snowMix, precipitationGain, cloudCover, storm, sunEast, sunNorth, sunUp] = outputs;
    return {speed, bearing, snowMix, precipitationGain, cloudCover, storm: storm !== 0, sun: [sunEast, sunNorth, sunUp]};
  };
}
