export const trafficAspects = ['Red', 'Amber', 'Green'];

export function setStreetlights(root, enabled) {
  root.traverse(node => {
    if (node.isSpotLight && node.name.startsWith('StreetlightBeam')) node.visible = enabled;
    if (node.isMesh && node.material.name === 'Frosted streetlight diffuser') {
      node.material.emissiveIntensity = enabled ? 1 : 0;
    }
  });
}

export function bindTrafficLights(root, signals) {
  const lenses = [];
  root.traverse(node => {
    if (!node.isMesh) return;
    const signal = signals.find(row => node.name.startsWith(row.meshPrefix));
    if (!signal) return;
    const aspect = trafficAspects.findIndex(value => node.name.startsWith(signal.meshPrefix + value + '_'));
    if (aspect < 0) return;
    const material = node.material.clone();
    material.emissive = material.color.clone();
    node.material = material;
    lenses.push({material, output: signal.output, aspect: aspect + 1});
  });
  return value => {
    for (const {material, output, aspect} of lenses) {
      material.emissiveIntensity = value(output) === aspect ? 3 : .02;
    }
  };
}
