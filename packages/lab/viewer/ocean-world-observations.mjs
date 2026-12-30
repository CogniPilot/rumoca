// Keep the worker's observation addresses stable across stand-alone scenes and
// missions with an inner Ocean.World. Aliases keep the original FMI value references.
export function withWorldComponentObservations(index) {
  const prefix = 'world.';
  const names = new Set(index.variables.map(variable => variable.name));
  const aliases = [];
  for (const variable of index.variables) {
    if (!variable.name.startsWith(prefix)) continue;
    const name = variable.name.slice(prefix.length);
    if (!names.has(name)) aliases.push({...variable, name});
  }
  return aliases.length ? {...index, variables: [...index.variables, ...aliases]} : index;
}
