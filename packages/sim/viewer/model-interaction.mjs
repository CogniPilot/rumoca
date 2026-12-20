const keyboardIntents = Object.freeze({
  KeyW: 'forward', ArrowUp: 'forward',
  KeyS: 'backward', ArrowDown: 'backward',
  KeyA: 'turnLeft', ArrowLeft: 'turnLeft',
  KeyD: 'turnRight', ArrowRight: 'turnRight',
});
const name = value => typeof value === 'string' && value.length > 0;
const id = value => name(value) && /^[a-z][a-z0-9-]*$/.test(value);
const finiteVector = (value, size) => Array.isArray(value) && value.length === size && value.every(Number.isFinite);
const validIntent = value => name(value) && /^[a-z][a-zA-Z0-9]*$/.test(value);

export function validateInteraction(interaction, bodyCount) {
  const {views,commands} = interaction ?? {};
  if (!Array.isArray(views) || !Array.isArray(commands) ||
      new Set(views.map(view => view?.id)).size !== views.length ||
      new Set(commands.map(command => command?.id)).size !== commands.length ||
      new Set(commands.map(command => command?.intent)).size !== commands.length) {
    throw new Error('Invalid entity interaction table');
  }
  for (const view of views) {
    if (!id(view?.id) || !name(view.label) || !['orbit','mounted'].includes(view.kind) ||
        !Number.isInteger(view.body) || view.body < 1 || view.body > bodyCount ||
        !finiteVector(view.position,3) ||
        (view.kind === 'mounted' && (!finiteVector(view.quaternion,4) ||
          Math.abs(Math.hypot(...view.quaternion)-1) > 1e-5 ||
          !Number.isFinite(view.fieldOfView) || !(view.fieldOfView > 0 && view.fieldOfView < 180)))) {
      throw new Error('Invalid entity camera view');
    }
  }
  for (const command of commands) {
    if (!id(command?.id) || !name(command.label) || !validIntent(command.intent)) {
      throw new Error('Invalid entity command');
    }
  }
}

export function commandForKey(commands, code, bindings = keyboardIntents) {
  return commands.find(command => command.intent === bindings[code]);
}
