import {addSpawnedModel} from './model-spawn.mjs';

export function mountActorSpawn(parent, {scene, signal, placement, redraw}) {
  const button = Object.assign(document.createElement('button'), {type: 'button', textContent: 'Spawn actor…'});
  const status = document.createElement('output');
  status.setAttribute('role', 'status');
  parent.append(button, status);
  const actors = [];
  const studioUrl = new URL('./actor-studio/world-actor.mjs', import.meta.url);
  let editor;
  signal.addEventListener('abort', () => {
    button.remove();
    status.remove();
    for (const actor of actors) actor.removeFromParent();
  }, {once: true});
  button.addEventListener('click', async () => {
    status.textContent = '';
    button.disabled = true;
    try {
      editor ??= await import(studioUrl.href).then(({mountWorldActorStudio}) =>
        mountWorldActorStudio(async actor => {
          await placement(actor, actors);
          signal.throwIfAborted();
          addSpawnedModel(scene, actor);
          actors.push(actor);
          status.textContent = 'Actor ' + actors.length + ' spawned.';
          redraw?.();
        }, signal));
      editor();
    } catch (error) {
      if (!signal.aborted) status.textContent = 'Character Studio could not open. ' + error.message;
    } finally {
      button.disabled = false;
    }
  }, {signal});
}
