import {hardwareText, renderers, SessionBuild} from './gui-launcher.mjs';

export function sessionBuild(params) {
  const optimize = params.get('build') === 'optimize';
  const targetSlot = hardwareText.targets.indexOf(Number(params.get('target')));
  return {optimize, ...SessionBuild({
    optimized:+optimize, hasEntity:+params.has('entity'), targetSlot,
    requestedHz:hardwareText.targets[targetSlot] ?? 0, defaultHz:hardwareText.targetHz,
  })};
}

export function defaultRenderer() {
  const body = globalThis.document?.body;
  return body?.hasAttribute?.('data-catalog') || body?.hasAttribute?.('data-core-only') ? 'modelica' : 'three';
}

export function rendererChoice(address, fallback = defaultRenderer()) {
  const renderer = address.searchParams.get('renderer');
  const method = address.searchParams.get('method');
  if (renderer === 'modelica' && (method === 'ray' || method === 'raytrace')) return 'ray';
  if (renderer === 'raster') return 'modelica';
  if (renderer === 'raytrace') return 'ray';
  return Object.hasOwn(renderers, renderer) ? renderer : fallback;
}

export function setRenderer(address, choice) {
  if (!Object.hasOwn(renderers, choice)) throw new Error('Unknown renderer ' + choice);
  const modelica = choice === 'modelica' || choice === 'ray';
  address.searchParams.set('renderer', modelica ? 'modelica' : choice);
  if (modelica) address.searchParams.set('method', choice === 'ray' ? 'ray' : 'raster');
  else address.searchParams.delete('method');
}

export function carryRenderer(from, to) {
  const choice = rendererChoice(from, null);
  if (choice) setRenderer(to, choice);
  return to;
}

export function rendererMenu(select, address, fallback) {
  select.replaceChildren(...Object.entries(renderers).map(([id, name]) => new Option(name, id)));
  select.value = rendererChoice(address, fallback);
  return select;
}
