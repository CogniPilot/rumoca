// Generated from Rumoca.GUI.Launcher by Rumoca.
export const launcher = Object.freeze({
  title: {
    row: 1,
    id: "title",
    label: "Rumoca Sim",
    role: "title",
    key: "",
    activeLabel: "",
    href: "",
    choiceSource: "",
  },
  mode: {
    row: 2,
    id: "mode",
    label: "Mode",
    role: "label",
    key: "",
    activeLabel: "",
    href: "",
    choiceSource: "",
  },
  solo: {
    row: 3,
    id: "solo",
    label: "Solo",
    role: "choice",
    key: "",
    activeLabel: "",
    href: "",
    choiceSource: "",
  },
  multiplayer: {
    row: 3,
    id: "multiplayer",
    label: "Multiplayer",
    role: "choice",
    key: "",
    activeLabel: "",
    href: "",
    choiceSource: "",
  },
  world: {
    row: 4,
    id: "world",
    label: "World",
    role: "selector",
    key: "",
    activeLabel: "",
    href: "",
    choiceSource: "worlds",
  },
  entity: {
    row: 4,
    id: "entity",
    label: "Entity",
    role: "selector",
    key: "",
    activeLabel: "",
    href: "",
    choiceSource: "entities",
  },
  spawn: {
    row: 5,
    id: "spawn",
    label: "Spawn point",
    role: "selector",
    key: "",
    activeLabel: "",
    href: "",
    choiceSource: "spawns",
  },
  renderer: {
    row: 5,
    id: "renderer",
    label: "Renderer",
    role: "selector",
    key: "",
    activeLabel: "",
    href: "",
    choiceSource: "renderers",
  },
  options: {
    row: 6,
    id: "options",
    label: "Advanced",
    role: "disclosure",
    key: "",
    activeLabel: "Close advanced",
    href: "",
    choiceSource: "",
  },
  rooms: {
    row: 7,
    id: "rooms",
    label: "Server list",
    role: "directory",
    key: "",
    activeLabel: "",
    href: "",
    choiceSource: "",
  },
  start: {
    row: 8,
    id: "start",
    label: "Start simulation",
    role: "primary",
    key: "Enter",
    activeLabel: "Create character",
    href: "",
    choiceSource: "",
  },
  training: {
    row: 9,
    id: "training",
    label: "Training",
    role: "link",
    key: "",
    activeLabel: "",
    href: "ocean.html?menu=1\u0026training=choose",
    choiceSource: "",
  },
});

export const renderers = Object.freeze({
  three: "Three.js",
  modelica: "Modelica (raster)",
  ray: "Modelica (ray tracing)",
  bevy: "Bevy",
});

export function renderLauncher(host) {
  host.title(launcher.title);
  host.label(launcher.mode);
  host.choice(launcher.solo);
  host.choice(launcher.multiplayer);
  host.selector(launcher.world);
  host.selector(launcher.entity);
  host.selector(launcher.spawn);
  host.selector(launcher.renderer);
  host.disclosure(launcher.options);
  host.directory(launcher.rooms);
  host.primary(launcher.start);
  host.link(launcher.training);
}
