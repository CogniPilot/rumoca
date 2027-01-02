import assert from "node:assert/strict";
import test from "node:test";

import {
  workspaceModelicaSourceMap,
  workspaceModelicaSourcesJson,
  workspaceSourceRootSourceMap,
  workspaceSourceRootSourcesJson,
  workspaceSourcesForPlan,
} from "../viz/visualization_shared.js";

const entries = [
  {
    path: "examples/models/Ball.mo",
    content: "model Ball\nend Ball;\n",
  },
  {
    path: "examples/simulation/Scenario.mo",
    content: "model Scenario\nend Scenario;\n",
  },
  {
    path: "target/cmm/CMM-a642c381/RigidBody/package.mo",
    content: "package RigidBody\nend RigidBody;\n",
  },
  {
    path: "target/cmm/CMM-a642c381/LieGroups/package.mo",
    content: "package LieGroups\nend LieGroups;\n",
  },
  {
    path: "archives/Modelica/package.mo",
    sourceKind: "packageArchive",
    content: "package Modelica\nend Modelica;\n",
  },
  {
    path: "README.md",
    content: "# README\n",
  },
];

test("workspace Modelica source map excludes primary source, source roots, and package archives", () => {
  const sources = workspaceModelicaSourceMap(entries, {
    excludePath: "examples/models/Ball.mo",
    excludeSourceRootPaths: ["target/cmm/CMM-a642c381"],
  });

  assert.deepEqual(Object.keys(sources), ["examples/simulation/Scenario.mo"]);
  assert.equal(sources["examples/simulation/Scenario.mo"], "model Scenario\nend Scenario;\n");
});

test("workspace Modelica source JSON mirrors the source map helper", () => {
  const sources = JSON.parse(workspaceModelicaSourcesJson(entries, {
    excludePath: "examples/models/Ball.mo",
    excludeSourceRootPaths: ["target/cmm/CMM-a642c381"],
  }));

  assert.deepEqual(Object.keys(sources), ["examples/simulation/Scenario.mo"]);
});

test("workspace source-root map includes only requested root Modelica files", () => {
  const sources = workspaceSourceRootSourceMap(entries, ["target/cmm/CMM-a642c381/RigidBody"]);

  assert.deepEqual(Object.keys(sources), [
    "target/cmm/CMM-a642c381/RigidBody/package.mo",
  ]);
});

test("workspace source-root JSON normalizes relative root paths", () => {
  const sources = JSON.parse(workspaceSourceRootSourcesJson(
    entries,
    ["target/cmm/CMM-a642c381/../CMM-a642c381/LieGroups"],
  ));

  assert.deepEqual(Object.keys(sources), [
    "target/cmm/CMM-a642c381/LieGroups/package.mo",
  ]);
});

test("selected empty roots do not promote excluded libraries into ordinary workspace sources", () => {
  const files = [
    {path:"project/Main.mo",content:"model Main end Main;"},
    {path:"project/Helper.mo",content:"model Helper end Helper;"},
    {path:"vendor/A/Lib.mo",content:"package Lib constant Real a=1; end Lib;"},
    {path:"vendor/B/Lib.mo",content:"package Lib constant Real b=2; end Lib;"},
  ];
  const catalog = ["vendor/A", "vendor/B"];
  const empty = workspaceSourcesForPlan(files, "project/Main.mo", {
    effectiveSourceRootPaths: [], declaredSourceRootPaths: catalog,
  });
  assert.deepEqual(Object.keys(JSON.parse(empty.workspaceSources)), ["project/Helper.mo"]);
  assert.deepEqual(JSON.parse(empty.sourceRoots), {});
  const selected = workspaceSourcesForPlan(files, "project/Main.mo", {
    effectiveSourceRootPaths: ["vendor/B"], declaredSourceRootPaths: catalog,
  });
  assert.deepEqual(Object.keys(JSON.parse(selected.workspaceSources)), ["project/Helper.mo"]);
  assert.deepEqual(Object.keys(JSON.parse(selected.sourceRoots)), ["vendor/B/Lib.mo"]);
  const external = workspaceSourcesForPlan(files, "project/Main.mo", {
    effectiveSourceRootPaths: [], declaredSourceRootPaths: ["../project", "/project", "C:/project"],
  });
  assert.deepEqual(Object.keys(JSON.parse(external.workspaceSources)), [
    "project/Helper.mo", "vendor/A/Lib.mo", "vendor/B/Lib.mo",
  ]);
});

test("an explicit workspace root dot includes every local model except focus", () => {
  const files = [{path:"M.mo",content:"M"}, {path:"Other.mo",content:"Other"}];
  const plan = workspaceSourcesForPlan(files, "M.mo", {
    effectiveSourceRootPaths: ["."], declaredSourceRootPaths: ["."],
  });
  assert.deepEqual(JSON.parse(plan.workspaceSources), {});
  assert.deepEqual(JSON.parse(plan.sourceRoots), {"Other.mo":"Other"});
});

test("a loaded package archive remains an external root for a standalone editor", () => {
  const archive = "libraries/msl-slice/Modelica";
  const files = [
    { path: "Main.mo", content: "model Main end Main;" },
    { path: "Helper.mo", content: "model Helper end Helper;" },
    { path: archive + "/package.mo", sourceKind: "packageArchive", content: "package Modelica end Modelica;" },
    { path: archive + "/Electrical/package.mo", sourceKind: "packageArchive", content: "within Modelica; package Electrical end Electrical;" },
    { path: archive + "/README.md", sourceKind: "packageArchive", content: "notes" },
  ];
  const plan = { effectiveSourceRootPaths: [], declaredSourceRootPaths: [] };
  const active = workspaceSourcesForPlan(files, "Main.mo", plan);
  assert.deepEqual(Object.keys(JSON.parse(active.sourceRoots)), [files[2].path, files[3].path]);
  assert.deepEqual(JSON.parse(active.workspaceSources), { "Helper.mo": files[1].content });
  const focused = workspaceSourcesForPlan(files, files[2].path, plan);
  assert.deepEqual(Object.keys(JSON.parse(focused.sourceRoots)), [files[3].path]);
  const alias = workspaceSourcesForPlan(files, archive + "/Electrical/../package.mo", plan);
  assert.deepEqual(alias, focused);
  const unloaded = workspaceSourcesForPlan(files.slice(0, 2), "Main.mo", plan);
  assert.equal(unloaded.sourceRoots, "{}");
  assert.deepEqual(workspaceSourceRootSourceMap(files, []), {});
});

test("workspace scope owns declared archive paths without hiding independent imports", () => {
  const files = ["A", "B", "Extra"].map(name => ({
    path: `libraries/${name}/package.mo`, sourceKind: "packageArchive", content: name,
  }));
  const declaredSourceRootPaths = ["libraries/A", "./libraries/B"];
  const select = effectiveSourceRootPaths => workspaceSourcesForPlan(files, "Main.mo", {
    declaredSourceRootPaths, effectiveSourceRootPaths,
  });
  assert.deepEqual(JSON.parse(select([]).sourceRoots), { [files[2].path]: "Extra" });
  assert.deepEqual(JSON.parse(select(["libraries/B"]).sourceRoots), {
    [files[1].path]: "B", [files[2].path]: "Extra",
  });
  const excluded = workspaceSourcesForPlan(files, "Main.mo", {
    declaredSourceRootPaths: ["libraries"], effectiveSourceRootPaths: [],
  });
  assert.deepEqual(excluded, { sourceRoots: "{}", workspaceSources: "{}" });
});
