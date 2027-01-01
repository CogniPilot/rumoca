import test from "node:test";
import assert from "node:assert/strict";

import { createWorkspaceFilesystem } from "../src/modules/workspace_fs.js";

const OWN = "package Mine\nend Mine;\n";
const library = (name) => ({ "package.mo": `package ${name}\nend ${name};\n` });

function workspaceWithOwnPackage() {
  const workspaceFs = createWorkspaceFilesystem();
  workspaceFs.setFile("package.mo", OWN);
  return workspaceFs;
}

test("the user's file stays when a library has one of the same name", () => {
  const workspaceFs = workspaceWithOwnPackage();
  workspaceFs.replacePackageArchive("pump", "Pump.zip", library("Pump"));
  assert.equal(workspaceFs.getFileContent("package.mo"), OWN);
  assert.deepEqual(workspaceFs.getPackageArchiveFiles("pump"), {
    "libraries/Pump/package.mo": "package Pump\nend Pump;\n",
  });
  workspaceFs.removePackageArchive("pump");
  assert.equal(workspaceFs.getFileContent("package.mo"), OWN);
  assert.equal(workspaceFs.getFileContent("libraries/Pump/package.mo"), null);
});

test("libraries with the same file names stay apart", () => {
  const workspaceFs = workspaceWithOwnPackage();
  workspaceFs.replacePackageArchive("a", "Pump.zip", library("PumpA"));
  workspaceFs.replacePackageArchive("b", "Pump.zip", library("PumpB"));
  assert.deepEqual(workspaceFs.getPackageArchiveFiles("a"), {
    "libraries/Pump/package.mo": "package PumpA\nend PumpA;\n",
  });
  assert.deepEqual(workspaceFs.getPackageArchiveFiles("b"), {
    "libraries/Pump (2)/package.mo": "package PumpB\nend PumpB;\n",
  });
});

test("a library loaded again keeps its folder", () => {
  const workspaceFs = workspaceWithOwnPackage();
  workspaceFs.replacePackageArchive("pump", "Pump.zip", library("Pump"));
  workspaceFs.replacePackageArchive("pump", "Pump.zip", library("Pump"));
  assert.deepEqual(Object.keys(workspaceFs.getPackageArchiveFiles("pump")), ["libraries/Pump/package.mo"]);
});

test("a file the user saved in a library folder is not the library's", () => {
  const workspaceFs = workspaceWithOwnPackage();
  workspaceFs.setFile("libraries/Pump/package.mo", OWN);
  workspaceFs.replacePackageArchive("pump", "Pump.zip", library("Pump"));
  workspaceFs.setFile("libraries/Pump (2)/package.mo", OWN);
  workspaceFs.removePackageArchive("pump");
  assert.equal(workspaceFs.getFileContent("libraries/Pump/package.mo"), OWN);
  assert.equal(workspaceFs.getFileContent("libraries/Pump (2)/package.mo"), OWN);
});

test("a saved workspace gives back its libraries and the user's files", () => {
  const workspaceFs = workspaceWithOwnPackage();
  workspaceFs.replacePackageArchive("pump", "Pump.zip", library("Pump"));
  const restored = createWorkspaceFilesystem();
  restored.loadArchiveEntries(workspaceFs.snapshotArchiveEntries());
  assert.equal(restored.getFileContent("package.mo"), OWN);
  assert.deepEqual(restored.getPackageArchiveFiles("pump"), workspaceFs.getPackageArchiveFiles("pump"));
});
