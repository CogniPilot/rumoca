import { execFileSync } from "node:child_process";
import { copyFile, mkdir, mkdtemp, readFile, rm, writeFile } from "node:fs/promises";
import { tmpdir } from "node:os";
import { dirname, join, resolve } from "node:path";
import { fileURLToPath } from "node:url";
import { parseArgs } from "node:util";

const here = dirname(fileURLToPath(import.meta.url));
const root = resolve(here, "../../../..");
const { positionals: [destination, wasmDirectory, pythonWheel], values } = parseArgs({
    allowPositionals: true,
    options: { python: { type: "string", default: "python3" }, msl: { type: "string" } },
});
const python = values.python;
if (!destination || !/^release-full-web(?:-rayon)?$/.test(wasmDirectory ?? "") || !pythonWheel) {
    throw new Error("Usage: node packages/playground/labs/f16/build.mjs DESTINATION WASM_DIRECTORY PYODIDE_WHEEL [--python EXECUTABLE] [--msl DIRECTORY]");
}
const output = resolve(destination);
await checkGuideCells();

const msl = resolve(values.msl ?? join(
    root, "target/msl/ModelicaStandardLibrary-4.1.0/Modelica 4.1.0",
));
const f16 = join(root, "modelica/packs/RumPakStd/Entities/F16");
const source = await readFile(join(f16, "package.mo"), "utf8");
const constants = source.match(/\/\/ ANCHOR: physicalConstants\s*([\s\S]+?)\s*\/\/ ANCHOR_END: physicalConstants/)?.[1];
if (!constants) {
    throw new Error("F-16 physical constants are missing");
}
async function definition(folder, name) {
    const text = await readFile(join(folder, name + ".mo"), "utf8");
    return text.replace(/^within[^\n]*\n/, "");
}
const classes = await Promise.all([
    "Tables", "Dynamics", "PartialFlightPlant", "PartialPlant", "F16Euler",
    "SI", "Trim", "StabilityAugmentation",
].map(name => definition(f16, name)));
const so3 = join(root, "modelica/Rumoca/LieGroups/SO3");
const [toQuaternion, rotate, toMatrix] = await Promise.all([
    definition(join(so3, "EulerB321"), "to_Quat"),
    definition(join(so3, "Quat"), "rotate"),
    definition(join(so3, "Quat"), "to_DCM"),
]);
const navigation = [
    "package Rumoca", "package LieGroups", "package SO3",
    "package EulerB321", toQuaternion, "end EulerB321;",
    "package Quat", rotate, toMatrix, "end Quat;",
    "end SO3;", "end LieGroups;", "end Rumoca;",
].join("\n");
const trim = await readFile(join(here, "Condition.mo"), "utf8");
const assets = join(output, "public");
await mkdir(assets, { recursive: true });
await copyFile(join(here, "modelica-completion.mjs"), join(assets, "modelica-completion.mjs"));
await writeFile(join(assets, "runtime.json"), JSON.stringify({
    module: "../../../pkg/" + wasmDirectory + "/rumoca_bind_wasm.js",
}));
const files = await mkdtemp(join(tmpdir(), "rumoca-f16-workspace-"));
try {
    const libraries = join(files, "libraries");
    await mkdir(libraries);
    await writeFile(join(files, "F16Lab.mo"), [
        "package F16Lab", constants, navigation, ...classes, trim, "end F16Lab;\n",
    ].join("\n"));
    await copyFile(join(here, "Bode.mo"), join(libraries, "F16Frequency.mo"));
    await stageMslSolve(libraries);
    execFileSync(python, [
        join(here, "package-library-sources.py"), join(assets, "library-sources"),
        join(root, "modelica/Rumoca"), msl,
    ], { stdio: "inherit" });
    execFileSync(process.execPath, [
        join(here, "build-lite.mjs"), join(output, "jupyterlite"), files, resolve(pythonWheel),
        "--python", python,
    ], { stdio: "inherit" });
} finally {
    await rm(files, { recursive: true, force: true });
}
const notebook = "lab/index.html?path=F16-flight-control.ipynb";
await Promise.all([
    writeLabLink(output, "jupyterlite/" + notebook),
    writeLabLink(join(output, "jupyterlite/notebooks"), "../" + notebook),
    writeLabLink(join(output, "jupyterlite/tree"), "../lab/"),
]);

async function checkGuideCells() {
    const guide = join(root, "docs/user-guide/src/simulation/f16-control-design.md");
    const page = await readFile(guide, "utf8");
    for (const [, language, input] of page.matchAll(/^\x60{3}(python|sh|julia)\n([\s\S]*?)^\x60{3}/gm)) {
        if (language === "sh") execFileSync("bash", ["-n"], { input });
        if (language === "python") {
            execFileSync(python, ["-c",
                "import ast, sys; compile(sys.stdin.read(), sys.argv[1], 'exec', ast.PyCF_ALLOW_TOP_LEVEL_AWAIT)",
                guide], { input });
        }
        if (language === "julia") {
            for (const field of ["A", "B", "states", "inputs"]) {
                if (!input.includes("lin." + field)) throw new Error("Missing linearization field " + field);
            }
        }
    }
}

async function writeLabLink(folder, url) {
    await mkdir(folder, { recursive: true });
    await writeFile(join(folder, "index.html"), [
        "<!doctype html>",
        '<html lang="en"><meta charset="utf-8"><title>F-16 pitch control lab</title>',
        `<meta http-equiv="refresh" content="0; url=${url}">`,
        `<a href="${url}">Open JupyterLab</a></html>`,
    ].join("\n"));
}

function mslFunction(source, name) {
    const declaration = new RegExp(
        `^ *(?:pure )?(?:partial )?function ${name}(?=\\s)[\\s\\S]*?^ *end ${name};`,
        "m",
    );
    const body = source.match(declaration)?.[0];
    if (!body) throw new Error("Missing MSL 4.1.0 function " + name);
    return body;
}

async function stageMslSolve(libraries) {
    const [math, icons] = await Promise.all([
        readFile(join(msl, "Math/package.mo"), "utf8"),
        readFile(join(msl, "Icons.mo"), "utf8"),
        copyFile(join(msl, "Resources/Licenses/LICENSE_ModelicaStandardLibrary.txt"),
            join(libraries, "LICENSE-ModelicaStandardLibrary.txt")),
    ]);
    const library = [
        "// From Modelica Standard Library 4.1.0. See LICENSE-ModelicaStandardLibrary.txt.",
        'package Modelica "MSL 4.1.0 definitions used by the notebook"',
        "package Icons", mslFunction(icons, "Function"), "end Icons;",
        "package Math", "package Matrices", mslFunction(math, "solve"),
        "package LAPACK", mslFunction(math, "dgesv_vec"), "end LAPACK;",
        "end Matrices;", "end Math;", "end Modelica;",
    ];
    await writeFile(join(libraries, "Modelica.mo"), library.join("\n"));
}
