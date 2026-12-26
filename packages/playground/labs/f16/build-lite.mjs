import { execFileSync } from "node:child_process";
import { createHash } from "node:crypto";
import { copyFile, cp, mkdir, mkdtemp, readFile, rm, writeFile } from "node:fs/promises";
import { tmpdir } from "node:os";
import { basename, dirname, join, resolve } from "node:path";
import { fileURLToPath } from "node:url";
import { parseArgs } from "node:util";

const here = dirname(fileURLToPath(import.meta.url));
const { positionals: [destination, workspace, wheel], values: { python } } = parseArgs({
    allowPositionals: true,
    options: { python: { type: "string", default: "python3" } },
});
if (!destination || !workspace || !/rumoca-.+-pyemscripten_2026_0_wasm32\.whl$/.test(wheel ?? "")) {
    throw new Error("The F-16 notebook needs a workspace and a Rumoca Pyodide 3.14 wheel");
}
const output = resolve(destination);
const pyodideDistribution = new URL("https://cdn.jsdelivr.net/pyodide/v314.0.8/full/");
const controlVersion = "0.10.2";
const input = resolve(here, "../../../../docs/user-guide/src/simulation/f16-control-lab.ipynb");
const notebook = JSON.parse(await readFile(input, "utf8"));
const bootstrap = [
    "import rumoca",
    "import numpy as np",
    "",
    'session = rumoca.Session(roots=["F16Lab.mo"])',
].join("\n");
const trim = [
    'condition = {"airspeed": 153.0096, "altitude": 0, "pitchRate": 0, "centreOfGravity": 0.35}',
    'trim_model = session.load("F16Lab.mo", model="F16Lab.Condition")',
    'trim = trim_model.with_params(**condition).simulate(t=0.1, dt=0.05)',
].join("\n");
const linearize = [
    "import control as ct",
    "import matplotlib.pyplot as plt",
    "",
    'aircraft_at_trim = aircraft.with_params(**{"airframe.centreOfGravity": condition["centreOfGravity"]})',
    'linear = aircraft_at_trim.linearize(at=operating_point)',
].join("\n");
function replacePart(cell, before, after) {
    const source = cell.source.join("");
    if (!source.includes(before)) throw new Error("F-16 notebook cell changed: " + cell.id);
    cell.source = [source.replace(before, after)];
}
const cells = new Map(notebook.cells.map((cell) => [cell.id, cell]));
cells.get("f16-lab-1").source = [
    "# F-16 pitch control lab\n",
    "Run the cells in order to trim and linearize the Modelica airframe in this browser. ",
    "Then compare root-locus, Bode, Nyquist, and Gang-of-Four plots. The Python environment and compiler are fetched on first use.\n",
];
cells.get("f16-lab-2").source = [bootstrap];
const newCodeCell = (id, source) => ({
    cell_type: "code", id, execution_count: null, outputs: [], metadata: {}, source,
});
const flightMimeType = "application/vnd.rumoca.flight-simulator+json";
const flightPreview = newCodeCell("f16-notebook-fly", [
    "from IPython.display import display\n",
    `display({"${flightMimeType}": {"start": "runway"}}, raw=True)\n`,
]);
flightPreview.outputs = [{
    output_type: "display_data",
    data: {
        [flightMimeType]: {start: "runway"},
        "text/plain": "Open this notebook in the Rumoca JupyterLite lab to fly the F-16.",
    },
    metadata: {},
}];
notebook.cells.splice(2, 0, {
    cell_type: "markdown", id: "f16-notebook-library-intro", metadata: {},
    source: [
        "## Write Modelica in the notebook\n",
        "Run the Modelica cell to expose package `FlightDesign` as the Python namespace `flight`. ",
        "Type `flight.` and press Tab in a Python cell to see its public members. ",
        "The function accepts a NumPy array, and the model class is a constructor.\n",
    ],
},
newCodeCell("f16-notebook-modelica", [
    "%%modelica library --name flight --roots F16Lab.mo\n",
    'package FlightDesign "Flight-control examples"\n',
    '  function scalePitch "Scale a vector of pitch commands"\n',
    "    input Real commands[:];\n",
    "    input Real gain = 2;\n",
    "    output Real scaled[size(commands, 1)];\n",
    "  algorithm\n",
    "    scaled := gain*commands;\n",
    "  end scalePitch;\n",
    "  model F16\n",
    "    extends F16Lab.SI;\n",
    "  end F16;\n",
    "end FlightDesign;\n",
]),
newCodeCell("f16-notebook-call", [
    "from inspect import signature\n",
    "print(signature(flight.scalePitch))\n",
    "commands = np.array([0.5, 1.0, -0.25])\n",
    "scaled_commands = flight.scalePitch(commands)\n",
    "np.testing.assert_allclose(scaled_commands, [1, 2, -0.5])\n",
    'print("Modelica returned", scaled_commands)\n',
    "aircraft = flight.F16()\n",
    "aircraft\n",
]));
replacePart(cells.get("f16-lab-4"),
    'trim = rumoca.Session(roots=source_roots).load(pack, model=f"{package}.Trim").simulate(t=0.1)', trim);
replacePart(cells.get("f16-lab-4"), 'trim[name][-1] for name in state_names',
    'trim["operatingState" + name[5:]][-1] for name in state_names');
replacePart(cells.get("f16-lab-4"), 'trim[f"controls[{i}]"]', 'trim[f"operatingInput[{i}]"]');
replacePart(cells.get("f16-lab-6"),
    'model = rumoca.Session(roots=source_roots).load(pack, model=f"{package}.SI")\nlinear = model.linearize(at=operating_point)', linearize);
replacePart(cells.get("f16-sas-replay-code"),
    "sas_session = rumoca.Session(roots=source_roots)\nsas_package = package",
    'sas_session = session\nsas_package = "F16Lab"');
cells.get("f16-bode").source = [
    "# Load the exact MSL 4.1.0 matrix-solve definitions and the Modelica sweep.\n",
    'msl = session.load_library("libraries/Modelica.mo")\n',
    'frequency = session.load_library("libraries/F16Frequency.mo")\n',
    "open_loop = ct.series(ct.ss(controller), plant)\n",
    "omega = np.geomspace(0.01, 100, 121)\n",
    "magnitude_db, phase_deg = frequency.bode(\n",
    "    open_loop.A, open_loop.B[:, 0], open_loop.C[0], open_loop.D[0, 0], omega,\n",
    ")\n",
    "phase_deg = np.rad2deg(np.unwrap(np.deg2rad(phase_deg)))\n",
    "\n",
    "figure, axes = plt.subplots(2, 1, sharex=True, figsize=(8, 4.6), layout=\"constrained\")\n",
    "axes[0].semilogx(omega, magnitude_db)\n",
    'axes[0].set(title="Compensated open-loop Bode plot · MSL solve", ylabel="Magnitude (dB)")\n',
    "axes[1].semilogx(omega, phase_deg)\n",
    'axes[1].set(xlabel="Frequency (rad/s)", ylabel="Phase (deg)")\n',
    'for axis in axes:\n',
    '    axis.grid(True, which="both", alpha=0.3)\n',
    "plt.show()\n",
];
notebook.cells = notebook.cells.filter((cell) => !["f16-lab-9", "f16-lab-10"].includes(cell.id));
notebook.cells.splice(1, 0, {
    cell_type: "markdown", id: "f16-notebook-fly-intro", metadata: {},
    source: [
        "## Fly the F-16 at Purdue\n",
        "Choose a runway or ILS final start, then select **Start simulator**. ",
        "Click inside the simulator to use the flight controls. ",
        "Compare **Off**, **SAS**, and **NMPC** under **Controls → Flight control**.",
    ],
}, flightPreview);
notebook.cells.push({
    cell_type: "markdown", id: "optional-packages", metadata: {},
    source: [
        "## Optional symbolic and optimization libraries\n",
        "Run these imports in a Python cell if you want to use CasADi or SymPy.\n\n",
        "```python\n",
        "import casadi\n", "import sympy",
        "\n```",
    ],
});
notebook.metadata.kernelspec = {
    display_name: "Python (Pyodide)",
    language: "python",
    name: "python",
};

async function buildNotebookExtension(staging) {
    const extension = join(staging, "extension");
    await mkdir(extension);
    await Promise.all(
        ["package.json", "package-lock.json", "index.mjs", "editor.mjs", "file-diagnostics.js", "published.mjs", "flight-simulator.mjs",
            "modelica-file.svg", "modelica-logo.css"]
            .map((name) => copyFile(join(here, "jupyter-extension", name), join(extension, name))),
    );
    await copyFile(
        resolve(here, "../../../rumoca-web/runtime/modelica_language.js"),
        join(extension, "modelica_language.js"),
    );
    const core = join(staging, "core-package.json");
    const extractAppPackage = [
        "from pathlib import Path",
        "from sys import argv",
        "from tarfile import open",
        "from jupyterlite_core.constants import ALL_APP_ARCHIVES",
        'with open(ALL_APP_ARCHIVES[-1], "r:gz") as archive:',
        '    Path(argv[1]).write_bytes(archive.extractfile("package/package.json").read())',
    ].join("\n");
    execFileSync(python, ["-c", extractAppPackage, core]);
    execFileSync("npm", ["ci", "--ignore-scripts", "--no-audit", "--no-fund"], {
        cwd: extension, stdio: "inherit",
    });
    execFileSync(process.execPath, [
        join(extension, "node_modules/@jupyter/builder/lib/build-labextension.js"),
        "--core-package-file", core, extension,
    ], { cwd: extension, stdio: "inherit" });
    await cp(
        join(extension, "labextension"),
        join(staging, "extensions/@cognipilot/rumoca-notebook"),
        { recursive: true },
    );
}

async function writePyodideLock(pypi, rumocaWheel) {
    const upstreamUrl = new URL("pyodide-lock.json", pyodideDistribution);
    const response = await fetch(upstreamUrl);
    if (!response.ok) throw new Error("Could not load the Pyodide package index: " + response.status);
    const lock = await response.json();
    for (const entry of Object.values(lock.packages)) {
        entry.file_name = new URL(entry.file_name, pyodideDistribution).href;
    }
    for (const [name, version, filename, depends] of [
        ["rumoca", rumocaWheel.split("-")[1], rumocaWheel, []],
        ["control", controlVersion, `control-${controlVersion}-py3-none-any.whl`, ["numpy", "scipy", "matplotlib"]],
    ]) {
        const sha256 = createHash("sha256").update(await readFile(join(pypi, filename))).digest("hex");
        lock.packages[name] = {
            name, version, file_name: filename, sha256, depends, imports: [name],
            install_dir: "site", package_type: "package",
        };
    }
    await writeFile(join(pypi, "pyodide-lock.json"), JSON.stringify(lock));
}

const staging = await mkdtemp(join(tmpdir(), "rumoca-f16-lite-"));
try {
    const contents = join(staging, "files");
    await cp(resolve(workspace), contents, { recursive: true });
    await writeFile(join(contents, "F16-flight-control.ipynb"), JSON.stringify(notebook));
    const pypi = join(staging, "pypi");
    await mkdir(pypi);
    const rumoca = basename(wheel);
    await copyFile(resolve(wheel), join(pypi, rumoca));
    execFileSync(python, [
        "-m", "pip", "download", "--no-deps", "--only-binary=:all:", "--dest", pypi, "control==" + controlVersion,
    ], { stdio: "inherit" });
    await writeFile(join(staging, "jupyter-lite.json"), JSON.stringify({
        "jupyter-lite-schema-version": 0,
        "jupyter-config-data": {
            litePluginSettings: {
                "@jupyterlite/pyodide-kernel-extension:kernel": {
                    pyodideUrl: new URL("pyodide.mjs", pyodideDistribution).href,
                    loadPyodideOptions: {
                        lockFileURL: "./pypi/pyodide-lock.json",
                        // Overlap the kernel's own dependencies with Python startup.
                        // The analysis packages load only when a cell imports them.
                        packages: ["micropip", "ipython", "jedi"],
                        env: {
                            RUMOCA_LIBRARY_SOURCE_URL: "../../../../../public/library-sources/",
                            RUMOCA_LIBRARY_CACHE: "/drive/.rumoca/libraries",
                        },
                    },
                },
            },
        },
    }));
    await buildNotebookExtension(staging);
    execFileSync(python, [
        "-m", "jupyterlite_core", "build", "--lite-dir", staging, "--output-dir", output,
        "--apps=lab",
        "--no-sourcemaps", "--no-unused-shared-packages",
        "--FederatedExtensionAddon.extra_labextensions_path=" + join(staging, "extensions"),
    ], { cwd: staging, stdio: "inherit" });
    await writePyodideLock(join(output, "pypi"), rumoca);
} finally {
    await rm(staging, { recursive: true, force: true });
}
