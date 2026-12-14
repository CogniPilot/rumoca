# Cantilever benchmark with OpenJFEM ACA01

OpenJFEM's ACA01 SOL 101 case isolates planar, linear static bending of a uniform, 2 m cantilever. The root is clamped. Every other node can translate along global Y and rotate about global Z. The tip force is +0.1 N along Y, with zero distributed load. The active section inertia is 3.33333333333 × 10⁻⁹ m⁴ about Z and Young's modulus is 70 GPa. OpenJFEM reads a Nastran deck with CBAR elements, assembles a global sparse system, applies constraints and recovers support reactions. Rumoca's Euler–Bernoulli element assembles the two active degrees of freedom directly into a banded, symmetric positive definite system. [OpenJFEM ACA01 decks and reference values](https://github.com/flt-acdesign/OpenJFEM_2026_12_08/tree/010de94a81ef92e822404dd8467a87a68df564e1/validation/cases/ACA01) · [Rumoca cantilever source](https://github.com/CogniPilot/rumoca/blob/4c8df60d8964b3b4284c1e3da412cd9d0e25b445/modelica/Rumoca/FEA/cantilever.mo)

Press **Simulate** to solve ACA01 and plot the transverse displacement along the beam. Change the `tipForce` value and run again to reverse or scale the load. Set `elements` to 4, 8, 16 or 32 before running to select a published mesh.

```modelica,interactive
// rumoca-live-scenario: ../repo-examples/simulation/rumoca-scenario.aca01.toml
```

```js,rumoca-viz
api.hideDefaultPlot();
const values = [];
for (let node = 1; ; node++) {
    const series = api.series(`displacement[${node}]`);
    if (!series) break;
    values.push(1000 * series.at(-1));
}
if (values.length < 2 || values.some(value => !Number.isFinite(value))) {
    throw new Error("The solve did not return the beam’s nodal displacements.");
}
const reading = document.createElement("p");
reading.textContent = `Tip displacement ${values.at(-1).toFixed(3)} mm`;
container.append(reading);
const {canvas, ctx2d: ctx} = api.makeCanvas(640, 240);
canvas.setAttribute("aria-label", "Transverse deflection in millimeters along the beam");
const limit = Math.max(1.25, ...values.map(Math.abs));
const y = value => 112 - 91 * value / limit;
const left = 78, right = 602;
ctx.fillStyle = "#f8fafc";
ctx.fillRect(0, 0, canvas.width, canvas.height);
ctx.font = "14px system-ui";
ctx.fillStyle = "#334155";
ctx.fillText(`${limit.toFixed(2)} mm`, 9, y(limit) + 5);
ctx.fillText("0 mm", 9, y(0) + 5);
ctx.fillText(`−${limit.toFixed(2)} mm`, 9, y(-limit) + 5);
ctx.fillText("Root", left, canvas.height - 9);
ctx.fillText("Tip", right - 20, canvas.height - 9);
ctx.strokeStyle = "#64748b";
ctx.setLineDash([5, 4]);
ctx.beginPath();
ctx.moveTo(left, y(0));
ctx.lineTo(right, y(0));
ctx.stroke();
ctx.strokeStyle = "#036986";
ctx.lineWidth = 2;
ctx.setLineDash([]);
ctx.beginPath();
values.forEach((value, i) => ctx.lineTo(left + (right - left) * i / (values.length - 1), y(value)));
ctx.stroke();
```

## Reproduce the solve

To reproduce the terminal solve from the Rumoca checkout, run the same Modelica model through the CLI.

```sh
rumoca sim --source-root modelica/Rumoca examples/models/ACA01.mo --model ACA01 \
  --t-end 0.001 --dt 0.001 -o aca01.csv
```

The model gives the same static solution at each output time. Read `tipDisplacement`, `tipRotation` and `rootMoment` in the CSV. `rootMoment` gives the inboard section moment. Negate it to obtain the external root reaction that OpenJFEM reports. For tip force `F`, span `L` and stiffness `EI`, the analytical outputs in common axes are `F L³ / (3 EI)`, `F L² / (2 EI)` and `−F L`. The 0.1 N case gives +1.142857143 mm, +0.857142857 mrad and −0.2 N·m. [Euler–Bernoulli beam formulation](https://interactivetextbooks.citg.tudelft.nl/computational-modelling/structural_linear/euler_bernouilli.html)

To run the published 32-element deck, use Julia 1.13.1 from the OpenJFEM checkout pinned above. The deck's tip is GRID 33 and its clamp is GRID 1.

```sh
julia --project=. -e 'using Pkg; Pkg.instantiate()'
OPENBLAS_NUM_THREADS=1 julia --project=. --threads=1 -e '
    using OpenJFEM
    deck = "validation/cases/ACA01/cantilever_sol101_n32.bdf"
    result = OpenJFEM.solve_model(OpenJFEM.bdf_to_model(deck))
    subcase = only(result["subcases"])
    tip = only(filter(row -> row["grid_id"] == 33, subcase["displacements"]))
    root = only(filter(row -> row["grid_id"] == 1, subcase["spc_forces"]))
    @show tip["t2"] tip["r3"] root["r3"]
'
```

## CPU benchmark

Both solvers passed ACA01's 0.5% tolerance on the 4-, 8-, 16- and 32-element meshes. They agree to the displayed precision at +1.142857 mm tip displacement, +0.857143 mrad tip rotation and −0.200000 N·m root reaction. The largest absolute relative error across those outputs was about 0.0000015%. OpenJFEM rounds the deck load to single precision during parsing.

Each cell is the median with the minimum and maximum in parentheses. Both tools ran on one logical core of an AMD Ryzen 9 5950X under Linux. Rumoca 0.11.1 used Cranelift in an optimized Cargo development build on `4c8df60d8964`. OpenJFEM used its reference parity backend on `010de94a81ef` with Julia 1.13.1 and its bundled precompile workload. [Rumoca revision](https://github.com/CogniPilot/rumoca/tree/4c8df60d8964b3b4284c1e3da412cd9d0e25b445) · [OpenJFEM revision](https://github.com/flt-acdesign/OpenJFEM_2026_12_08/tree/010de94a81ef92e822404dd8467a87a68df564e1)

| Elements | Rumoca cold, s | OpenJFEM cold, s | Rumoca load update, ms | OpenJFEM load update, ms |
|---:|---:|---:|---:|---:|
| 4 | 10.52 (8.46–12.60) | 7.44 (7.40–7.89) | 0.100 (0.096–0.122) | 2.515 (2.056–3.680) |
| 8 | 8.61 (8.37–9.72) | 6.22 (6.00–6.96) | 0.301 (0.160–3.087) | 2.711 (2.523–3.063) |
| 16 | 10.49 (9.33–11.65) | 7.24 (7.21–7.26) | 0.438 (0.353–0.562) | 3.722 (2.622–129.820) |
| 32 | 10.16 (8.32–11.52) | 7.28 (6.97–8.28) | 0.637 (0.606–1.326) | 6.526 (4.528–154.707) |

Cold time measures launch to the first checked result over three new processes per mesh. It includes loading, model preparation and the first solve. Both runs reuse available on-disk caches. Installation and one-time Julia package precompilation happen beforehand.

Load-update time measures 50 requests after eight warm-ups in an existing process. Each request changes the tip force and verifies the response. Rumoca reevaluates the prepared Modelica session. OpenJFEM reuses the parsed deck and calls its general SOL 101 API, which assembles the sparse system, applies constraints, factors it and recovers fields. Both times include sending the request and reading the three values. At 32 elements the Rumoca session returned a changed-load result in 0.637 ms versus 6.526 ms for OpenJFEM. OpenJFEM reached the first result sooner at every mesh size.

In the 32-element warm run, OpenJFEM reported medians of 2.656 ms for sparse assembly and 3.398 ms for the static case including recovery. Its separately instrumented CLI reported 0.508 ms in factorization and 0.069 s in model construction after reading the deck. A separate `rumoca sim bench` run measured 12.90 s for source loading and translation and 0.339 s for solver preparation. Rumoca's Modelica evaluation includes assembly and the banded solve in the same function. These phase measurements come from the tools' own clocks.

The benchmark covers planar linear static bending and these two tool workflows. Both projects' general-purpose capabilities extend beyond this small beam case.
