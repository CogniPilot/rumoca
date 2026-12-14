# Cantilever benchmark with OpenJFEM ACA01

OpenJFEM's ACA01 SOL 101 case isolates planar, linear static bending of a uniform, 2 m cantilever. The root is clamped. Every other node can translate along global Y and rotate about global Z. The tip force is +0.1 N along Y, with zero distributed load. The active section inertia is 3.33333333333 × 10⁻⁹ m⁴ about Z and Young's modulus is 70 GPa. OpenJFEM reads a Nastran deck with CBAR elements, assembles a global sparse system, applies constraints and recovers support reactions. Rumoca's Euler–Bernoulli element assembles the two active degrees of freedom directly into a banded, symmetric positive definite system. [OpenJFEM ACA01 decks and reference values](https://github.com/flt-acdesign/OpenJFEM_2026_12_08/tree/010de94a81ef92e822404dd8467a87a68df564e1/validation/cases/ACA01) · [Rumoca cantilever source](https://github.com/CogniPilot/rumoca/blob/4c8df60d8964b3b4284c1e3da412cd9d0e25b445/modelica/Rumoca/FEA/cantilever.mo)

Press **Simulate** to solve ACA01. Move the **Tip load** slider to apply a positive, negative or zero force. Releasing the slider reruns the beam solve. The contour shows signed transverse displacement in millimeters. Edit `elements` before running to select one of the four published meshes.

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
api.addTuner("tipLoad", {label: "Tip load (N)", min: -0.2, max: 0.2, step: 0.005, value: 0.1, recompile: true});
container.querySelector(".rumoca-live-tuner input")?.setAttribute("aria-label", "Tip load (N)");
const reading = document.createElement("p");
reading.textContent = `Tip displacement ${values.at(-1).toFixed(3)} mm`;
container.append(reading);
const {canvas, ctx2d: ctx} = api.makeCanvas(640, 240);
canvas.setAttribute("aria-label", "Transverse deflection in millimeters along the beam");
const limit = Math.max(2.5, ...values.map(Math.abs));
const neutral = [90, 105, 116];
function color(unit) {
    const end = unit < 0.5 ? [30, 98, 181] : [183, 47, 46];
    const weight = Math.abs(2 * unit - 1);
    return `rgb(${neutral.map((channel, i) => Math.round(channel + weight * (end[i] - channel))).join(",")})`;
}
function deflectionColor(value) {
    return color((value / limit + 1) / 2);
}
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
const x = i => left + (right - left) * i / (values.length - 1);
ctx.lineWidth = 6;
ctx.lineCap = "round";
ctx.setLineDash([]);
for (let i = 1; i < values.length; i++) {
    ctx.strokeStyle = deflectionColor((values[i - 1] + values[i]) / 2);
    ctx.beginPath();
    ctx.moveTo(x(i - 1), y(values[i - 1]));
    ctx.lineTo(x(i), y(values[i]));
    ctx.stroke();
}
const legend = document.createElement("p");
legend.textContent = "Signed transverse displacement (mm)";
container.append(legend);
api.addColorbar(-limit, limit, color);
```

The model gives the same static solution at each output time. Read `tipDisplacement`, `tipRotation` and `rootMoment` in the model outputs. `rootMoment` gives the inboard section moment. Negate it to obtain the external root reaction that OpenJFEM reports. For tip force `F`, span `L` and stiffness `EI`, the analytical outputs in common axes are `F L³ / (3 EI)`, `F L² / (2 EI)` and `−F L`. The 0.1 N case gives +1.142857143 mm, +0.857142857 mrad and −0.2 N·m. [Euler–Bernoulli beam formulation](https://interactivetextbooks.citg.tudelft.nl/computational-modelling/structural_linear/euler_bernouilli.html)

## Reproduce the solve

The browser wrapper exposes the tip load as an editable parameter. The terminal fixture below uses the same beam function with a runtime load input for repeated solves.

```sh
rumoca sim --source-root modelica/Rumoca examples/models/ACA01.mo --model ACA01 \
  --t-end 0.001 --dt 0.001 -o aca01.csv
```

The [ACA01 benchmark](https://github.com/CogniPilot/rumoca/tree/main/infra/modelica_models/tools/fea_bench) includes the OpenJFEM rerun, input revisions, numerical checks and CPU timings.
