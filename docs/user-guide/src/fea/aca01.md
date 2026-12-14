# Cantilever benchmark with OpenJFEM ACA01

OpenJFEM's ACA01 SOL 101 case isolates planar, linear static bending of a uniform, 2 m cantilever. The root is clamped. Every other node can translate along global Y and rotate about global Z. The tip force is +0.1 N along Y, with zero distributed load. The active section inertia is 3.33333333333 × 10⁻⁹ m⁴ about Z and Young's modulus is 70 GPa. OpenJFEM reads a Nastran deck with CBAR elements, assembles a global sparse system, applies constraints and recovers support reactions. Rumoca's Euler–Bernoulli element assembles the two active degrees of freedom directly into a banded, symmetric positive definite system. [OpenJFEM ACA01 decks and reference values](https://github.com/flt-acdesign/OpenJFEM_2026_12_08/tree/010de94a81ef92e822404dd8467a87a68df564e1/validation/cases/ACA01) · [Rumoca cantilever source](https://github.com/CogniPilot/rumoca/blob/4c8df60d8964b3b4284c1e3da412cd9d0e25b445/modelica/Rumoca/FEA/cantilever.mo)

Press **Simulate** to solve ACA01. Move the **Tip load** slider to apply a positive, negative or zero force. The browser reevaluates the prepared beam model as you move the slider. The contour shows signed transverse displacement in millimeters. **Compute time** covers the browser solve and readout for the displayed load. Edit `elements` before running to select one of the four published meshes.

```modelica,interactive
// rumoca-live-scenario: ../repo-examples/simulation/rumoca-scenario.aca01.toml
// rumoca-live-static-input: tipForce
```

```js,rumoca-viz
api.hideDefaultPlot();
const session = api.staticInput;
const displacement = [];
for (let node = 1; api.series(`displacement[${node}]`); node++) {
    displacement.push(`displacement[${node}]`);
}
if (displacement.length < 2) {
    throw new Error("The solve did not return the beam’s nodal displacements.");
}

const load = session.get();
const limitN = Math.max(0.2, Math.abs(load));
const control = document.createElement("label");
control.className = "aca01-load-control";
control.style.setProperty("--aca01-load-readout-width", `${limitN.toFixed(3).length + 4}ch`);
const slider = document.createElement("input");
slider.type = "range";
slider.setAttribute("aria-label", "Tip load (N)");
slider.min = String(-limitN);
slider.max = String(limitN);
slider.step = "any";
slider.value = String(load);
const inputReading = document.createElement("output");
control.append("Tip load (N)", inputReading, slider);
container.append(control);
session.register(slider);

const readout = document.createElement("p");
readout.className = "aca01-readout";
const reading = document.createElement("span");
const compute = document.createElement("span");
readout.append(reading, compute);
container.append(readout);
const {canvas, ctx2d: ctx} = api.makeCanvas(640, 278);
canvas.setAttribute("aria-label", "Transverse deflection in millimeters along the beam");
const neutral = [90, 105, 116];
function color(unit) {
    const end = unit < 0.5 ? [30, 98, 181] : [183, 47, 46];
    const weight = Math.abs(2 * unit - 1);
    return `rgb(${neutral.map((channel, i) => Math.round(channel + weight * (end[i] - channel))).join(",")})`;
}
const gradient = ctx.createLinearGradient(155, 0, 482, 0);
for (const stop of [0, 0.5, 1]) gradient.addColorStop(stop, color(stop));

function draw() {
    const force = slider.valueAsNumber;
    const start = performance.now();
    session.set(force);
    const solved = session.values(displacement);
    const computeMs = performance.now() - start;
    const values = solved.map(value => 1000 * value);
    const limit = Math.max(2.5, ...values.map(Math.abs));
    const y = value => 112 - 91 * value / limit;
    const left = 78, right = 602;
    const x = i => left + (right - left) * i / (values.length - 1);
    inputReading.textContent = `${force > 0 ? "+" : ""}${force.toFixed(3)} N`;
    reading.textContent = `Tip displacement ${values.at(-1).toFixed(3)} mm`;
    compute.textContent = `Compute time ${computeMs.toFixed(2)} ms`;

    ctx.fillStyle = "#f8fafc";
    ctx.fillRect(0, 0, canvas.width, canvas.height);
    ctx.font = "14px system-ui";
    ctx.fillStyle = "#334155";
    ctx.fillText(`${limit.toFixed(2)} mm`, 9, y(limit) + 5);
    ctx.fillText("0 mm", 9, y(0) + 5);
    ctx.fillText(`−${limit.toFixed(2)} mm`, 9, y(-limit) + 5);
    ctx.fillText("Root", left, 231);
    ctx.fillText("Tip", right - 20, 231);
    ctx.textAlign = "right";
    ctx.fillText(`−${limit.toFixed(2)} mm`, 145, 263);
    ctx.textAlign = "left";
    ctx.fillText(`${limit.toFixed(2)} mm`, 492, 263);
    ctx.fillStyle = gradient;
    ctx.fillRect(155, 253, 327, 10);

    ctx.strokeStyle = "#64748b";
    ctx.lineWidth = 1;
    ctx.setLineDash([5, 4]);
    ctx.beginPath();
    ctx.moveTo(left, y(0));
    ctx.lineTo(right, y(0));
    ctx.stroke();
    ctx.lineWidth = 6;
    ctx.lineCap = "round";
    ctx.setLineDash([]);
    for (let i = 1; i < values.length; i++) {
        ctx.strokeStyle = color(0.5 + (values[i - 1] + values[i]) / (4 * limit));
        ctx.beginPath();
        ctx.moveTo(x(i - 1), y(values[i - 1]));
        ctx.lineTo(x(i), y(values[i]));
        ctx.stroke();
    }
}

slider.addEventListener("input", draw);
slider.addEventListener("keydown", event => {
    if (event.key === "ArrowLeft" || event.key === "ArrowRight") {
        // Keep the range control’s native keys inside mdBook navigation.
        event.stopPropagation();
    }
});
draw();
```

The model gives the same static solution at each output time. Read `tipDisplacement`, `tipRotation` and `rootMoment` in the model outputs. `rootMoment` gives the inboard section moment. Negate it to obtain the external root reaction that OpenJFEM reports. For tip force `F`, span `L` and stiffness `EI`, the analytical outputs in common axes are `F L³ / (3 EI)`, `F L² / (2 EI)` and `−F L`. The 0.1 N case gives +1.142857143 mm, +0.857142857 mrad and −0.2 N·m. [Euler–Bernoulli beam formulation](https://interactivetextbooks.citg.tudelft.nl/computational-modelling/structural_linear/euler_bernouilli.html)

## Reproduce the solve

The browser and terminal use the same Modelica model with a runtime tip-force input. The scenario points to the Rumoca library. The guide build uses the compiler to identify the source files ACA01 needs and stages them as a parsed cache for the first run. After you edit the model, the browser loads the library so it can resolve any new dependencies.

```bash
rumoca sim -c examples/simulation/rumoca-scenario.aca01.toml -o aca01.csv
```

The [ACA01 benchmark](https://github.com/CogniPilot/rumoca/tree/main/infra/modelica_models/tools/fea_bench) includes the OpenJFEM rerun, input revisions, numerical checks and CPU timings.
