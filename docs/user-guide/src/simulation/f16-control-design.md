# F-16 trim and linear control analysis

Open the [F-16 notebook in JupyterLab](../../labs/f16/) and choose **Run → Run All Cells**. JupyterLite runs the workspace in your browser with the Rumoca compiler shipped with this guide. Edit the Python cells to explore root-locus, Bode, Nyquist, and Gang-of-Four plots. Open a `.mo` file in the file browser to see Rumoca diagnostics as you type.

Python starts with the notebook tools. The trim cells load Rumoca and NumPy on first import. SciPy, Matplotlib, and python-control load when you reach the control analysis.

The **Write Modelica in the notebook** section exports a package with `%%modelica library --name flight`. The Python cells call `flight.scalePitch(commands)` and construct the aircraft with `flight.F16()`. To refresh a saved browser copy, choose **File → Load published F-16 notebook**. You can download a backup from the refresh dialog.

In **Fly the F-16 at Purdue**, select **Start simulator** to fly from the runway or practice the Runway 10 ILS approach directly in the notebook. The simulator starts on demand. Switch between Off, SAS, and NMPC in its Controls panel to compare handling with the notebook's control analysis.

## Fetch the full Modelica libraries

The flight notebook includes the small set of standard-library definitions its plots use. Fetch the complete Modelica Standard Library 4.1.0 and the guide's Rumoca library when you need more models or functions. Repeated calls reuse the cached archive.

```python
from pathlib import Path

import rumoca

msl_root = await rumoca.fetch_library("Modelica")
rumoca_root = await rumoca.fetch_library("Rumoca")
session = rumoca.Session(roots=[msl_root, rumoca_root])
msl = session.load_library(Path(msl_root, "Modelica"))
```

The [downloadable Jupyter notebook](f16-control-lab.ipynb) uses Rumoca's native Python compiler interface and compares the PID design against a nonlinear Modelica replay. For the published guide, use the [matching Python build](../python-build.html).

This example solves an F-16 operating point in Modelica and linearizes the nonlinear plant with Rumoca. It follows the longitudinal and lateral analysis in James Goppert's notebook, using the Stevens and Lewis coefficient tables from his CasADi implementation. [Reference notebook](https://github.com/jgoppert/casadi_f16/blob/898f6fd2b032dbbb8a0cfeb52906c2587b557605/notebooks/LonLatDecoupling.ipynb), [Stevens and Lewis](https://books.google.com/books/about/Aircraft_Control_and_Simulation.html?id=b6dTAAAAMAAJ)

## Solve the operating point

This cell runs the same Modelica trim in the browser. Edit `airspeed`, `altitude`, or `pitchRate` at the top and select **Simulate**.

```modelica,interactive
model F16TrimLab
  parameter Real airspeed(unit="m/s")=153.0096;
  parameter Real altitude(unit="m")=0;
  parameter Real pitchRate(unit="rad/s")=0;
  parameter Real centreOfGravity=0.35 "Fraction of chord";
{{#include ../../../../modelica/packs/RumPakStd/Entities/F16/package.mo:physicalConstants}}
  Trim trim(airspeed=airspeed,altitude=altitude,eulerRate={0,pitchRate,0},
    airframe(centreOfGravity=centreOfGravity));
  output Real throttle=trim.controls[1];
  output Real elevatorDegrees=trim.controls[3]/radiansPerDegree;
  output Real angleOfAttackDegrees=trim.state[2]/radiansPerDegree;
  output Real commandMargin=trim.commandMargin;
{{#include ../../../../modelica/packs/RumPakStd/Entities/F16/Tables.mo:2:}}
{{#include ../../../../modelica/packs/RumPakStd/Entities/F16/Dynamics.mo:2:}}
{{#include ../../../../modelica/packs/RumPakStd/Entities/F16/Trim.mo:2:}}
  annotation(experiment(StopTime=0.1,Interval=0.05));
end F16TrimLab;
```

```js,rumoca-viz
const last = (name) => api.series(name).at(-1);
const summary = document.createElement("p");
summary.textContent = [
  last("commandMargin") >= 0 ? "Feasible trim" : "Command limit exceeded",
  `Throttle ${(100 * last("throttle")).toFixed(1)}%`,
  `Elevator ${last("elevatorDegrees").toFixed(2)}°`,
  `Angle of attack ${last("angleOfAttackDegrees").toFixed(2)}°`,
].join(" · ");
container.appendChild(summary);
```

Run from the Rumoca checkout. Set `msl` to the directory containing Modelica Standard Library 4.1.0.

```sh
msl=/path/to/msl
pack="$PWD/modelica/packs/RumPakStd/package.mo"
core="$PWD/modelica/Rumoca"

rumoca sim "$pack" --source-root "$core" --source-root "$msl" \
  --model RumPakStd.Entities.F16.Trim -o trim.csv
```

The default condition is 153.0096 m/s at sea level with zero bank, flight-path angle, and Euler angle rates. The trim solves for the three surface commands, throttle, angle of attack, sideslip, and pitch. It zeros the airspeed, aerodynamic-angle, and body angular-rate derivatives and sets the climb rate to the requested value. North position advances at the trimmed flight speed.

Check that `commandMargin` is nonnegative and inspect `stateRate` to confirm the requested rates. A negative `controlMargin[i]` identifies the command outside its limits. At the default point, throttle is approximately 0.138535, elevator is −0.0132432 rad, and angle of attack is 0.0369109 rad. To seek another condition, extend `Trim` with the desired `airspeed`, `altitude`, `bank`, `flightPathAngle`, and `eulerRate` modifications.

`PitchRateTrim` is a related instantaneous operating point with the centre of gravity at 30% chord and a requested pitch rate of 0.1 rad/s. The notebook's 0.3 rad/s request at the same speed requires throttle above 1 when the pitch rate is enforced. Use matching airframe parameters in the trim and the plant whenever you change the centre of gravity.

## Linearize the SI plant

Read the named state and command columns from the last row of the trim CSV. Use those values as the plant's operating point.

```sh
point=$(awk -F, '
  BEGIN {
    control["controls[1]"] = "throttle"
    control["controls[2]"] = "aileronCommand"
    control["controls[3]"] = "elevatorCommand"
    control["controls[4]"] = "rudderCommand"
  }
  NR == 1 {
    for (i = 1; i <= NF; i++) {
      gsub(/["\r]/, "", $i)
      if ($i in control) name[i] = control[$i]
      else if ($i ~ /^state\[[0-9]+\]$/) name[i] = $i
    }
    next
  }
  { for (i in name) value[i] = $i }
  END {
    for (i = 1; i <= NF; i++)
      if (i in name) {
        printf "%s%s=%s", separator, name[i], value[i]
        separator = ","
      }
  }
' trim.csv)

rumoca sim "$pack" --source-root "$core" --source-root "$msl" \
  --model RumPakStd.Entities.F16.SI --inspect linearize \
  --at "$point" --format json > f16-linear.json
```

The JSON contains `A`, `B`, `C`, and `D`, the ordered state, input, and output names, and the operating state and input values. It describes perturbations around the supplied point. Keep the offsets with the matrices, especially if you compare a linear response with a nonlinear trajectory.

## Choose channels for control analysis

The longitudinal state indices are 1, 2, 5, 8, 13, and 15 (airspeed, alpha, pitch, pitch rate, engine power, and elevator). Its inputs are throttle and elevator. The lateral state indices are 3, 4, 7, 9, 14, and 16 (beta, roll, roll and yaw rates, aileron, and rudder). Its inputs are aileron and rudder.

Check the off-diagonal blocks of `A` and `B` before treating these subsystems as independent. To inspect the full model's elevator-to-pitch-rate channel, keep all internal states and select the `elevatorCommand` column of `B`. Use a row of `C` with a one in the `state[8]` column and zeros elsewhere, and set `D` to zero. A Bode plot shows the open-loop channel. A root locus follows its closed-loop poles as the feedback gain varies.

## Check pitch-loop performance with the Gang of Four

Let `P` be the linearized elevator-to-pitch plant, `C` the filtered PID, and `L = PC` the loop transfer function. The four plots show magnitudes for the same negative-feedback loop.

| Transfer function | What to look for |
| --- | --- |
| `T = L/(1+L)` | Near 0 dB where the aircraft should track pitch commands. Roll-off at higher frequencies limits sensor noise reaching pitch. |
| `PS = P/(1+L)` | Low gain where the controller should reject a disturbance added at the elevator input. This models a disturbance at one input of the plant. |
| `CS = C/(1+L)` | How much elevator command a pitch reference or a sensor error produces. Check peaks against travel and rate limits using nonlinear replay. |
| `S = 1/(1+L)` | Low gain for accurate tracking and rejection of disturbances added to pitch. A peak indicates frequencies where feedback amplifies those disturbances. |

Verify closed-loop stability first. Then vary the gain or derivative filter and watch the disturbance-rejection band, sensitivity peak, and elevator demand move together. [Åström and Murray, *Feedback Systems*, Robust Performance](https://www.cds.caltech.edu/~murray/amwiki/Chapter_12_-_Robust_Performance.html)

## Compute Bode and root-locus data with MSL

MSL supplies the numerical functions for both plots. For the Bode plot, `Matrices.solve` computes the real and imaginary parts of `(jωI − A)⁻¹ B` in a single real block solve. For proportional root locus, `Matrices.LAPACK.dgeev_eigenValues` computes the poles of the closed-loop state matrix at each gain. The [Modelica sweep model](F16MSLSweep.mo) returns both datasets. [MSL linear solve](https://build.openmodelica.org/Documentation/Modelica.Math.Matrices.solve.html), [MSL eigenvalue routine](https://build.openmodelica.org/Documentation/Modelica.Math.Matrices.LAPACK.dgeev_eigenValues.html)

With the native Rumoca Python package, you can call the MSL solve directly from the linearization cell. Use the following to evaluate one Bode point at 1 rad/s.

```python
msl = rumoca.Session(roots=source_roots).load_library("/path/to/Modelica/package.mo")
pitch_a = A[np.ix_(lon, lon)]
pitch_b = -B[lon, elevator]
identity = np.eye(len(lon))
omega = 1.0
block = np.block([[-pitch_a, -omega * identity], [omega * identity, -pitch_a]])
z = msl.Math.Matrices.solve(block, np.r_[pitch_b, np.zeros(len(lon))])
response = pitch_output[0] @ (z[:len(lon)] + 1j * z[len(lon):])
print(20 * np.log10(abs(response)), np.angle(response, deg=True))
```

The complete Modelica sweep computes the magnitudes, wrapped phases, and closed-loop poles. Python plots those results.

```modelica
{{#include F16MSLSweep.mo}}
```

Run the following after the linearization cell in the downloaded notebook, with `F16MSLSweep.mo` in the working directory and OpenModelica with MSL 4.1.0 installed. Rumoca supplies the linearization. OpenModelica runs the MSL sweep, including the LAPACK eigenvalue call. Sweep time indexes the frequency and gain samples.

```python
from pathlib import Path
import csv
import subprocess

def modelica_array(values):
    values = np.asarray(values)
    if values.ndim == 0:
        return format(float(values), ".17g")
    return "{" + ", ".join(modelica_array(value) for value in values) + "}"

pitch_a = A[np.ix_(lon, lon)]
pitch_b = -B[lon, elevator]
pitch_c = pitch_output[0]
Path("F16MSLRun.mo").write_text(f"""model F16MSLRun
  extends F16MSLSweep(n={len(lon)},
    A={modelica_array(pitch_a)},
    B={modelica_array(pitch_b)},
    C={modelica_array(pitch_c)});
end F16MSLRun;
""")
Path("run-f16-msl.mos").write_text("""setCommandLineOptions("--postOptModules-=wrapFunctionCalls");
loadModel(Modelica, {"4.1.0"});
loadFile("F16MSLSweep.mo");
loadFile("F16MSLRun.mo");
simulate(F16MSLRun, stopTime=1, numberOfIntervals=400, outputFormat="csv");
getErrorString();
""")
subprocess.run(["omc", "run-f16-msl.mos"], check=True)
with open("F16MSLRun_res.csv", newline="") as file:
    rows = list(csv.DictReader(file))

def column(name):
    return np.array([float(row[name]) for row in rows])

omega = column("omega")
phase = np.rad2deg(np.unwrap(np.deg2rad(column("phaseDegrees"))))
figure, axes = plt.subplots(2, 1, sharex=True, layout="constrained")
axes[0].semilogx(omega, column("magnitudeDb"))
axes[0].set_ylabel("Magnitude (dB)")
axes[1].semilogx(omega, phase)
axes[1].set(xlabel="Frequency (rad/s)", ylabel="Phase (deg)")
plt.show()

figure, axis = plt.subplots(layout="constrained")
for index in range(1, len(lon) + 1):
    points = axis.scatter(column(f"poleReal[{index}]"),
                          column(f"poleImaginary[{index}]"),
                          c=column("gain"), vmin=0, vmax=4, s=8)
figure.colorbar(points, ax=axis, label="Proportional gain")
axis.axvline(0, color="0.4", linestyle=":")
axis.set(xlabel="Real part (1/s)", ylabel="Imaginary part (rad/s)")
plt.show()
```

The OpenModelica script disables call wrapping for the LAPACK multi-output call in this sweep.

- **MATLAB.** Load the JSON with `jsondecode(fileread("f16-linear.json"))` and pass the matrices to `ss`. Set `StateName`, `InputName`, and `OutputName` from the JSON fields. Use `bode` or `rlocus` on the selected channel. [MATLAB state-space models](https://www.mathworks.com/help/control/ref/ss.html)
- **python-control.** Load the JSON with `json.load` and pass the matrices to `control.ss`, with `states=`, `inputs=`, and `outputs=` set to the name lists. Select the channel by its I/O labels and use the Bode or root-locus plotting functions. [python-control state-space models](https://python-control.readthedocs.io/en/latest/generated/control.ss.html)
- **Julia.** Use the example below with `ControlSystems.jl` and `JSON3.jl`. [ControlSystems.jl system creation](https://juliacontrol.github.io/ControlSystems.jl/stable/man/creating_systems/), [ControlSystems.jl plotting](https://juliacontrol.github.io/ControlSystems.jl/stable/lib/plotting/)
- **Modelica.** Use the four matrices as parameters of `Modelica.Blocks.Continuous.StateSpace` to simulate the linear system. The separate `Modelica_LinearSystems2` package provides dedicated linear-analysis and plotting functions. [MSL continuous blocks](https://doc.modelica.org/om/Modelica.Blocks.Continuous.html), [Modelica_LinearSystems2](https://github.com/modelica/Modelica_LinearSystems2)

```julia
using ControlSystems, JSON3

lin = JSON3.read(read("f16-linear.json", String))
dense(rows) = stack(rows; dims=1)
A, B = dense(lin.A), dense(lin.B)
elevator = findfirst(==("elevatorCommand"), lin.inputs)
pitch_rate = findfirst(==("state[8]"), lin.states)
C = zeros(1, length(lin.states))
C[1, pitch_rate] = 1
channel = ss(A, B[:, [elevator]], C, zeros(1, 1))

bodeplot(channel)
rlocusplot(channel)
```
