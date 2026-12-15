# Cruise design of a four-seat aircraft

How much shaft power does a fixed-gear trainer need to carry a family 300 nautical miles at **110 kt true airspeed and 5,000 ft ISA**? Give the optimizer a fixed 180 hp naturally aspirated engine, a wing that has to carry maneuver and gust loads, a cabin big enough for four people, and fuel for another 45 minutes. Press **Play optimization** below to watch the design change. The guide’s **Simulate** button also starts the replay and opens the CFD inspector. Select a design and a CFD method, then drag to orbit or scroll to zoom. Open **Geometry and mission constraints** to inspect each limit.

<div class="replay-home"><section id="optimization-replay" aria-label="Aircraft optimization replay"></section></div>
<script type="module" src="../assets/trainer/replay.js"></script>

The animation follows one search from its starting geometry through the accepted VLM refinements. Drag the aircraft to orbit. Scrub to compare the wing root section, span, cruise power and number of mission checks passed. The slider gives each recorded checkpoint equal time. Dots on the upper and lower airfoil surfaces mark the spline knots. The highlighted pairs show where the optimizer adjusts local thickness at 30% chord and camber at 65% chord. Use **Aerodynamic model** to switch the field at the current checkpoint. Steady VLM shows the pressure jump and streamlines, UVLM shows the eighth startup wake step, the source-panel model colors the fuselage by pressure coefficient, and 3D Navier–Stokes shows airspeed on the volume slice. The power trace tracks the same VLM-trimmed aircraft in all four views. Toggle the finite-thickness skin, panel edges, vortices, streamlines and moving particles. **Loaded spar** shows the cruise deflection at physical scale and reports the separate limit-load stress. **Volume mesh slice** shows the fluid cells at a span station 1.65 m from the centerline. Wing and tail colors span −2.4 to +2.4 kPa of pressure jump, from blue through neutral to red. [Watch the optimization video](../assets/trainer/cruise-optimization.mp4).

The Skyhawk 172S anchors the scale. Cessna lists an 11.00 m span, 16.17 m² wing, four seats, 1,157 kg maximum takeoff and landing mass, 144 kg usable fuel, and a 180 hp engine. Its published maximum cruise speed is 124 kt. The study uses its own planform, mass stations, engine model, cabin and mission. The handbook gives a weight-dependent CG envelope and normal-category flaps-up maneuver limits of +3.8 and −1.52 g. A new geometry requires its own envelope. [Cessna Skyhawk specifications](https://cessna.txtav.com/en/piston/cessna-skyhawk) · [Cessna 172S pilot's operating handbook, sections 2 and 6](https://calaero.edu/wp-content/uploads/2023/05/Cessna_172SP_NavIII_POH_opt.pdf)

```modelica,interactive
model CruiseFuel "Reproduce the baseline mission fuel calculation"
  parameter Real speed = 56.59 "Cruise true airspeed [m/s]";
  parameter Real shaftKW = 92.593 "Starting design shaft power [kW]";
  parameter Real dispatchFuel = 115 "Usable fuel loaded [kg]";
  Real distance(start=0, fixed=true) "Distance flown [nautical miles]";
  Real fuel(start=dispatchFuel-7, fixed=true) "Fuel after climb allowance [kg]";
  Real reserveHours "Endurance at the current cruise power [hours]";
equation
  der(distance)=speed/1852;
  der(fuel)=-0.285*shaftKW/3600;
  reserveHours=fuel/(0.285*shaftKW);
  annotation(experiment(StopTime=9818,Interval=98.18));
end CruiseFuel;
```

```js,rumoca-viz
api.hideDefaultPlot();
const {showStudy}=await import(new URL("../assets/trainer/view.js",document.baseURI));
const {attachRunningReplay}=await import(new URL("../assets/trainer/replay.js",document.baseURI));
await attachRunningReplay(container);
await showStudy(container);
api.plotSeries(["reserveHours"], "Time since top of climb [s]");
```

The editor integrates the fuel remaining over the baseline leg. To check another aircraft, enter its displayed shaft power. The five supplied design checkpoints contain native Modelica CFD runs. On a local installation with the study service running, **Run a new Modelica design** accepts twelve geometry inputs, a cruise speed, and a search budget. **Evaluate geometry** evaluates the supplied aircraft directly. The other two choices minimize cruise power and then remesh and recompute the flow around the winning aircraft.

## What constrains the design?

| Design decision | Engineering checks and assumptions |
|---|---|
| Payload and fuel | Dispatch with 160 kg in front, 65 kg in the rear, 20 kg of baggage and 115 kg of fuel. Allow 7 kg for taxi and climb, 0.285 kg/kWh in cruise, and 45 minutes at cruise power after the 300 nmi leg. Check tank volume, gross mass with full fuel, and a separate four-adult case with 50 kg fuel. |
| Balance and trim | Sum station moments at departure, at 30 kg remaining, with a solo pilot, and with four adults. Check forward and aft CG, estimated longitudinal static margin and tail lift authority. Independently trim the coupled VLM wing and tail to aircraft weight and zero pitching moment at the mission CG. |
| Wing and tail | Vary wing span, area, taper and dihedral, fuselage length and radius, both tail volumes and four airfoil parameters. The cubic spline starts from a NACA four-digit profile. Global camber and thickness and local changes at 65% and 30% chord set its shape. Check landing and clean stall at maximum mass using assumed maximum lift coefficients of 1.86 and 1.48. Check a directional-stability estimate. |
| Structure and packaging | Size symmetric aluminum spar caps for the greater of +3.8 g maneuver and a discrete 15.24 m/s gust at 63.5 m/s equivalent airspeed. Use a 1.5 ultimate factor, 165 MPa allowable axial stress, 70 GPa modulus and 2,780 kg/m³ material density. Check bending deflection and room for cabin and fuel. The symmetric caps also carry the smaller negative maneuver load in this beam model. |
| Propulsion and field performance | Reserve a maximum 75% of rated shaft power for the cruise design point. Estimate sea-level climb at gross mass, takeoff and landing over a 50 ft obstacle on a level dry runway. The screening limits are 560 m for takeoff and 490 m for landing. Ground roll uses assumed mean net acceleration or braking. |

The model checks **27 scalar limits** in addition to the twelve geometric bounds. The pass indicators apply to this mission and these estimates. It does not establish airworthiness. It leaves flap and stall aerodynamics, propeller maps and cooling, strut and joint loads, buckling, fatigue, aeroelastic flutter, spin recovery, dynamic handling, crosswind control, and hot/high or contaminated-runway performance for higher-fidelity analysis and testing.

## Reverse-mode design search

The objective estimates cruise shaft power from trim, parasite drag, finite-span induced drag and propeller efficiency. The Modelica routine first evaluates the mass, aerodynamic and mission equations. It then seeds the objective and active constraint penalties and propagates their sensitivities backward to all twelve shape variables. The sizing search allows up to 80,000 iterations and checks convergence after each step. The local solver projects a trial into the design box and backtracks until the objective decreases. The final candidate must pass the unpenalized engineering limits. The reverse sweep is checked against central differences at six shapes, including active penalties.

The **twelve-start** option runs the local solver from the reference design and eleven points in a Halton sequence and keeps the lowest feasible merit. This Jacobian-assisted global search gives a reproducible way to explore several basins. A finite set of starts gives no certificate of global optimality. For this mission, the baseline takes **92.6 kW** and both searches reach **79.3 kW**. The local run and the best multistart run agree to the displayed precision. These are preliminary design-model estimates. **VLM-refined aircraft** then updates an estimate of the drag discrepancy using bounded finite differences of the rigid-wing trim. The extended run allows 40 trust-region trials. Each trial uses the sizing model’s reverse gradient and this discrepancy Jacobian. A step is accepted only after an actual trim, a power reduction and a successful mission check. Using trimmed VLM drag at both endpoints gives **87.85 kW initially and 77.33 kW after 15 accepted refinements**. Sizing converged at iteration 5,379. The replay includes 35 checkpoints across sizing and aerodynamic refinement. The UVLM, body-panel and volume fields are independent diagnostics.

For cheap models, multistart with a derivative-based local solver is practical. MLSL adds clustering to avoid repeated local searches. For expensive CFD, published work has used adjoint derivatives to train a gradient-enhanced Kriging surrogate and choose where to evaluate the full solver next. Şenol and colleagues compare those strategies on the RAE 2822 airfoil. Their results concern that aerodynamic benchmark. [NLopt multistart and MLSL](https://nlopt.readthedocs.io/en/stable/NLopt_Algorithms/#mlsl-multi-level-single-linkage) · [Gradient-enhanced aerodynamic shape optimization, Aerospace (2025)](https://doi.org/10.3390/aerospace12070644)

## How the mesh follows wing bending

At each checkpoint, Modelica trims the aircraft, transfers the wing loads to a half-span Euler–Bernoulli spar and updates the vortex lattice. It repeats until the largest change in nodal deflection is below 0.01 mm. The finite-thickness wing surface follows the same deflection. Rumoca.Meshing then classifies the deformed surface on an adaptive Cartesian grid. Each checkpoint is a separate static equilibrium. A transient moving-wing calculation would also need structural inertia and conservative fluid transfer between moving meshes.

| Resolution check | Starting aircraft | Refined aircraft |
|---|---:|---:|
| Cruise tip deflection | 34 mm | 39 mm |
| Trimmed power with 60 / 112 / 180 panels, kW | 87.85 / 88.44 / 88.78 | 77.33 / 79.06 / 78.57 |
| Limit-load tip deflection with 15 / 30 / 60 beam elements, mm | 118.56 / 118.27 / 118.19 | 140.40 / 139.99 / 139.89 |
| Finest-grid locations changing between solid and fluid after bending | 10 | 12 |

The finer aerodynamic lattices use the same cruise deflection, and the finer beams use the same applied loads. All three lattices predict a reduction in cruise power. The refined aircraft’s power varies by 1.74 kW across lattices, larger than the 0.008 kW change from adding bending on its 60-panel lattice. The results support preliminary comparisons. Wing torsion and experimental validation remain open. The finite-volume slice has a minimum vertical cell size of 312.5 mm, so it resolves only part of the surface movement. [Euler–Bernoulli beam formulation](https://interactivetextbooks.citg.tudelft.nl/computational-modelling/structural_linear/euler_bernouilli.html)

Select **Wing deflection** in the viewer above, then drag **Limit-load multiplier** to bend the Trainer wing up or down. The view uses the recorded Euler–Bernoulli spar response for the current design checkpoint. It holds the spanwise load shape and spar stiffness fixed, so each nodal displacement scales with the multiplier. The dashed outline shows the unloaded wing. The view magnifies bending 8× and reports physical tip displacement in millimeters. Each slider position is a static equilibrium under the selected load.

Run the spar equations in the guide's [finite element analysis example](../fea/aca01.md), which matches OpenJFEM's published ACA01 cantilever.

## What each CFD method shows

| Method | Computation and displayed field |
|---|---|
| Steady VLM | Sixty interacting wing, horizontal-tail and fin panels, in open air. The wing colors show the pressure jump obtained by projecting the panel force onto its area normal. Twenty streamlines follow the freestream and induced velocities of the bound and trailing vortices. Particles move along those paths at 1/20 physical speed. |
| UVLM | Impulsive startup on the same trimmed lattice. Eight steps shed wake rings into prescribed downstream convection. Move the wake-step slider to inspect the evolving load. |
| Source panels | A closed fuselage loft sampled by 168 triangles through the nose, cowling, cabin and tail stations. The independent nonlifting body solve enforces zero normal velocity and reconstructs fuselage surface Cp. It omits wing–body interference and viscous drag. |
| 3D Navier–Stokes | Rumoca.Meshing classifies the union of the finite-thickness wing, tail surfaces and fuselage. The finite-volume solver advances incompressible momentum with no-slip walls and a pressure projection. Inspect speed and cell edges on a spanwise station at +1.65 m. The recording covers the first 2.8 ms. It is a coarse laminar startup calculation at flight viscosity with prescribed outer velocities. Grid, boundary-distance and time-convergence studies are needed before using it for cruise drag. |

The earlier two-dimensional airfoil example has lateral boundaries only 0.75 chord from its centerline and a Reynolds number of 100. Its colored field illustrates the response of that confined section. The VLM and UVLM calculations here use unbounded potential-flow kernels; the 3D volume method has a finite outer boundary.

[Modelica study, build and local recomputation](https://github.com/CogniPilot/rumoca/tree/main/examples/optimization/Trainer) · [Rumoca CFD library](https://github.com/CogniPilot/rumoca/tree/main/modelica/Rumoca/CFD) · [Rumoca meshing library](https://github.com/CogniPilot/rumoca/tree/main/modelica/Rumoca/Meshing)
