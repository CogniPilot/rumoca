# Computational fluid dynamics

For a finite wing and a complete aircraft, compare the [four-seat cruise design and its four CFD methods](./aircraft-design.md).

## NACA airfoil in two dimensions

Start with the [NACA 2412 flow simulation](../language/arrays-pde.md#2-d-navierstokes-flow-over-a-naca-2412-airfoil). Pitch the section and follow the wake in velocity, pressure, or vorticity. The [cruise design example](../language/arrays-pde.md#optimize-a-naca-section-for-a-cruise-mission) shows how the settled flow changes as the optimizer changes the camber, thickness, and incidence.

The time-dependent model can take a while on the CPU. A browser with hardware acceleration and WebGPU can run its GPU mode. The design example computes its steady fields in a background CPU worker.

## Shipwreck flow in three dimensions

Press **Simulate** to load the 3D viewer, choose a wreck, and compare the current in open water with the current through a cabin entrance. **Cutaway** exposes the streamlines inside the hull. **Filled flow slice** lets you move a plane through the field and inspect its velocity or vorticity. Change the current speed and direction, then select **Recompute flow** to try a different inlet.

On mobile the viewer uses WebGL for drawing and a CPU worker for the fitted field. WebGPU is optional for the separate two-dimensional GPU example. The 3D viewer loads the mesh and flow data when opened. Without a hardware-accelerated graphics card, loading and drawing dense streamlines can take a while. **Sparse** streamline density reduces the drawing workload. The fitted-mesh startup field represents the initial pressure projection for a steady inlet. Moving particles trace that field.

The editor sweeps the inlet bearing through one turn at constant speed and plots the predicted local speed in Yatush cell 261476, near the cabin entrance at (−0.375, −0.635, 3.365) m. Its unit-current responses come from the same fitted mesh as the viewer. The embedded volume opens at the recorded game current. Its inlet controls recompute the whole field.

```modelica,interactive
model CabinCurrent "Sweep the incident direction past a fixed Yatush doorway probe"
  parameter Real inletSpeed = 0.204 "Incident current [m/s]";
  Real bearing(start=78.69, fixed=true) "Direction of travel clockwise from north [deg]";
  constant Real east[3] = {0.7399690,-0.0439636,-0.0216626};
  constant Real north[3] = {0.1550913,0.9614259,-0.2017019};
  Real velocity[3] "East, north and up velocity at the probe [m/s]";
  Real localSpeed "Speed at the cabin entrance [m/s]";
equation
  der(bearing) = 6;
  velocity = inletSpeed*(sin(bearing*3.14159265359/180)*east
                       + cos(bearing*3.14159265359/180)*north);
  localSpeed = sqrt(velocity*velocity);
  annotation(experiment(StopTime=60, Interval=0.5));
end CabinCurrent;
```

```js,rumoca-viz
api.plotSeries(["localSpeed"]);
const viewer = document.createElement("iframe");
viewer.title = "Interactive shipwreck CFD solver";
viewer.allowFullscreen = true;
viewer.style.cssText = "display:block;width:100%;height:76vh;min-height:400px;border:0";
// The solver page /sim publishes on this site. Served from here, it is isolated with this page, so it loads where
// another site's page would be refused.
viewer.src = new URL("../../sim/wreck-volume.html", location.href).href;
container.appendChild(viewer);
```


[Open the wreck solver at full size](../../sim/wreck-volume.html).
