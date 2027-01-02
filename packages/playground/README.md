# See a bouncing ball in the Playground

Open the [Playground](https://cognipilot.github.io/rumoca/) in a browser with WebAssembly enabled.
The example needs no local compiler or extra Modelica library.

1. Expand **Project**. If you have work to keep, choose **Save ZIP** first.
   **Examples** replaces the current workspace. **Open ZIP** restores a saved workspace.
2. Choose **Examples** and open [Ball.mo](../../examples/models/Ball.mo) if it is not already active.
   Wait for the live checks to finish. This file contains a single model, `Ball`.
3. With the model file active, press **Ctrl+Shift+P** (**Cmd+Shift+P** on macOS).
   Choose **Simulate: Run Selected Model**. Check **Output** for the result path
   or a simulation summary. If no model is selected, return to **Ball.mo** and run
   **Compile: Run Live Checks Now** from the same menu before trying again.

## What to look for

Read `x` as height in metres, `v` as upward velocity in metres per second and
`g = 9.81` as gravitational acceleration in metres per second squared.
These units are an interpretation of the example. The file declares plain `Real` variables.

The equations hold simultaneously. `der(x) = v` relates the rate of change of
height to velocity, and `der(v) = -g` gives constant downward acceleration.
Starting at 10 m with an upward velocity of 1 m/s, the ball briefly rises.
Before impact its height at time `t` in seconds is `10 + t - 4.905 t²` metres.
Look for the first bounce near 1.53 s. The event resets velocity to
`-0.8*pre(v)`, so the ball leaves the ground at 80% of its incoming speed.

## Check the first bounce in a CSV

With the [CLI installed](../../README.md#quick-start), run this from the repository root.
It uses the same model file with an explicit three-second end time.

```sh
rumoca sim examples/models/Ball.mo --model Ball --t-end 3 -o Ball.csv
```

Open `Ball.csv` and compare the `time`, `x` and `v` columns. At 1 s the
expected height is about 6.10 m and the velocity about −8.81 m/s.
Use nearby samples if the output grid skips 1 s. At impact, velocity changes
from negative to positive while the height is close to zero.
