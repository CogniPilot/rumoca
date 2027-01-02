# Find a Modelica class and read its equations

The [catalog](https://cognipilot.github.io/rumoca/library/) groups selected models and components by tab.
For a function, package or other public declaration, go straight to the
[Modelica reference](https://cognipilot.github.io/rumoca/library/reference.html).
You can inspect the code in a browser without installing Rumoca.

## Follow a signal from samples to frequency bins

1. Select **main**, type `realForward` and press Enter. Check the path above the title.
   It should read [Rumoca.FFT.realForward](https://cognipilot.github.io/rumoca/library/reference.html?version=main&class=Rumoca.FFT.realForward).
   The dots separate the library, package and function.
2. Read **Declared interface**. The function takes real samples `u` and returns
   `xr` and `xi`, the real and imaginary parts of the discrete Fourier transform.
   Open **View Modelica source** for the [array sizes and checks](../../modelica/Rumoca/FFT/realForward.mo).
   The sample count `n` must be positive and even.
3. To interpret the outputs, take four dimensionless samples `{1, 0, -1, 0}`
   spaced 0.25 seconds apart. They describe one cycle of a 1 Hz cosine.
   The expected bins are 0, 1 and 2 Hz, with `xr = {0, 2, 0}` and `xi = {0, 0, 0}`.
   Modelica arrays start at 1, so bin 1 is at `xr[2]`. The spacing gives the
   frequencies in Hz and is external to the function.
4. Follow **complexForward** in the description to compare the full transform,
   or choose **FFT** in the path to see the other classes in the package.

## Check the transform with Rumoca

To evaluate the function outside the reference, use a [Rumoca CLI](../../README.md#quick-start)
with `--numerics` in `rumoca sim --help`. Save this as `Four.mo` in an empty directory.

```modelica
model Four
  Real u[4] = {1,0,-1,0};
  Real xr[3];
  Real xi[3];
equation
  (xr,xi) = Rumoca.FFT.realForward(u);
end Four;
```

Run this command in the same directory.

```sh
rumoca sim Four.mo --model Four --numerics --t-end 0 -o Four.csv
```

`--numerics` loads the library embedded in the CLI. Its version can differ
from the one you were reading. This model has only algebraic equations,
so one evaluation at time zero is enough. In the single data row, check
that `xr[2]` is 2 and the other five output values are zero to roundoff.

To explore a model that changes over time, try the [Playground walkthrough](../playground/README.md).

## Find the right source

- **Catalog** searches within the current tab and filters. All words must match,
  possibly in different places such as the name, tags and field names.
  Switching tabs starts a fresh search. Back, Forward and reload restore the
  search, available filters and sort order for that visit.
  For a class outside the catalog, use the reference.
- **Reference** searches for one continuous phrase, ignoring case. On **main**,
  try `forward DFT of a real`. Search covers the class path and short description
  and shows up to 30 results. Long documentation and source text are outside this search.
  For multiword package names, try `NeuralNetworks` or `LinearAlgebra` without spaces.
  Older tags start with a file index. Try the enclosing package for a nested class.
- **Version** keeps the requested class path. If it is unavailable, search again
  in that version. **Open full source file** links to the selected Git revision
  on the published site. A local preview opens the copy used for that preview.
- **Download library** links to a release ZIP. **Download Standard Pack** includes
  the matching library. Both links use the site build's workspace version and
  stay fixed when you switch reference versions. Check the displayed release
  number before downloading. A local preview can omit these links.

An **About** heading identifies documentation borrowed from a parent package.
For a class with its own example, open [evaluateDerivative](https://cognipilot.github.io/rumoca/library/reference.html?version=main&class=Rumoca.Polynomials.evaluateDerivative)
and compare it with the [declaration](../../modelica/Rumoca/Polynomials/evaluateDerivative.mo).
The default derivative order is zero, so the function evaluates the polynomial itself.
Check source for defaults, dimensions, units and inherited declarations that the
interface table may omit.
