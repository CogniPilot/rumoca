# Compute identification experiment

The primary endpoint is time lost to the scheduler's choice on new shapes.
The secondary endpoint is accuracy in nanoseconds. These probes exercise
one strided map with an adjustable dependency chain. They cannot establish
performance on a solver, a training run, or arbitrary GPU kernels.

## Design

Compile a single Modelica chain with separate binary32 multiply and add.
Time each legal mapping on the same device and inputs. Verify finite,
bit-identical results for every mapping before timing. Run two or more
independent acquisitions, keeping the GPU free from other compute jobs.
Publish the device limits, precision, generated kernel resources, toolchain,
sample order, launch count per interval and clock trace. Include all intervals
from completed, valid runs. In each acquisition use the median of 11 CUDA
event intervals per layout divided by the launch count. A graph interval
includes serialization between repeated launches of that kernel. Exclude
host work, allocation and transfers.

Assign **whole** (groups, points, depth) workloads to sets in this order.
All depths, launch geometries and repetitions of a given shape stay together.

1. Test if the group count is 7 or 8192, or the point count is 35 or 129.
2. Otherwise validate if there are 257 groups or 31 points.
3. Fit on the remainder.

This gives 112 fit, 48 validation and 120 test cases per acquisition.
Use the first acquisition's fit portion for coefficient estimation, validation
for model selection, and keep test timings sealed until the decision rule is
fixed. Report transfer to repeat acquisitions with the original coefficients.
Keep a separate solver check to test transfer across kernel families.

## Comparisons

Compare the raw resource model, calibrated parametric model, single hidden
layer regressor and resource model with a learned residual. Use the same
timings and candidate set. The fixed control is the single mapping with the
lowest geometric mean slowdown across **fit** workloads. Break equal
scores in candidate order. For each workload divide the measured time of
the chosen mapping by the best measured time among eligible mappings.
Report geometric mean, median, 95th percentile and worst slowdown, plus
absolute percentage errors across all layouts. Measure fitting and scoring
cost separately. Prefer the lowest validation geometric mean slowdown.
A repeated run estimates sensitivity to clock drift and measurement noise.
It does not increase the number of independent workloads.
