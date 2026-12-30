# Choose hardware settings for a simulation

A laptop can have enough CPU time to step a vehicle and still miss its
frame budget while drawing the world. Rumoca Lab separates those two
questions. A hardware profile estimates the cost of supported calculations.
A scene check measures the simulation and the display running together.

## Try it in Rumoca Lab

1. Select **Configure hardware**. Keep the window visible and let the
   measurements finish. If you usually run on battery power or share the
   GPU with another application, measure under those conditions too.
2. Open **Technical details** to check the processor, graphics adapter,
   memory measurements and transfers. A browser can conceal the adapter name
   or expose only one GPU. A missing measurement means the corresponding
   task is unavailable to the planner.
3. Choose a world, vehicle and seats. Use **Precompiled** for the usual
   startup. **Optimize hardware** takes longer. It loads the checked model,
   prices the supported operations for the profiled device and reuses a
   prepared program when available. Choose a target of 30, 60 or 120 FPS.
4. Run the scene at real time. In the browser, open **Graphics and
   performance** to see coverage and frame timing. In the desktop launcher,
   use **Test scene** to compare graphics quality settings.

For example, choose Purdue University Airport, the F-16 and Runway 10.
A local two-on-two match can have four simulations, three AI controllers,
radio speech and one cockpit. A network client simulating just its own
aircraft has different costs. Test with the displays and audio you plan to use.

The browser executes the flight model in WebAssembly on the CPU. The native
host also runs the simulation on the CPU. A proposed GPU placement describes
what the scheduler would choose for a supported implementation. It does not
move a solver to the GPU or change its precision. The renderer can use the
GPU independently.

### How a local formation runs

Each aircraft in a local match has a dedicated worker. Every 16 batches,
the coordinator uses recent request and reply times to plan the next
dispatch order. The browser can process replies as they arrive. It sends
longer jobs first when that shortens the predicted wait for the final reply.

The native coordinator also decides which pipe to read first. With four
active aircraft it compares all 24 dispatch orders, including the time
needed to decode replies while other aircraft are still solving. It rotates
the first read during warmup and repeats that measurement if the observed
delay consistently exceeds the prediction. Larger groups compare roster
order and longest job first, with reads ordered by expected completion.

Both hosts apply the results in the original seat order. Changing the
schedule preserves the integration step, control inputs and simulation
clock. Faster worker completion helps when the simulation is waiting for
a reply. Frame rate can still be limited by rendering.

## Use the command line

Install the matching Lab helper alongside the Rumoca CLI. From a source checkout
you can install just the headless helper.

```bash
cargo install --locked --path crates/rumoca-lab --no-default-features --features hardware --bin rumoca-lab
rumoca sim hardware --save-profile machine.json
rumoca sim hardware examples/models/SympyDecay.mo --model SympyDecay --profile machine.json --json
rumoca sim examples/models/SympyDecay.mo --model SympyDecay --profile machine.json --t-end 1
```

The headless survey measures the host CPU. To include graphics compute and
transfer measurements, export a profile from Lab and pass its path to
`--profile`. Keep browser and native profiles separate. The same processor
can have very different timings under WebAssembly and native code. The
profile contains hardware information and measured timings. Review it before
sharing it. Keep machine-specific profiles out of source control.

Use `--lab PATH` to select a particular helper. For a model query,
`--block derivative` selects the derivative expression block. Use `--instances 4` for four
independent copies of a calculation.
This counts work and data. It cannot predict the frame rate of a match.
`--estimate-bits 32` explores a different precision without changing the model.

### Price a part of a calculation

First run the query for the whole block and read the node numbers in its
report. Then tell the scheduler which results you need and where their
consumers are. It works backward from those results and compares the
available implementations at each producer.

| Option | Meaning |
| --- | --- |
| `--node N` | Deliver result N to the CPU. |
| `--gpu-node N` | Deliver result N to a GPU consumer. |
| `--input-node N` | Value N is already in CPU memory. Stop tracing its dependencies. |
| `--gpu-input-node N` | Value N is already in GPU memory. Stop tracing its dependencies. |

These options describe the boundary of the calculation. A GPU consumer
can receive a CPU result by transfer. To request the same result on both
devices, use both output options with the same node number. The planner
counts the computation once and shares a copy across consumers on the
same device. Each input can have one starting location. Without an output
selection the entire block returns to the CPU.

For a sequence of multiplies and adds with constant coefficients, the
planner also compares measured groups of different lengths and separate
operations. The grouped version requires the same arithmetic order and
no outside use of the intermediate values. With `--json`, inspect
`prediction.destinations` alongside `prediction.outputs` and
`prediction.deterministic.selected.steps` for the chosen kernels and copies.
The search has a transition budget. If it runs out, the placement remains
unavailable. Selecting a smaller expression can reduce the search.

### Compare precision

To have the scheduler compare arithmetic widths, specify a minimum instead.

```bash
rumoca sim hardware examples/models/SympyDecay.mo --model SympyDecay --profile machine.json --min-bits 32
```

With `--min-bits 32`, the scheduler compares 32-bit and 64-bit projections of
the same checked block with ordered reductions. It counts transfers at each
width and breaks cost ties in favor of the wider format. With `--min-bits 64`,
only the 64-bit projection is eligible. A missing price excludes that
placement. The command reports the fastest fully priced estimate. It does
not certify numerical accuracy or switch the live solver to a different
precision. For example, WebGPU can measure 32-bit arithmetic while a model
may require exact integers beyond that format's range. Native hardware with
double-precision shader support can also measure 64-bit operations.

A profile can be reused for other models on the same machine. Calibration is
opt-in. In CI, a job can create one profile in runner-local temporary storage
and pass its path to several commands. Recalibrate after changing the runner,
runtime, drivers or power settings.

## Read the results

- **Coverage** counts supported work nodes. If an expression, data transfer
  or precision lacks a compatible measurement, the planner withholds the
  affected total. No estimate is different from zero cost.
- **Suggested deployment** includes the cost of moving data between devices.
  A transfer back to the CPU can outweigh the savings from a faster kernel.
  An estimate with one dispatch per graph operation can be much slower
  than a fused kernel. The estimate also omits solver bookkeeping,
  compiled call overhead and data staging within a device. Compare the
  estimate with the measured block before relying on it.
  An ordered reduction, fixed tree and atomic implementation have different
  rounding and repeatability constraints. Only use alternatives that the
  model permits.
- **Measured** uses warmed observations of the same calculation. During a
  profiled direct run, look for `hardware-check` on standard error. A warning
  requires at least five measurements and at least 80% of them more than
  25% off in the same direction. A coarse timer or a combined solver callback
  can prevent an isolated comparison. A persistent mismatch after recalibration
  can indicate missing execution costs in the model.
- **95th percentile** describes the slow end of measured frame intervals.
  At 60 FPS the budget is about 16.7 ms per frame. At 120 FPS it is 8.33 ms.
  Also check that simulated time advances near 1×. The presentation rate,
  rate of newly displayed states and solver step frequency can all differ.

Lab times arithmetic, memory access at several working-set sizes, matrix
products, kernel launches and data movement. It can fit an operation's setup
and throughput, then train a small neural correction on the remaining error.
It checks candidate fits on withheld sizes before selecting a curve. An
exactly measured size uses its observed median. A favorable fit on one device
or operation does not guarantee an improvement on others.

See [Calibrate a CPU or GPU](../codegen/compute-identification.md) for the
lower-level experiments and launch-layout models.
