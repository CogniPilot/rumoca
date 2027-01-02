# Driving a Session over stdio

A controller can run Rumoca as a child process, send inputs, advance
time and read the results over standard input and output. This needs
no viewer or network listener. Save the [plant below](#closed-loop-with-an-external-controller)
as `Plant.mo` first. The following command prints a greeting and waits
for input. Send `{"command":"close"}` on its own line to exit.

```bash
rumoca sim --serve-stdio Plant.mo -m Plant --input u=0
```

`--solver`, `--atol`, `--rtol`, `--dt`, and `--t-end` have their batch meaning
(`--t-end` is only the initial horizon; the session extends it on demand).
Initialization reads every input before the controller has written one, so an
input without a default binding needs `--input NAME=VALUE` (repeatable);
otherwise startup fails with `[EX002]`.
`--serve-stdio` cannot be combined with `--config`, `--inspect`, or `--output`.
`--input` belongs to `--serve-stdio`: a batch run has no input channel, so
`--input` without `--serve-stdio`, or with any of those three flags, is a usage
error. A name the model does not declare as an input is refused with `[EX003]`.

## Protocol

The controller writes one JSON command per line to the child's stdin and reads
one JSON event per line from its stdout. Each command is answered by exactly one
event, in order. Stdout carries only protocol events; compiler and solver
diagnostics go to stderr.

On startup the child writes a `hello` event with the protocol version and a
receipt of the execution engine the session selected:

```json
{"event":"hello","protocol_version":1,"engine":{"engine":"cranelift","refusal":null,"declined":[]}}
```

`engine.engine` is `interpreter`, `cranelift`, or `wasm_program`. `refusal` is
`null` unless compiled execution was refused for a request that allowed it, in
which case it is `no_continuous_states` or `external_tables` and the engine is
`interpreter`. `declined` lists each kind of program the selected backend
refused to compile, with its reason and a count; those programs run in the
interpreter. Compilation is lazy, so `declined` reflects the session at the time
the receipt is read.

### Commands

| Command | Fields | Reply |
|---|---|---|
| `hello` | `protocol_version` | `hello`, or an `EX010` error and exit status 72 when the version is not supported |
| `set_input` | `name`, `value` | `ok` |
| `set_inputs` | `inputs`: `[["name", value], ...]` | `ok` |
| `step` | `dt` (seconds, finite, nonnegative) | `ok` |
| `advance_to` | `time` (absolute seconds, finite) | `ok` |
| `get` | `name` | `value` |
| `state` | none | `state` |
| `values` | `names`: `["name", ...]` | `values` |
| `reset` | `time` (optional, default `0`) | `ok` |
| `input_names` | none | `input_names` |
| `variable_names` | none | `variable_names` |
| `close` | none | `closed`, then exit status 0 |

An input takes effect on the next advance. `set_inputs` applies a whole frame
atomically and restarts the integrator history once for the frame, so write
coupled signals with one `set_inputs` rather than several `set_input` commands.
Writing a value that is bit-identical to the current input does not restart the
integrator at all.

### Events

| Event | Fields |
|---|---|
| `hello` | `protocol_version` |
| `ok` | `time`: the session time after the command |
| `value` | `name`, `time`, `value` (`null` when `name` is not a variable) |
| `state` | `time`, `values`: every variable by name |
| `values` | `time`, `values`: the requested variables in request order (`null` for a name that is not a variable) |
| `input_names`, `variable_names` | `names` |
| `closed` | `time` |
| `error` | `code`, `message` |

JSON has no representation for NaN or infinity; a non-finite value is written as
`null`.

### Errors

A rejected or failed command is answered with an `error` event and the session
stays usable. `code` is a stable diagnostic code:

| Code | Meaning |
|---|---|
| `EX001` | The solver or the session refused the operation (for example an unknown input name, or an integration failure) |
| `EX002` | The model could not be prepared for execution (for example an input without a default when a value is needed) |
| `EX003` | An initial input or override was rejected |
| `EX010` | Unsupported protocol version |
| `EX011` | The line was not a valid command: not JSON, not UTF-8, an unknown command, or longer than 16 MiB (the line is skipped and the session continues) |
| `EX012` | An argument was outside its domain (non-finite or negative time) |

### Exit status

| Status | Meaning |
|---|---|
| `0` | The controller sent `close` |
| `71` | The controller closed stdin or stdout without sending `close` |
| `72` | The controller declared an unsupported protocol version |
| nonzero | The model failed to compile or the session could not be created; the diagnostic is on stderr |

## Example

```text
-> {"command":"set_input","name":"u","value":1.0}
<- {"event":"ok","time":0.0}
-> {"command":"step","dt":0.001}
<- {"event":"ok","time":0.001}
-> {"command":"state"}
<- {"event":"state","time":0.001,"values":{"u":1.0,"y":0.003996}}
-> {"command":"close"}
<- {"event":"closed","time":0.001}
```

### Closed loop with an external controller

Save this as `Plant.mo`. For the controller, use Python 3.7 or later
with `rumoca` on your path. No third-party Python packages are needed.

```modelica
model Plant
  input Real u;
  Real y(start = 0, fixed = true);
equation
  der(y) = -2 * y + 4 * u;
end Plant;
```

Save the script below as `controller.py` and run `python3 controller.py`
from the same directory. A proportional controller
`u = 0.8*(setpoint - y)` that lives in the controlling process closes the loop
through `get`, `set_input`, and `step`:

```python
import json, subprocess

child = subprocess.Popen(
    ["rumoca", "sim", "--serve-stdio", "Plant.mo", "-m", "Plant", "--input", "u=0"],
    stdin=subprocess.PIPE, stdout=subprocess.PIPE, text=True,
)
assert json.loads(child.stdout.readline())["event"] == "hello"

def call(**command):
    child.stdin.write(json.dumps(command) + "\n")
    child.stdin.flush()
    return json.loads(child.stdout.readline())

setpoint, dt = 1.0, 0.1
for _ in range(10):
    y = call(command="get", name="y")["value"]
    call(command="set_input", name="u", value=0.8 * (setpoint - y))
    call(command="step", dt=dt)
print(call(command="get", name="y")["value"])  # 0.6143..., approaching 8/13
call(command="close")
```

Expect about **0.6143** after ten steps of 0.1 s each. With input held
constant during a step, the exact update is
`y_next = exp(-0.2) y + 2 (1 - exp(-0.2)) u`.
Substituting the controller law gives a steady value of `8/13`. The
proportional controller needs a nonzero error to sustain a nonzero input.
