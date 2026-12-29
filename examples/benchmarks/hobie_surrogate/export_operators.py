"""Write a competing pure Modelica predictor to a separate benchmark directory.

Keep the deck, physical actuator laws, kinematics, collision inputs, latent state
width and displayed outputs identical. Only replace the fitted maps. Prepare
the benchmark in a scratch Hobie16 directory. Only the alternative equations
and matrix declarations change in Surrogate. The fit lives in Resources/Weights.mat.
"""

import argparse
from pathlib import Path

import torch

from dynamics import Dynamics
from export import array, geometry, read, write
from operators import fit


def matrices(panel, motion, decoder):
    for name, value in Dynamics().named_buffers():
        yield array(name, value)
    for name, predictor in (("motion", motion.model), ("panel", decoder)):
        yield array(name + "Mean", predictor.center)
        if predictor.projection is not None:
            yield array(name + "Modes", predictor.projection.T)
        yield array(name + "Coefficients", predictor.weight.T)
        yield array(name + "Bias", predictor.bias)
    yield from geometry(panel)


def schema(source, tables):
    """Keep the asset reader, normalization and output shape declarations."""
    for name, stop in (("motion", "  end Dynamics;"), ("panel", "    parameter Real mainShape[")):
        start = source.index(f"    parameter Real {name}A[")
        end = source.index(stop, start)
        fields = []
        for key, data in tables.items():
            if key.startswith(name):
                rows, cols = data.reshape(len(data), -1).shape
                dims = f"{rows},{cols}"
                fields.append(f'    parameter Real {key}[{dims}]=readRealMatrix(path,"{key}",{dims});')
        source = source[:start] + "\n".join(fields) + "\n" + source[end:]
    return source


def fitted(name, modes, count):
    variables = f"  Real f[79],out[{count}];"
    parameters = "state[1:31]" if name == "motion" else "x"
    body = [f"  f:=features({parameters},field,u,scaling)-trained.{name}Mean[:,1];"]
    arg = "f"
    if modes:
        products = modes * (modes + 1) // 2
        variables += f"\n  Real z[{modes}],q[{products}];"
        body += [f"  z:=dense(f,trained.{name}Modes);", f"  for i in 1:{modes} loop",
                 "    z[i]:=max(-6,min(6,z[i]));", "  end for;"]
        start = 0
        for i in range(1, modes + 1):
            end = start + modes - i + 1
            body.append(f"  q[{start+1}:{end}]:=z[{i}]*z[{i}:{modes}];")
            start = end
        arg = "cat(1,f,q)"
    body.append(f"  out:=dense({arg},trained.{name}Coefficients,trained.{name}Bias[:,1]);")
    return variables + "\nalgorithm\n" + "\n".join(body) + "\n"


def function(source, modes, motion):
    # Use the same equations on each side of the predictor. Require the exact
    # interface to fail visibly if the simulator changes a state or output.
    prefix, sep, tail = source.partition("  Real f[79],")
    end = "  x:=state[4:31];" if motion else "  data[1:120]:="
    if not sep or tail.count(end) != 1:
        raise ValueError("Unexpected Modelica predictor interface")
    prefix += tail.split("algorithm\n", 1)[0].partition("\n")[2]
    suffix = end + tail.split(end)[1]
    if motion:
        suffix = suffix.replace("(dense(f,trained.residual)+out[1:24])", "out")
        suffix = suffix.replace("tanh(out[25:40])", "zeros(16)")
        if "residual" in suffix or "out[" in suffix:
            raise ValueError("Unexpected state update")
        return prefix + fitted("motion", modes, 24) + suffix
    return prefix + fitted("panel", modes, "s+95") + suffix


@torch.no_grad()
def export(args):
    motion, panel = read(args.motion), read(args.panel)
    if motion["teacher"] != panel["teacher"]:
        raise ValueError("Teacher mismatch")
    net, decoder = fit(motion, panel, args.data, args.modes, args.ridge)
    tables = dict(matrices(panel, net, decoder))
    files = {"Trained.mo": schema((args.source / "Trained.mo").read_text(), tables)}
    for name in ("advance.mo", "decode.mo"):
        files[name] = function((args.source / name).read_text(), args.modes, name == "advance.mo")
    args.destination.mkdir(parents=True, exist_ok=False)
    source = args.destination / "Surrogate"
    source.mkdir()
    for name, text in files.items():
        (source / name).write_text(text)
    resources = args.destination / "Resources"
    resources.mkdir()
    write(resources / "Weights.mat", tables)


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("motion", type=Path)
    parser.add_argument("panel", type=Path)
    parser.add_argument("source", type=Path)
    parser.add_argument("destination", type=Path)
    parser.add_argument("data", nargs="+", type=Path)
    parser.add_argument("--modes", type=int, default=0)
    parser.add_argument("--ridge", type=float, default=.001)
    config = parser.parse_args()
    torch.set_num_threads(1)
    export(config)
