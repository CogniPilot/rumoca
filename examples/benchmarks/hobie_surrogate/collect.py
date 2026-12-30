"""Collect complete, reset-separated passages from the reference session."""

import argparse
from concurrent.futures import ProcessPoolExecutor
from contextlib import ExitStack
from hashlib import sha256
from pathlib import Path
import time

import numpy as np

from columns import COMMANDS, OBSERVED, STEP
from maneuvers import passage
from session import SessionError, serve


def replay(request, commands, observed=OBSERVED):
    def snapshot(i):
        result = request("values", names=observed)
        if abs(result["time"] - i * STEP) > 1e-6:
            raise ValueError("Session clock drift")
        values = np.array(result["values"], dtype=float)
        if not np.isfinite(values).all():
            raise ValueError([name for name, v in zip(observed, values) if not np.isfinite(v)])
        return values

    states = [snapshot(0)]
    for i, row in enumerate(commands):
        request("set_inputs", inputs=list(zip(COMMANDS, row.tolist(), strict=True)))
        request("step", dt=STEP)
        states.append(snapshot(i + 1))
    return np.stack(states)


def collect(args, seeds, digest):
    failures = []
    with ExitStack() as sessions:
        request = first = None
        for seed in seeds:
            dest = args.data / f"{seed:06d}.npz"
            if dest.exists():
                with np.load(dest) as old:
                    if (old["teacher"] != digest or old["method"] != args.method
                            or len(old["commands"]) != round(args.seconds / STEP)
                            or not np.array_equal(old["names"], OBSERVED)
                            or not np.array_equal(old["inputs"], COMMANDS)):
                        raise ValueError(f"Different data already in {dest}")
                continue
            if request is None:
                request = sessions.enter_context(serve(args.compiler, args.session))
            else:
                request("reset")
            commands = passage(seed, args.seconds, args.method)
            start = time.perf_counter()
            try:
                states = replay(request, commands)
            except SessionError as error:
                np.savez_compressed(dest.with_suffix(".rejected.npz"), teacher=digest,
                                    method=args.method, seed=seed, dt=STEP,
                                    inputs=COMMANDS, commands=commands)
                dest.with_suffix(".error").write_text(str(error) + "\n")
                if not args.continue_after_error:
                    raise
                sessions.close()
                request = None
                failures.append(seed)
                print(f"rejected {seed} {error}", flush=True)
                continue
            if first is None:
                first = states[0]
            np.testing.assert_allclose(first, states[0], atol=1e-8)
            temp = dest.with_suffix(".tmp.npz")
            np.savez_compressed(temp, teacher=digest, method=args.method, seed=seed,
                                dt=STEP, inputs=COMMANDS, names=OBSERVED,
                                commands=commands, states=states.astype("f"))
            temp.replace(dest)
            dest.with_suffix(".error").unlink(missing_ok=True)
            dest.with_suffix(".rejected.npz").unlink(missing_ok=True)
            elapsed = time.perf_counter() - start
            print(f"{dest.name} {elapsed:.1f}s {args.seconds / elapsed:.2f}x "
                  f"peak {states[:, 0].max():.2f} m/s", flush=True)

    return failures


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("compiler", type=Path)
    parser.add_argument("session", type=Path)
    parser.add_argument("data", type=Path)
    parser.add_argument("--jobs", type=int, default=1)
    parser.add_argument("--start", type=int, default=0)
    parser.add_argument("--count", type=int, default=32)
    parser.add_argument("--continue-after-error", action="store_true")
    parser.add_argument("--method", type=int, choices=(0, 1, 2), default=0)
    parser.add_argument("--seconds", type=float, default=60)
    args = parser.parse_args()
    args.data.mkdir(parents=True, exist_ok=True)
    digest = sha256(args.session.read_bytes()).hexdigest()
    seeds = range(args.start, args.start + args.count)
    with ProcessPoolExecutor(max_workers=args.jobs) as pool:
        jobs = [pool.submit(collect, args, seeds[i::args.jobs], digest)
                for i in range(min(args.jobs, len(seeds)))]
        failures = [seed for job in jobs for seed in job.result()]
    if failures:
        raise SystemExit(f"Excluded incomplete runs {sorted(failures)}")


if __name__ == "__main__":
    main()
