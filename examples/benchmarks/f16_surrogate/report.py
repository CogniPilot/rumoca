"""Check matched-solver accuracy and report the measured replay rates."""
import json
from pathlib import Path
import re
from statistics import median


def replay(name):
    log = Path(name + ".log").read_text()
    rates = [float(r) for r in re.findall(r"\(([\d.]+)x\)", log)]
    if len(rates) != 7 or min(rates) <= 0:
        raise RuntimeError(f"Incomplete timing series for {name}")
    print(f"{name:<12} {median(rates):8.1f}x median   {min(rates):8.1f}x to {max(rates):8.1f}x")
    return median(rates)


def compare(name):
    cases = json.loads(Path(name + ".json").read_text())
    if len(cases) != 7:
        raise RuntimeError("Expected seven flight cases")
    return {key: max(case[key]["max"] for case in cases.values())
            for key in next(iter(cases.values()))}


if __name__ == "__main__":
    references = ["adaptive", "interactive", "matched"]
    worst = {name: compare(name) for name in references}
    print("Largest absolute difference across the seven 20 s passages")
    print(f"{'quantity':16}", *[f"{key:>14}" for key in references])
    for key in worst["adaptive"]:
        print(f"{key:16}", *[f"{worst[name][key]:14.6g}" for name in references])
    rates = {name: replay(name) for name in references + ["controlled"]}
    if max(worst["matched"].values()) > 1e-4:
        raise RuntimeError("Matched integration diverged from the reference")
    if rates["controlled"] < 100:
        raise RuntimeError("Isolated surrogate missed the 100x target")
