"""Read whole passages and keep all samples from each maneuver in one split."""

from dataclasses import dataclass

import numpy as np

from columns import COMMANDS, OBSERVED, STEP


def split(seed):
    # Each block of 128 jobs contains 16 completely blind runs. Validation
    # comes earlier in the queue so early experiments can use the same split.
    n = seed % 128
    if 88 <= n < 104:
        return "test"
    if 6 <= n < 10 or 41 <= n < 47 or 109 <= n < 115:
        return "validation"
    return "train"


def select(names, keys):
    return [names.index(k) for k in keys.split()]


def columns(table, keys):
    return table[..., select(OBSERVED, keys)]


def series(table, name, *shape):
    start = OBSERVED.index(name + "[" + ",".join(["1"] * len(shape)) + "]")
    count = int(np.prod(shape))
    return table[..., start:start + count].reshape(*table.shape[:-1], *shape)


def plant(table, name, *shape):
    return series(table, "system.plant." + name, *shape)


@dataclass
class Passages:
    ids: list
    teacher: str
    commands: np.ndarray
    states: np.ndarray


def load(folders, part, limit=None, ids=None):
    selected = []
    for folder in folders:
        for path in folder.glob("[0-9]" * 6 + ".npz"):
            seed = int(path.stem)
            if split(seed) == part and (ids is None or seed in ids):
                selected.append((seed, path))
    selected.sort()
    if not selected:
        raise ValueError(f"No {part} data in {folders}")
    commands, states, seeds = [], [], []
    teacher = None
    for seed, path in selected[:limit]:
        with np.load(path, allow_pickle=False) as table:
            if teacher is None:
                teacher = str(table["teacher"])
            if (int(table["seed"]) != seed or seed in seeds or teacher != table["teacher"]
                    or float(table["dt"]) != STEP or not np.array_equal(table["names"], OBSERVED)
                    or not np.array_equal(table["inputs"], COMMANDS)):
                raise ValueError(f"Unexpected reference data in {path}")
            seeds.append(seed)
            commands.append(table["commands"].astype("f"))
            states.append(table["states"])
    if ids is not None and sorted(ids) != seeds:
        raise ValueError("The requested training set is incomplete")
    return Passages(seeds, teacher, np.stack(commands), np.stack(states))
