"""Accounting for one Cortex-M7 step ELF and its host timing trace."""

import hashlib
import math
import re
import statistics
from collections import Counter
from pathlib import Path


def distribution(samples):
    if not samples or not all(math.isfinite(value) and value > 0 for value in samples):
        raise ValueError("invalid host measurements")
    ordered = sorted(samples)
    return {
        "min": ordered[0],
        "median": statistics.median(ordered),
        "p95": ordered[math.ceil(0.95 * len(ordered)) - 1],
        "max": ordered[-1],
    }


def timings(lines, expected):
    fault, *steps = [line.split() for line in lines]
    if len(fault) != 3 or fault[0] != "nan" or len(steps) != expected:
        raise ValueError("missing fault probe or timing observations")
    wall, cpu = zip(*steps, strict=True)
    return {
        "nan_probe": {"status": int(fault[1]), "nonfinite_outputs": int(fault[2])},
        "timed_steps": len(steps),
        "wall_ns": distribution(list(map(float, wall))),
        "cpu_ns": distribution(list(map(float, cpu))),
    }


def sections(listing, totals):
    # GNU size -A reports non-loadable debug sections too. Reconcile by
    # subtracting code and read-only data from Berkeley text.
    rows = {
        fields[0]: int(fields[1])
        for line in listing.splitlines()
        if len(fields := line.split()) == 3 and fields[0].startswith(".")
    }
    code = rows[".text"]
    rodata = rows.get(".rodata", 0)
    other = totals["text"] - code - rodata
    if other < 0 or code <= 0:
        raise ValueError("inconsistent linked flash section sizes")
    return {
        "code": code,
        "rodata": rodata,
        "other_readonly": other,
        "initialized_data_image": totals["data"],
    }


def check_link_map(listing, entry, parts):
    # GNU ld lists the discarded input sections ahead of the output map.
    _, marker, body = listing.partition("Linker script and memory map")
    if not marker or not re.search(
        rf"^\s*0x[0-9a-f]+\s+{re.escape(entry)}\s*$", body, re.MULTILINE
    ):
        raise ValueError(f"missing step symbol in link map: {entry}")
    sizes = {
        name: int(size, 16)
        for name, size in re.findall(
            r"^\.(text|rodata)\s+0x[0-9a-f]+\s+(0x[0-9a-f]+)\b", body, re.MULTILINE
        )
    }
    if sizes.get("text") != parts["code"] or sizes.get("rodata", 0) != parts["rodata"]:
        raise ValueError("step map and ELF section sizes disagree")


def frames(objects):
    # .su covers compiled functions, even if --gc-sections drops them.
    records = []
    for obj in objects:
        for line in Path(obj).with_suffix(".su").read_text().splitlines():
            location, count, classification = line.rsplit("\t", 2)
            records.append(
                {
                    "object": str(obj),
                    "function": location,
                    "bytes": int(count),
                    "classification": classification,
                }
            )
    if not records:
        raise ValueError("missing compiler stack usage records")
    return records


# Reviewed Arm GNU 15.2.Rel1 routines for this exact target and link.
# memcpy and f2ulz are leaves without stack writes. memset saves r4,r5,lr.
# f2lz saves r3,lr on the negative path and calls or tail-branches to f2ulz.
# Two reviewed alignments of f2lz. The shorter one drops four padding bytes
# before f2ulz. Only the b.w and bl displacements change. Pin both byte strings
# and check both branch targets, even when the encoded offsets are unchanged.
F2LZ_SHORT = "df24a88ae6fdae298d67a9c4368deea7259d22f08588f4dabcee2a06520ba69f"
HELPERS = {
    "memcpy": ("d09f85e38cb57c7a548cec026e290a50b228d5c561f40fe2644fcc79b805085b", 0),
    "memset": ("ac1981bca8e49a8ed5ea013e3e19836da3a23f1ba4854e410231706c176f78bc", 12),
    "__aeabi_f2lz": (
        "a8ebcc133f146bce2e7d6bff215bcc9d9617da1c5089cfb64497f17b152268fa",
        8,
    ),
    "__aeabi_f2ulz": (
        "3f3bd95164f60a58f28908e2796ecdd45db8ec4097bb959cb008f38c9bb978d5",
        0,
    ),
}


def helper_frame(name, listing):
    if name not in HELPERS or f"<{name}>:" not in listing:
        return None
    expected, frame = HELPERS[name]
    codes = [
        line.split("\t")[1].strip() for line in listing.splitlines() if "\t" in line
    ]
    digest = hashlib.sha256("\n".join(codes).encode()).hexdigest()
    if name == "__aeabi_f2lz":
        destinations = re.findall(
            r"\b(?:b\.w|bl)\s+([0-9a-f]+) <__aeabi_f2ulz>", listing
        )
        if len(destinations) != 2 or destinations[0] != destinations[1]:
            return None
        return frame if digest in (expected, F2LZ_SHORT) else None
    return frame if digest == expected else None


def external_symbols(listing):
    provided, used = set(), set()
    for line in listing.splitlines():
        fields = line.split()
        if len(fields) >= 2 and fields[-2] in ("U", "w", "v"):
            used.add(fields[-1])
        elif len(fields) >= 3:
            provided.add(fields[-1])
    return sorted(used - provided)


def stack_analysis(run, arm, objects, symbols):
    records = frames(objects)
    imported = external_symbols(run(arm / "arm-none-eabi-nm", "-g", *objects))
    unknown = []
    reviewed = {}
    helpers = set(imported)
    if "__aeabi_f2lz" in helpers:
        helpers.add("__aeabi_f2ulz")
    for name in sorted(helpers):
        listing = run(
            arm / "arm-none-eabi-objdump",
            "--disassemble-zeroes",
            "--disassemble=" + name,
            "step.elf",
        )
        frame = helper_frame(name, listing)
        if frame is None:
            unknown.append(name)
        else:
            reviewed[name] = frame
            Path(f"{name}.asm").write_text(listing)
    maximum = max(records, key=lambda frame: frame["bytes"])
    static = all(frame["classification"] == "static" for frame in records)
    total = sum(frame["bytes"] for frame in records) + sum(reviewed.values())
    bound = total if static and not unknown else None
    return {
        "largest_compiler_frame_bytes": maximum["bytes"],
        "largest_compiler_frame": maximum,
        "frame_scope": "All compiled implementation units before section garbage collection",
        "stack_bound_bytes": bound,
        "bound_basis": "Sum all .su and reviewed helper frames once. Assumes complete GCC records, no recursion, reentry, interrupts or caller frames.",
        "external_functions_or_data": imported,
        "reviewed_helper_frames_bytes": reviewed,
        "uncovered_externals": unknown,
        "only_static_frames": static,
        "stack_watermark_bytes": None,
        "peak_stack_bytes": None,
        "linked_allocation_symbols": sorted(
            name
            for name in symbols
            if re.match(
                r"^(_*(malloc|calloc|realloc|aligned_alloc|free|sbrk)(_|$)|_Z(nw|na|dl|da))",
                name,
            )
        ),
    }


def discarded_frames(records, listing, symbols, tables):
    """Prove removal only for unique, whole, strong C function sections."""
    if not symbols or listing.count("Discarded input sections") != 1:
        return []
    discarded, marker, rest = listing.partition("Memory Configuration")
    if not marker or rest.count("Linker script and memory map") != 1:
        return []
    discarded = discarded.partition("Discarded input sections")[2]
    dropped = Counter(
        (obj, name, int(size, 16))
        for name, size, obj in re.findall(
            r"^ +\.text\.(\w+)\s+0x0+\s+0x([0-9a-f]+)\s+(\S+) *$",
            discarded,
            re.MULTILINE,
        )
    )
    definitions = Counter(
        (obj, name, int(size, 16))
        for obj, table in tables.items()
        for name, size in re.findall(
            r"^0+ +g +F +\.text\.(\w+)\s+([0-9a-f]+) +\1 *$", table, re.MULTILINE
        )
    )
    # Local symbols and clones remain charged. GCC may omit a numeric suffix
    # from the .su name, so a failed symbol lookup alone proves nothing.
    live = {name.split(".")[0] for name in symbols}
    names = [frame["function"].rsplit(":", 1)[-1] for frame in records]
    counts = Counter(name.split(".")[0] for name in names)
    definition_counts = Counter(name for _, name, _ in definitions.elements())
    excluded = []
    for frame, name in zip(records, names, strict=True):
        if not re.fullmatch(r".+\.c:\d+:\d+:[A-Za-z_]\w*", frame["function"]):
            continue
        if counts[name] != 1 or definition_counts[name] != 1:
            continue
        if name in live or f".text.{name}" in rest:
            continue
        matches = [key for key in dropped if key[1] == name]
        if len(matches) != 1:
            continue
        key = matches[0]
        if (
            key[0] == frame["object"]
            and key[2] > 0
            and definitions[key] == dropped[key] == 1
        ):
            excluded.append(
                frame | {"section": ".text." + name, "section_bytes": key[2]}
            )
    return excluded


def linked_step_stack(run, arm, objects, symbols, stack):
    """Tighten the all-frame bound for the GC-linked entry; never drop imports."""
    total = stack["stack_bound_bytes"]
    result = stack | {
        "all_compiled_stack_bound_bytes": total,
        "linked_stack_bound_bytes": total,
        "discarded_compiler_frames": [],
    }
    if total is None:
        return result
    records = frames(objects)
    helpers = sum(stack["reviewed_helper_frames_bytes"].values())
    if (
        any(f["bytes"] < 0 or f["classification"] != "static" for f in records)
        or sum(f["bytes"] for f in records) + helpers != total
    ):
        raise ValueError("inconsistent compiler stack records")
    tables = {
        str(obj): run(arm / "arm-none-eabi-objdump", "-t", obj) for obj in objects
    }
    exclusions = discarded_frames(
        records, Path("step.map").read_text(), symbols, tables
    )
    if exclusions:
        bound = total - sum(frame["bytes"] for frame in exclusions)
        result.update(
            discarded_compiler_frames=exclusions,
            stack_bound_bytes=bound,
            linked_stack_bound_bytes=bound,
            bound_basis=stack["bound_basis"]
            + " Subtract only object-matched, linker-discarded sections absent from the step ELF.",
        )
    return result


def ram_usage(storage, linked, bound):
    # All instance buffers are caller-owned and are absent from this ELF.
    nonstack = (
        sum(
            storage[k]
            for k in (
                "persistent_excluding_io_bytes",
                "io_bytes",
                "scratch_bytes",
                "pointer_table_bytes",
            )
        )
        + linked["data"]
        + linked["bss"]
    )
    return {
        "nonstack_ram_bytes": nonstack,
        "peak_ram_bound_bytes": nonstack + bound if bound is not None else None,
        "peak_ram_bytes": None,
    }


def summary(results):
    def value(x):
        return "-" if x is None else str(x)

    lines = [
        "Arm Cortex-M7 hard float, binary32 kernels, -Os. All storage in bytes.",
        "Kernel       flash    code  rodata  other  data   BSS  state    IO scratch   ptr  frame stack<=   RAM<=",
    ]
    for name, result in results.items():
        arm = result["arm"]
        ram, elf = arm["caller_storage"], arm["linked_step_bytes"]
        lines.append(
            f"{name:<11} {elf['flash']:6} {elf['code']:7} {elf['rodata']:7} {elf['other_readonly']:6} {elf['data']:5} "
            f"{elf['bss']:5} {ram['persistent_excluding_io_bytes']:6} {ram['io_bytes']:5} "
            f"{ram['scratch_bytes']:7} {ram['pointer_table_bytes']:5} {arm['largest_compiler_frame_bytes']:6} "
            f"{value(arm['stack_bound_bytes']):>7} {value(arm['peak_ram_bound_bytes']):>7}"
        )
    lines.extend(
        [
            "Flash includes other read-only metadata. State excludes I/O and scratch.",
            "Rumoca float-to-integer conversion can use binary64 inside libgcc.",
            "Frame is the maximum before linking. Bounds sum all static frames assuming no reentry, recursion or interrupts.",
            "Target runtime, stack watermark and measured peak RAM unavailable. A dash means no bound.",
            "Host ns per step. Min / median / p95 / max. Includes timer overhead.",
            "Kernel      Wall                             CPU                             differing f32  max abs error",
        ]
    )
    for name, result in results.items():
        host = result["host"]
        error = host["vs_rumoca"]
        wall, cpu = (
            "/".join(f"{v:.0f}" for v in host[k].values())
            for k in ("wall_ns", "cpu_ns")
        )
        lines.append(
            f"{name:<11} {wall:<32} {cpu:<32} {error['bit_mismatches']:13} {error['max_absolute_error']:14.4g}"
        )
    lines.extend(
        [
            "Primal outputs only. Fixture has no derivative channel.",
            "NaN injected at A[0][0]. A dash indicates no status channel.",
            "Kernel       status  nonfinite outputs   allocation symbols",
        ]
    )
    for name, result in results.items():
        probe = result["host"]["nan_probe"]
        allocators = result["arm"]["linked_allocation_symbols"]
        lines.append(
            f"{name:<11} {value(probe['status']):>7} {probe['nonfinite_outputs']:18}   {', '.join(allocators) or 'none'}"
        )
    return "\n".join(lines) + "\n"
