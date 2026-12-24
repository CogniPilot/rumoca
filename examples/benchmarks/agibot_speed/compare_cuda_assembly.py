"""Check machine-code parity against the cubins recorded by warp_deployment.py."""

import argparse
from collections import Counter
import hashlib
import json
from pathlib import Path
import re
import subprocess

from compare_cuda_graphs import compare as compare_graphs


SECTION = re.compile(
    r"^\s*\[\s*(\d+)\]\s+(\.text\.[^\s]+)\s+PROGBITS\s+[0-9a-fA-F]+\s+"
    r"([0-9a-fA-F]+)\s+([0-9a-fA-F]+)\s+\S+\s+\S*X",
    re.MULTILINE,
)
FUNCTION = re.compile(
    r"^\s*\d+:\s+([0-9a-fA-F]+)\s+(0x[0-9a-fA-F]+|\d+)\s+FUNC\s+\S+\s+\S+(?:\s+\[<other>:\s*[0-9a-fA-F]+\])?"
    r"\s+(\d+)\s+(\S+)\s*$",
    re.MULTILINE,
)


def executable_sections(path, readelf):
    return executable_image(path, readelf)[0]


def function_symbols(path, readelf):
    listing = subprocess.run([readelf, "-Ws", str(path)], text=True, capture_output=True, check=True).stdout
    return FUNCTION.findall(listing)


def executable_image(path, readelf):
    listing = subprocess.run([readelf, "-SW", str(path)], text=True, capture_output=True, check=True).stdout
    binary = path.read_bytes()
    sections = {}
    indices = {}
    # CUDA truncates long CUB template names in section headers.
    # The function symbol keeps its complete name and ELF section index.
    entry_names = {}
    for address, _, index, symbol in function_symbols(path, readelf):
        if int(address, 16) == 0:
            entry_names.setdefault(index, []).append(f".text.{symbol}")
    for index, name, offset, size in SECTION.findall(listing):
        full_names = [entry for entry in entry_names.get(index, ()) if entry.startswith(name)]
        if len(full_names) == 1:
            name = full_names[0]
        start, size = int(offset, 16), int(size, 16)
        data = binary[start:start + size]
        if name in sections or len(data) != size:
            raise ValueError(f"Invalid executable section {name} in {path}")
        sections[name] = data
        indices[index] = name
    if not sections:
        raise ValueError(f"No CUDA executable sections in {path}")
    return sections, indices


def executable_functions(path, readelf, sections, indices):
    functions = {}
    for address, length, index, symbol in function_symbols(path, readelf):
        section = indices.get(index)
        if section is None:
            continue
        start, size = int(address, 16), int(length, 16 if length.startswith("0x") else 10)
        code = sections[section][start:start + size]
        if not size or len(code) != size or symbol in functions:
            raise ValueError(f"Invalid executable function {symbol} in {path}")
        functions[symbol] = start, code
    return functions


def disassemble(path, entry, nvdisasm):
    raw = subprocess.run([nvdisasm, "-json", str(path)], text=True, capture_output=True, check=True).stdout
    metadata, functions = json.loads(raw)
    bodies = {item["function-name"]: item["sass-instructions"] for item in functions}
    body = bodies[entry]
    instructions = [instruction for item in functions for instruction in item["sass-instructions"]]
    return metadata, bodies, dict(
        **instruction_summary(instructions), entry_instructions=instruction_summary(body),
        helpers=[name for name in bodies if name != entry],
    )


def instruction_summary(instructions):
    opcodes = Counter(instruction["opcode"].split(".", 1)[0]
                      for instruction in instructions if "opcode" in instruction)
    return dict(instructions=sum(opcodes.values()), local_loads=opcodes["LDL"], local_stores=opcodes["STL"],
                calls=opcodes["CALL"])


def first_difference(left, right):
    for index, (a, b) in enumerate(zip(left, right)):
        if a != b:
            return index
    return min(len(left), len(right)) if len(left) != len(right) else None


def first_instruction(left, right):
    fields = ("predicate", "opcode", "operands")
    warp, rumoca = ([tuple(instruction.get(key, "") for key in fields)
                     for instruction in body if "opcode" in instruction] for body in (left, right))
    index = first_difference(warp, rumoca)
    if index is None:
        return None
    return dict(index=index, warp=warp[index:index + 1], rumoca=rumoca[index:index + 1])


def direct_calls(body):
    return [instruction.get("operands", "") for instruction in body
            if instruction.get("opcode", "").split(".", 1)[0] == "CALL"]


def local_call_offset(target, start, size):
    if not re.fullmatch(r"0x[0-9a-fA-F]+", target):
        return None
    offset = int(target, 16) - start
    return offset if 0 <= offset < size and offset % 16 == 0 else None


def compare_entry_calls(entry, candidate_entry, left, right, warp, rumoca):
    """Compare all directly reachable code, including renamed device functions."""
    pairs = [(entry, candidate_entry)]
    seen = set()
    evidence = []
    unresolved = []
    while pairs:
        a, b = pairs.pop()
        if (a, b) in seen:
            continue
        seen.add((a, b))
        if a not in warp or b not in rumoca or a not in left or b not in right:
            unresolved.append([a, b])
            continue
        left_start, left_bytes = left[a]
        right_start, right_bytes = right[b]
        calls_a, calls_b = direct_calls(warp[a]), direct_calls(rumoca[b])
        local_targets = []
        for target_a, target_b in zip(calls_a, calls_b):
            offset = local_call_offset(target_a, left_start, len(left_bytes))
            if offset is not None and offset == local_call_offset(target_b, right_start, len(right_bytes)):
                local_targets.append(offset)
            else:
                pairs.append((target_a, target_b))
        evidence.append(dict(warp=a, rumoca=b, code_bytes=len(left_bytes),
                             verified=left_bytes == right_bytes and len(calls_a) == len(calls_b),
                             local_call_offsets=local_targets))
    return dict(matches=not unresolved and all(section["verified"] for section in evidence),
                sections=evidence, unknown_call_targets=unresolved)


def compare(reference, candidate, entry, readelf, nvdisasm, candidate_entry=None):
    candidate_entry = candidate_entry or entry
    (first, first_indices), (second, second_indices) = (
        executable_image(path, readelf) for path in (reference, candidate)
    )
    name = f".text.{entry}"
    candidate_name = f".text.{candidate_entry}"
    left, right = first[name], second[candidate_name]
    warp, warp_bodies, warp_summary = disassemble(reference, entry, nvdisasm)
    rumoca, rumoca_bodies, rumoca_summary = disassemble(candidate, candidate_entry, nvdisasm)
    if warp["SM"] != rumoca["SM"]:
        raise ValueError(f"Mismatched GPU targets for {entry}: {warp['SM']} and {rumoca['SM']}")
    differences = [section for section in (first.keys() - {name}) | (second.keys() - {candidate_name})
                   if first.get(section) != second.get(section)]
    if left != right:
        differences.append(name)
    left_functions = executable_functions(reference, readelf, first, first_indices)
    right_functions = executable_functions(candidate, readelf, second, second_indices)
    return dict(
        kernel=entry, rumoca_kernel=candidate_entry, architecture=warp["SM"]["version"],
        warp=dict(code_bytes=len(left), code_sha256=hashlib.sha256(left).hexdigest(), **warp_summary),
        rumoca=dict(code_bytes=len(right), code_sha256=hashlib.sha256(right).hexdigest(), **rumoca_summary),
        first_difference_byte=first_difference(left, right),
        first_different_instruction=first_instruction(warp_bodies[entry], rumoca_bodies[candidate_entry]),
        differing_executable_sections=sorted(differences),
        entry_machine_code_matches=left == right,
        entry_calls=compare_entry_calls(entry, candidate_entry, left_functions, right_functions,
                                        warp_bodies, rumoca_bodies),
        machine_code_matches=not differences,
    )


def reference_cubins(report, entries):
    modules = json.loads(report.read_text())["warp_modules"]
    references = {}
    for module in modules:
        (relative, digest), = [(name, checksum) for name, checksum in module["files"].items() if name.endswith(".cubin")]
        for kernel in entries.intersection(module["kernels"]):
            if kernel in references:
                raise ValueError(f"More than one captured cubin for {kernel}")
            references[kernel] = report.parent / "warp-cache" / relative, digest
    return references


def cached_cubins(cache, entries, arch):
    artifacts = {}
    for metadata in sorted(cache.rglob("wp_*.meta")):
        cubin = metadata.with_suffix(f".sm{arch}.cubin")
        if not cubin.is_file():
            continue
        symbols = json.loads(metadata.read_text())
        for entry in entries:
            if f"{entry}_smem_bytes" not in symbols:
                continue
            if entry in artifacts:
                raise ValueError(f"More than one candidate cubin for {entry}. Use the cache from a single replay.")
            artifacts[entry] = cubin
    return artifacts


def graph_candidates(report, cache, directory, scene, prefixes):
    graph = compare_graphs(directory, scene, include_entries=True)
    if not graph["static_deployment_matches"]:
        raise ValueError("CUDA graph deployment differs")
    pairs = [row for row in graph["replaced_entries"] if row["warp"].startswith(prefixes)]
    for prefix in prefixes:
        if not any(row["warp"].startswith(prefix) for row in pairs):
            raise ValueError(f"No replacement launches for {prefix}")
    arch = json.loads(report.read_text())["fixture"]["cuda_sm"]
    artifacts = cached_cubins(cache, {row["rumoca"] for row in pairs}, arch)
    for row in pairs:
        entry = row["rumoca"]
        if entry not in artifacts:
            raise ValueError(f"No candidate cubin for {entry}")
        yield artifacts[entry], row["warp"], entry, row["launches"]


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("reference", type=Path, help="Reference cubin or JSON report from warp_deployment.py")
    parser.add_argument("candidate", type=Path, help="Candidate cubin, cubin directory, Warp cache, or deployment report")
    parser.add_argument("--warp-entry", help="Reference entry for a single candidate cubin")
    parser.add_argument("--rumoca-entry", help="Candidate entry for a single candidate cubin")
    parser.add_argument("--graphs", type=Path, help="Match entries by position in the paired CUDA graph capture")
    parser.add_argument("--scene", choices=("free", "collision", "contact"), default="collision")
    parser.add_argument("--entry-prefix", action="append", default=[], help="Reference entry prefix for graph matching")
    parser.add_argument("--readelf", default="readelf")
    parser.add_argument("--nvdisasm", default="nvdisasm")
    checks = parser.add_mutually_exclusive_group()
    checks.add_argument("--entry-code", action="store_const", const="entry_machine_code_matches",
                        dest="check", help="Require identical entry text bytes before relocation")
    checks.add_argument("--entry-and-calls", action="store_const", const="entry_calls", dest="check",
                        help="Require identical bytes for the entry and its resolved direct calls")
    parser.set_defaults(check="machine_code_matches")
    args = parser.parse_args()
    direct_reference = args.reference.suffix == ".cubin"
    if direct_reference and (args.graphs or not args.warp_entry or not args.rumoca_entry):
        parser.error("A reference cubin requires one explicit --warp-entry and --rumoca-entry")
    if args.entry_prefix and not args.graphs:
        parser.error("--entry-prefix requires --graphs")
    if args.graphs:
        if not args.entry_prefix or args.warp_entry or args.rumoca_entry or not args.candidate.is_dir():
            parser.error("Graph matching requires a single replay cache directory and at least one --entry-prefix")
        candidates = list(graph_candidates(args.reference, args.candidate, args.graphs, args.scene,
                                           tuple(args.entry_prefix)))
    elif args.warp_entry or args.rumoca_entry:
        if not (args.warp_entry and args.rumoca_entry and args.candidate.is_file()):
            parser.error("Entry mapping requires a candidate cubin or report and both entry names")
        candidate = args.candidate
        if candidate.suffix == ".json":
            captured = reference_cubins(candidate, {args.rumoca_entry})
            if args.rumoca_entry not in captured:
                parser.error(f"No candidate cubin for {args.rumoca_entry}")
            candidate, digest = captured[args.rumoca_entry]
            if hashlib.sha256(candidate.read_bytes()).hexdigest() != digest:
                parser.error(f"Captured cubin hash mismatch for {candidate}")
        candidates = [(candidate, args.warp_entry, args.rumoca_entry, None)]
    else:
        candidates = [(path, path.stem, path.stem, None) for path in sorted(args.candidate.glob("*.cubin"))]
        if not candidates:
            parser.error("The candidate directory contains no cubins")
    references = {} if direct_reference else reference_cubins(
        args.reference, {entry for _, entry, _, _ in candidates},
    )
    results = []
    for candidate, entry, candidate_entry, launches in candidates:
        if direct_reference:
            reference = args.reference
        else:
            if entry not in references:
                parser.error(f"No captured cubin for {entry}")
            reference, digest = references[entry]
            if hashlib.sha256(reference.read_bytes()).hexdigest() != digest:
                parser.error(f"Captured cubin hash mismatch for {reference}")
        result = compare(reference, candidate, entry, args.readelf, args.nvdisasm, candidate_entry)
        if launches is not None:
            result["replaced_launches"] = launches
        results.append(result)
        print(json.dumps(result), flush=True)
    if not all(result["entry_calls"]["matches"] if args.check == "entry_calls" else result[args.check]
               for result in results):
        raise SystemExit("CUDA machine code differs")


if __name__ == "__main__":
    main()
