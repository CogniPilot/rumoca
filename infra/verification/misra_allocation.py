# SPDX-License-Identifier: Apache-2.0
"""GAL-030: exclude direct allocator spellings from two closed template regions.

This is a conservative lexical obligation before preprocessing. Reject unfamiliar
template constructs, even if harmless. The remaining model templates receive a
literal-spelling tripwire only. The caller binds every input by its source hash.
"""

import re
import tomllib

BASE = "crates/rumoca-phase-codegen/src/templates/"
EMBEDDED = BASE + "embedded-c-galec/"
PRODUCTION = BASE + "galec-production/"
FILES = ("kernels.c.jinja", "kernels.h.jinja", "model.c.jinja", "model.h.jinja")
INPUTS = {
    target + name
    for target in (EMBEDDED, PRODUCTION)
    for name in (*FILES, "target.toml")
} | {EMBEDDED + "symbols.jinja", EMBEDDED + "solve_c.jinja"}
ALLOCATORS = ("malloc", "calloc", "realloc", "free", "alloca", "aligned_alloc")
VERSION = '{{ "%08x" | format(galec_kernels_version) }}'
TAG = re.compile(r"\{[#%{]")
WRAPPER_NAME = re.compile(
    r"(?<!\w)\{\{ c_model \}\}(?:State|_startup|_recalibrate|_initialize_"
    r"(?:constants|tunable_parameters|dependent_parameters|states_and_outputs))(?!\w)"
)


def require(condition, message):
    if not condition:
        raise ValueError("allocator obligation: " + message)


def no_spelling(text):
    # Ignoring whitespace overapproximates every tag's trim behavior. This
    # deliberately includes text in C comments, strings and inactive arms.
    compact = "".join(text.split())
    for forbidden in (*ALLOCATORS, "\\", "??", "%:", "##"):
        require(forbidden not in compact, f"forbidden spelling or join {forbidden!r}")


def kernel(source):
    """One iteration represents every positive-count loop, since each body
    ends in ; or } and therefore no banned word can cross a repeat boundary.
    Nonempty decimal substitutions interrupt words. The only hex substitution
    is isolated in 0x...); it cannot spell an allocator even for an all-letter
    digest. Reject all other tags. Never evaluate template code here.
    """
    pieces, loops = [], []
    index = versions = 0
    while match := TAG.search(source, index):
        start = match.start()
        pieces.append(source[index:start])
        opening = match[0]
        closing = {"{#": "#}", "{%": "%}", "{{": "}}"}[opening]
        end = source.find(closing, match.end())
        require(end >= 0, "unterminated kernel tag")
        index = end + 2
        tag = source[start:index]
        if opening == "{#":
            continue
        if tag == VERSION:
            require(
                source[:start].endswith("0x") and source[index:].startswith(")"),
                "unbounded kernel version context",
            )
            versions += 1
            pieces.append("0")
        elif (tag == "{{ count }}" and "count" in loops) or (
            tag == "{{ element }}" and "element" in loops
        ):
            pieces.append("0")
        elif re.fullmatch(
            r"\{%-? for count in \[[1-9][0-9]?(?:, [1-9][0-9]?)*\] %\}", tag
        ):
            require(not loops, "nested count loop")
            loops.append("count")
        elif tag == "{% for element in range(count) %}":
            require(loops == ["count"], "unbound element loop")
            loops.append("element")
        elif tag in ("{% endfor %}", "{% endfor -%}"):
            require(
                loops and pieces[-1].rstrip().endswith((";", "}")),
                "missing loop token boundary",
            )
            loops.pop()
        else:
            raise ValueError("allocator obligation: unsupported kernel substitution")
    require(versions == 1 and not loops, "incomplete kernel template")
    pieces.append(source[index:])
    no_spelling("".join(pieces))


def wrappers(source):
    # The model stem may even be 'malloc'. Every allowed substitution forms
    # one longer C identifier ending in a suffix no banned identifier has.
    marker = "{{ method_bodies | trim }}"
    require(source.count(marker) == 1, "missing unique method boundary")
    tail = source.split(marker)[1]
    for method in ("startup", "recalibrate"):
        require(
            tail.count("void {{ c_model }}_" + method + "(") == 1,
            "missing wrapper definition",
        )
    literal = WRAPPER_NAME.sub("0", tail)
    require(not TAG.search(literal), "unsupported wrapper substitution")
    no_spelling(literal)


def routes(files):
    for folder in (EMBEDDED, PRODUCTION):
        config = tomllib.loads(files[folder + "target.toml"])
        require(
            config["ir"] == "algorithm-block"
            and config["name"] == folder[len(BASE) : -1],
            "unexpected target identity",
        )
        products = [f for f in config["files"] if f["path"].endswith((".c", ".h"))]
        require(len(products) == len(FILES), "unexpected C artifact set")
        for filename in FILES:
            stem = filename.removesuffix(".jinja")
            path = stem.replace("kernels", "rumoca_galec_kernels").replace(
                "model", "{{ model_name }}"
            )
            if folder == PRODUCTION:
                path = "ProductionCode/" + path
            entries = [f for f in products if f["path"] == path]
            require(
                len(entries) == 1 and entries[0]["template"] == filename,
                "unexpected C artifact routing",
            )
            shared = "galec-" + filename
            if folder == EMBEDDED:
                require(
                    entries[0].get("shared_as") == shared, "unexpected base template"
                )
            else:
                child = files[folder + filename].strip()
                extends = '{% extends "' + shared + '" %}'
                require(child.startswith(extends), "unexpected inherited template")
                rest = child[len(extends) :].strip()
                if filename.startswith("kernels"):
                    require(
                        rest.startswith("{#")
                        and rest.endswith("#}")
                        and rest.count("#}") == 1,
                        "unexpected runtime override",
                    )
                else:
                    require(
                        rest.startswith("{% block conformance %}/*")
                        and rest.endswith("*/{% endblock %}")
                        and rest.count("{%") == 2,
                        "unexpected model override",
                    )


def allocation_obligation(files):
    require(files.keys() == INPUTS, "missing or extra template input")
    try:
        routes(files)
    except (KeyError, TypeError, AttributeError) as error:
        raise ValueError(
            "allocator obligation: malformed target declaration"
        ) from error
    for name, source in files.items():
        if name.endswith(".jinja"):
            require(
                not re.search(r"\b(?:" + "|".join(ALLOCATORS) + r")\b", source),
                f"literal allocator name in {name}",
            )
    kernel(files[EMBEDDED + "kernels.c.jinja"])
    kernel(files[EMBEDDED + "kernels.h.jinja"])
    wrappers(files[EMBEDDED + "model.c.jinja"])
    return {
        "excluded_direct_spellings": ALLOCATORS,
        "checked_regions": [
            "shared kernel C and header",
            "startup and recalibration suffix",
        ],
        "other_templates": "literal spelling scan only",
        "inputs": sorted(files),
        "assumptions": [
            "UTF-8 C source before preprocessing",
            "one ASCII C identifier per c_model",
            "unsigned 32-bit kernel version",
            "standard MiniJinja tokenization",
        ],
        "outside_check": [
            "other model substitutions and bodies",
            "macro and header effects",
            "indirect calls, libraries, compiler transformations and host",
        ],
    }
