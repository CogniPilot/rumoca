"""Bind generated support arithmetic into the five captured SONIC 089 CCD binaries."""

import argparse
from collections import Counter
from concurrent.futures import ThreadPoolExecutor
from contextlib import contextmanager
import ctypes as ct
import hashlib
import inspect
import json
from math import ceil
from pathlib import Path
import re
from unittest.mock import patch

import mujoco_warp as mjw
from mujoco_warp._src import collision_convex
from mujoco_warp._src.types import DeterminismType, GeomType, OverflowType
import numpy as np
import warp as wp
from warp._src import build, codegen, context

from cuda_replay import Kernel, check_cuda, dimensions, emit_resident_operators
from reference import STEPS, check_gpu_versions, gpu_data, load, self_contact_state, start_state

SOURCE = Path(__file__).resolve().parent
BLOCK = 64
SM = 86
BUILDER_KEY = "ccd_kernel_builder__locals__ccd_kernel"
PREFIX = BUILDER_KEY + "_"
BOX_BOX_ENTRY = PREFIX + "40436929_cuda_kernel_forward"
BOX_MESH_ENTRY = PREFIX + "305706ce_cuda_kernel_forward"
SHAPES = {2: "sphere", 3: "capsule", 6: "box", 7: "mesh"}
CCD_WORKSPACES = ("epa_", "multiccd_")
SUPPORT = re.compile(
    r"^static CUDA_CALLABLE (?P<point>SupportPoint_\w+) (?P<call>support_\d+)\(\n"
    r"    (?P<geom>Geom_\w+) var_geom,\n"
    r"    wp::int32 var_geomtype,\n"
    r"    wp::vec_t<3, wp::float32> var_dir\)\n\{\n.*?^}", re.MULTILINE | re.DOTALL,
)
SIMPLEX = re.compile(
    r"^static CUDA_CALLABLE (?P<result>wp::vec_t<[34], wp::float32>) "
    r"(?P<call>_subdistance_\d+|_linear_combine_\d+)\(\n(?P<args>.*?)\)\n\{\n.*?^}",
    re.MULTILINE | re.DOTALL,
)
AFFINE = re.compile(
    r"^static CUDA_CALLABLE wp::vec_t<3, wp::float32> (?P<call>_tri_affine_coord_\d+)\(\n.*?^}",
    re.MULTILINE | re.DOTALL,
)
GJK = re.compile(r"^(static CUDA_CALLABLE (?P<result>GJKResult_\w+) (?P<entry>gjk_\d+)\(.*?\)\n\{\n).*?^}",
                 re.MULTILINE | re.DOTALL)
GJK_SUPPORT = re.compile(
    r"^(static CUDA_CALLABLE void _gjk_support_\d+\(.*?\)\n\{\n).*?^}",
    re.MULTILINE | re.DOTALL,
)
EPA_ATTACH_FACE = re.compile(
    r"^(static CUDA_CALLABLE wp::float32 _attach_face_\d+\(.*?\)\n\{\n).*?^}",
    re.MULTILINE | re.DOTALL,
)
EPA_TETRA_SEED = re.compile(
    r"^(static CUDA_CALLABLE void _polytope4_\d+\(.*?\)\n\{\n).*?^}", re.MULTILINE | re.DOTALL,
)
EPA_SEGMENT_SEED = re.compile(
    r"^(static CUDA_CALLABLE void _polytope2_\d+\(.*?\)\n\{\n).*?^}", re.MULTILINE | re.DOTALL,
)
EPA_TRIANGLE_SEED = re.compile(
    r"^(static CUDA_CALLABLE Polytope_\w+ _polytope3_\d+\(.*?\)\n\{\n).*?^}", re.MULTILINE | re.DOTALL,
)
EPA_REBUILD_SIMPLEX = re.compile(
    r"^(static CUDA_CALLABLE (?P<result>GJKResult_\w+) _replace_simplex3_\d+\(.*?\)\n\{\n).*?^}",
    re.MULTILINE | re.DOTALL,
)
EPA_SIMPLEX_FACE = re.compile(
    r"^(static CUDA_CALLABLE wp::int32 _gjk_simplex_to_epa_\d+\(.*?\)\n\{\n).*?^}", re.MULTILINE | re.DOTALL,
)
EPA_LOOP = re.compile(
    r"^(static CUDA_CALLABLE void _epa_\d+\(\n.*?^    (?P<polytope>Polytope_\w+) var_pt,\n.*?\)\n\{\n).*?^}",
    re.MULTILINE | re.DOTALL,
)
EPA_WITNESS = re.compile(
    r"^(static CUDA_CALLABLE void (?P<entry>_epa_witness_\d+)\(\n"
    r"    (?P<polytope>Polytope_\w+) var_pt,\n    (?P<geom>Geom_\w+) var_geom1,.*?\)\n\{\n).*?^}",
    re.MULTILINE | re.DOTALL,
)
CCD_INFLATE = re.compile(
    r"^(static CUDA_CALLABLE void (?P<entry>_inflate_\d+)\(.*?\)\n\{\n).*?^}", re.MULTILINE | re.DOTALL,
)
CCD_GJK_PHASE = re.compile(
    r"^(static CUDA_CALLABLE void (?P<entry>gjk_phase_\d+)\(.*?^    (?P<result>GJKResult_\w+) & ret_5"
    r"(?:,\n    Geom_\w+ & ret_6,\n    Geom_\w+ & ret_7)?\)\n\{\n).*?^}", re.MULTILINE | re.DOTALL,
)
CCD_EPA_PHASE = re.compile(
    r"^(static CUDA_CALLABLE void (?P<entry>epa_phase_\d+)\(.*?\)\n\{\n).*?^    "
    r"(?P<polytope>Polytope_\w+) var_0;.*?^}", re.MULTILINE | re.DOTALL,
)
CCD_DIRECT_GATE = re.compile(
    r"^    // if not needs_epa and dist < margin and gjk_result\.dim > 0:.*?"
    r"(?=^    if \(var_\d+\) \{\n        // ccdid = wp\.atomic_add)", re.MULTILINE | re.DOTALL,
)
CCD_MATERIAL = re.compile(
    r"^(static CUDA_CALLABLE void (?P<entry>contact_material_params_\d+)\(.*?\)\n\{\n).*?^}",
    re.MULTILINE | re.DOTALL,
)
CCD_FRAME = re.compile(
    r"^(static CUDA_CALLABLE wp::mat_t<3, 3, wp::float32> (?P<entry>make_frame_\d+)\(.*?\)\n\{\n).*?^}",
    re.MULTILINE | re.DOTALL,
)
CCD_WRITE = re.compile(
    r"^(static CUDA_CALLABLE wp::int32 (?P<entry>write_contact_\d+)\(.*?\)\n\{\n).*?^}",
    re.MULTILINE | re.DOTALL,
)
CCD_CONTACT_ARGUMENTS = re.compile(
    r"^(?P<indent> +)// dists\[i\] \+ margin,.*?(?=^(?P=indent)// frame,)", re.MULTILINE | re.DOTALL,
)
CCD_PAIR_MARGIN = re.compile(
    r"^(static CUDA_CALLABLE void contact_margin_gap_\d+\(.*?\)\n\{\n).*?^}", re.MULTILINE | re.DOTALL,
)
CCD_PAIR_GEOMETRY = re.compile(
    r"^(static CUDA_CALLABLE void geom_collision_pair_from_types_\d+\(.*?\)\n\{\n).*?^}", re.MULTILINE | re.DOTALL,
)
CCD_PAIR_EVAL = re.compile(
    r"^(static CUDA_CALLABLE void ccd_kernel_builder__locals__eval_ccd_write_contact_\d+\(.*?\)\n\{\n).*?^}",
    re.MULTILINE | re.DOTALL,
)
POLYGON_CLIP = re.compile(
    r"^(static CUDA_CALLABLE void _polygon_clip_\d+\(.*?\)\n\{\n).*?^}",
    re.MULTILINE | re.DOTALL,
)
QUAD_AREA = re.compile(
    r"^(static CUDA_CALLABLE wp::float32 _area4_\d+\(.*?\)\n\{\n).*?^}",
    re.MULTILINE | re.DOTALL,
)
MANIFOLD_FEATURE = re.compile(
    r"^(static CUDA_CALLABLE void (?P<entry>_feature_dim|_aligned_faces|_aligned_face_edge)_\d+"
    r"\(.*?\)\n\{\n).*?^}", re.MULTILINE | re.DOTALL,
)
FACE_RECOVERY = re.compile(
    r"^(static CUDA_CALLABLE wp::int32 (?P<entry>_box_face|_mesh_face)_\d+"
    r"\(.*?\)\n\{\n).*?^}", re.MULTILINE | re.DOTALL,
)
MANIFOLD_NORMALS = re.compile(
    r"^(static CUDA_CALLABLE (?:void|wp::int32) (?P<entry>_(?:mesh|box)_normals2?|"
    r"_(?:box|mesh|capsule)_edge_normals)_\d+\(.*?\)\n\{\n)(?P<body>.*?)^}",
    re.MULTILINE | re.DOTALL,
)
MANIFOLD = re.compile(
    r"^(static CUDA_CALLABLE void multicontact_\d+\(.*?\)\n\{\n).*?^}", re.MULTILINE | re.DOTALL,
)
MARGIN_LOOP = re.compile(
    r"^    // if margin1 != 0\.0 or margin2 != 0\.0:.*?(?=^    // return nclipped, clipped_w1, clipped_w2, d)",
    re.MULTILINE | re.DOTALL,
)


def substitute_support(source, operators, audit):
    match, = SUPPORT.finditer(source)
    previous = match.group(0)
    symbols = {"GEOM": match["geom"], "POINT": match["point"], "SYMBOL": match["call"]}
    definitions = [f"#define RMC_SUPPORT_{key} {symbol}" for key, symbol in symbols.items()]
    if audit:
        definitions.append("#define RMC_AUDIT_CONVEX_SUPPORT")
    # Warp rewrites function-style casts. Isolate its macros from generated
    # C++ types such as a float pointer to an array.
    casts = re.findall(r"^#define (float|int)\(x\)( .+)$", source[:match.start()], re.MULTILINE)
    if {name for name, _ in casts} != {"float", "int"}:
        raise RuntimeError("Expected the captured Warp cast macros")
    replacement = "\n".join(definitions) + "\n"
    replacement += "".join(f"#undef {name}\n" for name, _ in casts)
    replacement += operators + "\n"
    replacement += "".join(f"#define {name}(x){definition}\n" for name, definition in casts)
    if audit:
        declaration = match.group("call") + "("
        replacement += previous.replace(declaration, "reference_convex_support(", 1) + "\n"
    replacement += (SOURCE / "convex_support_overlay.cuh").read_text()
    return source[:match.start()] + replacement + source[match.end():]


def substitute_simplex(source, audit):
    definitions = (SOURCE / "convex_simplex_overlay.cuh").read_text()
    matches = list(SIMPLEX.finditer(source))
    if len(matches) != 2:
        raise RuntimeError("Expected the captured GJK subdistance and witness functions")
    for match in reversed(matches):
        kind = "WEIGHTS" if match["call"].startswith("_subdistance") else "WITNESS"
        reference = "reference_simplex_" + kind.lower()
        replacement = match[0].replace(match["call"] + "(", reference + "(", 1) + "\n" if audit else ""
        replacement += f"#define RMC_SIMPLEX_{kind} {match['call']}\n"
        replacement += f"#define RMC_SIMPLEX_REPLACE_{kind}\n"
        replacement += definitions
        replacement += f"\n#undef RMC_SIMPLEX_REPLACE_{kind}\n"
        source = source[:match.start()] + replacement + source[match.end():]
    gjk, = GJK.finditer(source)
    subdistance, = re.finditer(r"\b_subdistance_\d+\(([^()]+)\)", gjk[0])
    call = f"generated_simplex_weights({subdistance[1]}, var_geomtype1 == 3 && var_geom1.size[0] == 0.0f)"
    begin = gjk.start() + subdistance.start()
    end = gjk.start() + subdistance.end()
    source = source[:begin] + call + source[end:]
    return source


def substitute_affine(source, audit):
    match, = AFFINE.finditer(source)
    code = ""
    if audit:
        code += match[0].replace(match["call"] + "(", "reference_affine_coordinates(", 1) + "\n"
    code += f"#define RMC_AFFINE_COORDINATES {match['call']}\n"
    code += (SOURCE / "convex_affine_overlay.cuh").read_text()
    return source[:match.start()] + code + source[match.end():]


def substitute_gjk_direction(source):
    match, = GJK_SUPPORT.finditer(source)
    replacement = match[1] + """
    float values[6];
    const int64_t count = var_n;
    RMC_SUPPORT_EVAL_CHECKED(RMC_SUPPORT_GJK_DIRECTION, values, RMC_SUPPORT_GJK_DIRECTION_PREDICATES,
                             var_x_k.c, &var_x_norm, &var_simplex.data[0][0], &count, &var_is_discrete);
    const Vec3 direction(values[0], values[1], values[2]);
    ret_0 = RMC_SUPPORT_SYMBOL(var_geom1, var_geomtype1, wp::neg(direction));
    ret_1 = RMC_SUPPORT_SYMBOL(var_geom2, var_geomtype2, direction);
    ret_2 = Vec3(values[3], values[4], values[5]);
}"""
    return source[:match.start()] + replacement + source[match.end():]


def substitute_gjk_loop(source, audit):
    match, = GJK.finditer(source)
    search, = set(re.findall(r"\b_gjk_support_\d+(?=\()", match[0]))
    combine, = set(re.findall(r"\b_linear_combine_\d+(?=\()", match[0]))
    code = ""
    if audit:
        code = "#define RMC_AUDIT_GJK_LOOP\n"
        code += match[0].replace(match["entry"] + "(", "reference_gjk_loop(", 1) + "\n"
    code += f"#define RMC_GJK_RESULT {match['result']}\n"
    code += f"#define RMC_GJK_SEARCH {search}\n"
    code += f"#define RMC_GJK_COMBINE {combine}\n"
    code += (SOURCE / "convex_gjk_loop_overlay.cuh").read_text() + "\n"
    operands = ("var_tolerance, var_gjk_iterations, var_geom1, var_geom2, var_x1_0, var_x2_0, "
                "var_geomtype1, var_geomtype2, var_cutoff, var_is_discrete")
    code += match[1] + f"    const auto result = generated_gjk({operands});\n"
    if audit:
        code += f"    audit_gjk_loop(result, reference_gjk_loop({operands}));\n"
    code += "    return result;\n}\n"
    return source[:match.start()] + code + source[match.end():]


def substitute_epa_face(source):
    match, = EPA_ATTACH_FACE.finditer(source)
    replacement = match[1] + """
    if (var_pt.nface == var_pt.face.shape[0]) {
        return 0.0f;
    }
    const Vec3 first = wp::sub(*wp::address(var_pt.vert, 2 * var_v1), *wp::address(var_pt.vert, 2 * var_v1 + 1));
    const Vec3 second = wp::sub(*wp::address(var_pt.vert, 2 * var_v2), *wp::address(var_pt.vert, 2 * var_v2 + 1));
    const Vec3 third = wp::sub(*wp::address(var_pt.vert, 2 * var_v3), *wp::address(var_pt.vert, 2 * var_v3 + 1));
    float geometry[5];
    RMC_SUPPORT_EVAL_CHECKED(RMC_SUPPORT_EPA_FACE, geometry, RMC_SUPPORT_EPA_FACE_PREDICATES,
                             first.c, second.c, third.c, var_pt.center.c);
    if (geometry[4] == 0.0f) {
        return 0.0f;
    }
    const int face = var_v1 + (var_v2 << 10) + (var_v3 << 20);
    wp::array_store(var_pt.face, var_idx, face);
    wp::array_store(var_pt.face_pr, var_idx, Vec3(geometry[0], geometry[1], geometry[2]));
    wp::array_store(var_pt.face_norm2, var_idx, geometry[3]);
    return geometry[3];
}"""
    return source[:match.start()] + replacement + source[match.end():]


def substitute_epa_seed(source):
    tetra, = EPA_TETRA_SEED.finditer(source)
    segment, = EPA_SEGMENT_SEED.finditer(source)
    triangle, = EPA_TRIANGLE_SEED.finditer(source)
    rebuild, = EPA_REBUILD_SIMPLEX.finditer(source)
    attach, = set(re.findall(r"\b_attach_face_\d+(?=\()", tetra[0]))
    support, = set(re.findall(r"\b_epa_support_\d+(?=\()", segment[0]))
    overlay = f"#define RMC_EPA_SEED_ATTACH {attach}\n#define RMC_EPA_SEED_SUPPORT {support}\n"
    overlay += (SOURCE / "convex_epa_seed_overlay.cuh").read_text() + "\n"
    replacements = (
        (rebuild, overlay + rebuild[1] + f"""
    {rebuild['result']} result;
    rebuild_epa_simplex(var_pt, {{var_v1, var_v2, var_v3}}, result);
    return result;
}}
"""),
        (segment, segment[1] + """
    ret_1 = {};
    seed_epa_segment(var_pt, ret_1, var_simplex, var_simplex1, var_simplex2,
                     var_simplex_index1, var_simplex_index2, var_geom1, var_geom2, var_geomtype1, var_geomtype2);
    ret_0 = var_pt;
}
"""),
        (tetra, tetra[1] + """
    ret_1 = {};
    seed_epa_tetra(var_pt, ret_1, var_simplex, var_simplex1, var_simplex2,
                   var_simplex_index1, var_simplex_index2);
    ret_0 = var_pt;
}
"""),
        (triangle, triangle[1] + """
    seed_epa_triangle(var_pt, var_dist, var_simplex, var_simplex1, var_simplex2,
                      var_simplex_index1, var_simplex_index2, var_geom1, var_geom2, var_geomtype1, var_geomtype2);
    return var_pt;
}
"""),
    )
    for match, code in sorted(replacements, key=lambda item: item[0].start(), reverse=True):
        source = source[:match.start()] + code + source[match.end():]
    if not MANIFOLD.search(source):
        return source
    simplex, = EPA_SIMPLEX_FACE.finditer(source)
    code = simplex[1] + """
    const int64_t dimension = var_result.dim;
    float layout[5];
    RMC_SUPPORT_EVAL(RMC_SUPPORT_EPA_SIMPLEX_FACE, layout, &dimension);
    for (int vertex = 0; vertex < 3; ++vertex) {
        write_epa_vertex_pair(var_vert_out, var_vert_index_out, vertex, var_result.simplex1, var_result.simplex2,
                              var_result.simplex_index1, var_result.simplex_index2, static_cast<int>(layout[vertex]));
    }
    const int face = static_cast<int>(layout[4]);
    wp::array_store(var_face_out, face, static_cast<int>(layout[3]));
    return face;
}
"""
    return source[:simplex.start()] + code + source[simplex.end():]


def substitute_epa_loop(source):
    match, = EPA_LOOP.finditer(source)
    callbacks = ("support", "witness", "add_edge", "get_edge", "get_face_verts", "attach_face", "delete_face",
                 "is_face_deleted", "is_invalid_face", "invalidate_face")
    definitions = [f"#define RMC_EPA_POLYTOPE {match['polytope']}",
                   f"#define RMC_EPA_HORIZON_OVERFLOW {int(OverflowType.EPA_HORIZON)}"]
    for name in callbacks:
        prefix = "_epa_" if name in ("support", "witness") else "_"
        symbol, = set(re.findall(rf"\b{prefix}{name}_\d+(?=\()", match[0]))
        definitions.append(f"#define RMC_EPA_{name.upper()} {symbol}")
    code = "\n".join(definitions) + "\n" + (SOURCE / "convex_epa_loop_overlay.cuh").read_text()
    code += "\n" + match[1] + """
    generated_epa(var_tolerance, var_epa_iterations, var_pt, var_geom1, var_geom2,
                  var_geomtype1, var_geomtype2, var_is_discrete, var_warn_overflow,
                  var_worldid, var_overflow_out, ret_0, ret_1, ret_2, ret_3);
}
"""
    return source[:match.start()] + code + source[match.end():]


def substitute_epa_witness(source, audit):
    match, = EPA_WITNESS.finditer(source)
    callbacks = {"FACE": "_get_face_verts", "DELETED": "_is_face_deleted", "AFFINE": "_tri_affine_coord"}
    definitions = [f"#define RMC_EPA_WITNESS_PT {match['polytope']}"]
    for name, prefix in callbacks.items():
        symbol, = set(re.findall(rf"\b{prefix}_\d+(?=\()", match[0]))
        definitions.append(f"#define RMC_EPA_WITNESS_{name} {symbol}")
    if audit:
        definitions.append("#define RMC_AUDIT_EPA_WITNESS")
    code = match[0].replace(match["entry"] + "(", "reference_epa_witness(", 1) + "\n"
    code += "\n".join(definitions) + "\n" + (SOURCE / "convex_epa_witness_overlay.cuh").read_text()
    code += "\n" + match[1] + f"""
    if (var_geomtype1 == {int(GeomType.HFIELD)}) {{
        reference_epa_witness(var_pt, var_geom1, var_geom2, var_geomtype1, var_geomtype2,
                              var_face_idx, ret_0, ret_1, ret_2);
        return;
    }}
    bool searched, changed_face;
    generated_epa_witness(var_pt, var_face_idx, ret_0, ret_1, ret_2, searched, changed_face);
"""
    if audit:
        code += """
    Vec3 expected_first, expected_second;
    float expected_distance;
    reference_epa_witness(var_pt, var_geom1, var_geom2, var_geomtype1, var_geomtype2,
                          var_face_idx, expected_first, expected_second, expected_distance);
    audit_epa_witness(ret_0, ret_1, ret_2, expected_first, expected_second, expected_distance, searched, changed_face);
"""
    return source[:match.start()] + code + "}\n" + source[match.end():]


def replace_direct_manifold_gate(source):
    gate = CCD_DIRECT_GATE.search(source)
    if gate is None:
        if MANIFOLD.search(source):
            raise RuntimeError("Expected the direct GJK manifold condition")
        return source
    needs_epa, = re.findall(r"\bwp::unot\((var_\d+)\)", gate[0])
    adjusted_distance, = re.findall(r"\b(var_\d+) < var_margin", gate[0])
    result, = re.findall(r"\(\((var_\d+)\)\.dim\)", gate[0])
    condition, = re.match(r"    if \((var_\d+)\)", source[gate.end():]).groups()
    code = f"    {condition} = ccd_direct_manifold({adjusted_distance}, var_margin, {result}.dim, {needs_epa});\n"
    return source[:gate.start()] + code + source[gate.end():]


def substitute_ccd_phase(source, reuse_pair_geometry=False):
    inflate, = CCD_INFLATE.finditer(source)
    gjk, = CCD_GJK_PHASE.finditer(source)
    epa, = CCD_EPA_PHASE.finditer(source)
    callbacks = {"GJK": r"gjk_\d+", "INFLATE": r"_inflate_\d+", "EPA": r"_epa_\d+"}
    definitions = [f"#define RMC_CCD_RESULT {gjk['result']}", f"#define RMC_CCD_POLYTOPE {epa['polytope']}"]
    for name, pattern in callbacks.items():
        symbol, = set(re.findall(rf"\b{pattern}(?=\()", (gjk if name in ("GJK", "INFLATE") else epa)[0]))
        definitions.append(f"#define RMC_CCD_{name} {symbol}")

    inflate_code = inflate[0].replace(inflate['entry'] + "(", "reference_inflate(", 1) + "\n"
    inflate_code += inflate[1] + f"""
    if (var_geomtype1 == {int(GeomType.HFIELD)}) {{
        reference_inflate(var_result, var_geom1, var_geom2, var_geomtype1, var_geomtype2,
                          var_margin1, var_margin2, ret_0, ret_1, ret_2);
        return;
    }}
    const float margins[2] = {{var_margin1, var_margin2}};
    float contact[7];
    RMC_SUPPORT_EVAL(RMC_SUPPORT_CCD_INFLATE, contact, var_result.x1.c, var_result.x2.c, &var_result.dist, margins);
    ret_0 = contact[0];
    ret_1 = Vec3(contact[1], contact[2], contact[3]);
    ret_2 = Vec3(contact[4], contact[5], contact[6]);
}}
"""
    gjk_signature = gjk[1]
    geometry_results = "    ret_6 = var_geom1;\n    ret_7 = var_geom2;\n"
    if reuse_pair_geometry:
        # The pair evaluator owns both values and uses them after this call.
        gjk_signature, inputs = re.subn(r"(?m)^(    Geom_\w+) (var_geom[12],)$", r"\1& \2", gjk_signature)
        gjk_signature, outputs = re.subn(r",\n    Geom_\w+ & ret_6,\n    Geom_\w+ & ret_7", "", gjk_signature)
        if inputs != 2 or outputs != 1:
            raise RuntimeError("Expected two private geometry values in the captured GJK phase")
        definitions.append("#define RMC_CCD_PRIVATE_GJK_GEOMETRY")
        geometry_results = ""
    gjk_code = "\n".join(definitions) + "\n" + (SOURCE / "convex_ccd_phase_overlay.cuh").read_text() + "\n"
    gjk_code += gjk_signature + """
    ret_5 = {};
    ret_0 = ccd_gjk_phase(var_tolerance, var_cutoff, var_gjk_iterations, var_geomtype1, var_geomtype2,
                          var_x_1, var_x_2, var_geom1, var_geom2, ret_5, ret_1, ret_3, ret_4);
    ret_2 = 1;
""" + geometry_results + "}\n"
    epa_code = (SOURCE / "convex_ccd_epa_overlay.cuh").read_text() + "\n"
    epa_code += epa[1] + """
    RMC_CCD_POLYTOPE polytope{};
    polytope.vert = var_vert;
    polytope.vert_index = var_vert_index;
    polytope.face = var_face;
    polytope.face_pr = var_face_pr;
    polytope.face_norm2 = var_face_norm2;
    polytope.horizon = var_horizon;
    ccd_epa_phase(var_tolerance, var_epa_iterations, var_result, var_geom1, var_geom2, var_geomtype1, var_geomtype2,
                  polytope, var_warn_overflow, var_worldid, var_overflow_out, ret_0, ret_1, ret_2, ret_3, ret_4);
}
"""
    for match, code in ((epa, epa_code), (gjk, gjk_code), (inflate, inflate_code)):
        source = source[:match.start()] + code + source[match.end():]
    return replace_direct_manifold_gate(source)


def substitute_contact_arguments(source):
    arguments, = CCD_CONTACT_ARGUMENTS.finditer(source)
    distance, left, right = re.findall(r"\b(var_\d+) = wp::extract\([^;]+;", arguments[0])
    adjusted, = re.findall(rf"\b(var_\d+) = wp::add\({distance}, var_margin\);", arguments[0])
    position, origin = re.findall(r"\b(var_\d+) = wp::add\(var_\d+, (var_\d+)\);", arguments[0])[-1]
    gathers = [line for line in arguments[0].splitlines() if " = wp::extract(" in line]
    indent = arguments["indent"]
    code = "\n".join(gathers) + "\n"
    code += f"""{indent}float contact_point[4];
{indent}RMC_SUPPORT_EVAL(RMC_SUPPORT_CCD_POSITION, contact_point, {left}.c, {right}.c, {origin}.c,
{indent}                 &{distance}, &var_margin);
{indent}{adjusted} = contact_point[0];
{indent}{position} = Vec3(contact_point[1], contact_point[2], contact_point[3]);
"""
    return source[:arguments.start()] + code + source[arguments.end():]


def substitute_ccd_publication(source):
    material, = CCD_MATERIAL.finditer(source)
    frame, = CCD_FRAME.finditer(source)
    write, = CCD_WRITE.finditer(source)
    material_code = (SOURCE / "convex_ccd_publication_overlay.cuh").read_text() + "\n" + material[1] + """
    if (var_pairid >= 0) {
        ret_0 = *wp::address(var_pair_dim, var_pairid);
        const auto friction = ccd_material_value(var_pair_friction, var_worldid, var_pairid);
        RMC_SUPPORT_EVAL(RMC_SUPPORT_CCD_FRICTION_FLOOR, ret_1.c, friction.c);
        ret_2 = ccd_material_value(var_pair_solref, var_worldid, var_pairid);
        ret_3 = ccd_material_value(var_pair_solreffriction, var_worldid, var_pairid);
        ret_4 = ccd_material_value(var_pair_solimp, var_worldid, var_pairid);
        ret_5 = ccd_material_value(var_pair_adhesion, var_worldid, var_pairid);
        return;
    }

    float material[14];
    ccd_mix_material(var_geom_condim, var_geom_priority, var_geom_solref, var_geom_solimp,
                     var_geom_friction, var_geom_adhesion, var_geoms, var_worldid, material);
    ret_0 = static_cast<int>(material[0]);
    for (int i = 0; i < 5; ++i) {
        ret_1[i] = material[i + 1];
        ret_4[i] = material[i + 8];
    }
    ret_2 = wp::vec_t<2, wp::float32>(material[6], material[7]);
    ret_3 = wp::vec_t<2, wp::float32>();
    ret_5 = material[13];
}
"""
    frame_code = frame[1] + """
    wp::mat_t<3, 3, wp::float32> frame;
    RMC_SUPPORT_EVAL(RMC_SUPPORT_CCD_FRAME, &frame.data[0][0], var_a.c);
    return frame;
}
"""
    write_code = write[1] + """
    const int64_t dimension = var_condim_in;
    const int64_t ids[2] = {var_pairid_in[0], var_pairid_in[1]};
    float publish[4];
    RMC_SUPPORT_EVAL(RMC_SUPPORT_CCD_PUBLICATION, publish, &var_dist_in, &var_margin_in,
                     &var_gap_in, &var_adhesion_in, &dimension, ids);
    if (publish[0] == 0.0f) return 0;
    const int slot = wp::atomic_add(var_nacon_out, 0, 1);
    if (slot >= var_naconmax_in) return 0;

    wp::array_store(var_contact_dist_out, slot, var_dist_in);
    wp::array_store(var_contact_pos_out, slot, var_pos_in);
    wp::array_store(var_contact_frame_out, slot, var_frame_in);
    wp::array_store(var_contact_geom_out, slot, var_geoms_in);
    wp::array_store(var_contact_worldid_out, slot, var_worldid_in);
    wp::array_store(var_contact_includemargin_out, slot, var_margin_in);
    wp::array_store(var_contact_dim_out, slot, static_cast<int>(publish[2]));
    wp::array_store(var_contact_friction_out, slot, var_friction_in);
    wp::array_store(var_contact_solref_out, slot, var_solref_in);
    wp::array_store(var_contact_solreffriction_out, slot, var_solreffriction_in);
    wp::array_store(var_contact_solimp_out, slot, var_solimp_in);
    wp::array_store(var_contact_adhesion_out, slot, var_adhesion_in);
    wp::array_store(var_contact_type_out, slot, static_cast<int>(publish[3]));
    wp::array_store(var_contact_geomcollisionid_out, slot, var_id_);
    for (int i = 0; i < var_contact_efc_address_out.shape[1]; ++i) {
        wp::array_store(var_contact_efc_address_out, slot, i, -1);
    }
    return static_cast<int>(publish[1]);
}
"""
    for match, code in ((write, write_code), (frame, frame_code), (material, material_code)):
        source = source[:match.start()] + code + source[match.end():]
    return substitute_contact_arguments(source)


def pair_evaluator_defines(body):
    callbacks = {"GJK": "gjk_phase", "EPA": "epa_phase", "MATERIAL": "contact_material_params",
                 "FRAME": "make_frame", "WRITE": "write_contact"}
    multicontact = re.search(r"\bmulticontact_\d+\(", body) is not None
    if multicontact:
        callbacks.update(MANIFOLD="multicontact", SIMPLEX_FACE="_gjk_simplex_to_epa")
    definitions = {}
    arguments = {}
    for key, prefix in callbacks.items():
        calls = re.findall(rf"\b({prefix}_\d+)\(([^()]*)\)", body)
        symbol, = {name for name, _ in calls}
        definitions[f"PAIR_{key}"] = symbol
        arguments[key] = calls[0][1].split(", ")

    constants = dict(re.findall(r"const (?:wp::int32|bool) (var_\d+) = (\d+|true|false);", body))
    gjk, epa = arguments["GJK"], arguments["EPA"]
    scratch_index, = set(re.findall(r"\bwp::atomic_add\(var_nccd_in, (var_\d+), var_\d+\)", body))
    warn = re.search(r'const wp::str var_\d+ = "CCD overflow', body) is not None
    definitions.update(GJK_ITERATIONS=constants[gjk[2]], EPA_ITERATIONS=constants[epa[1]],
                       TYPE_LEFT=constants[gjk[5]], TYPE_RIGHT=constants[gjk[6]],
                       WORKSPACE_ID=constants[scratch_index], WARN_WORKSPACE=int(warn),
                       WORKSPACE_OVERFLOW=int(OverflowType.CCD), WARN_HORIZON=constants[epa[13]],
                       MULTICONTACT=int(multicontact))
    return "".join(f"#define RMC_CCD_{key} {value}\n" for key, value in definitions.items())


def substitute_ccd_pair(source):
    margin, = CCD_PAIR_MARGIN.finditer(source)
    geometry, = CCD_PAIR_GEOMETRY.finditer(source)
    evaluate, = CCD_PAIR_EVAL.finditer(source)
    definitions = pair_evaluator_defines(evaluate[0])
    geometry_body = geometry[1] + """
    const CcdMeshViews mesh{var_mesh_vertadr, var_mesh_vertnum, var_mesh_graphadr, var_mesh_polynum, var_mesh_polyadr,
                            var_mesh_vert, var_mesh_graph, var_mesh_polynormal, var_mesh_polyvertadr, var_mesh_polyvertnum,
                            var_mesh_polyvert, var_mesh_polymapadr, var_mesh_polymapnum, var_mesh_polymap};
    ret_0 = ccd_pair_geometry(var_geom_type1, var_geoms[0], var_worldid, false, var_geom_xpos_in, var_geom_xquat_in,
                              var_geom_size, var_geom_dataid, mesh);
    ret_1 = ccd_pair_geometry(var_geom_type2, var_geoms[1], var_worldid, true, var_geom_xpos_in, var_geom_xquat_in,
                              var_geom_size, var_geom_dataid, mesh);
}
"""
    margin_body = margin[1] + """
    if (var_pairid > -1) {
        ret_0 = ccd_material_value(var_pair_margin, var_worldid, var_pairid);
        ret_1 = ccd_material_value(var_pair_gap, var_worldid, var_pairid);
        return;
    }
    const int g1 = var_geoms[0], g2 = var_geoms[1];
    const float first[2] = {ccd_material_value(var_geom_margin, var_worldid, g1),
                            ccd_material_value(var_geom_gap, var_worldid, g1)};
    const float second[2] = {ccd_material_value(var_geom_margin, var_worldid, g2),
                             ccd_material_value(var_geom_gap, var_worldid, g2)};
    float combined[2];
    RMC_SUPPORT_EVAL(RMC_SUPPORT_CCD_MARGIN_GAP, combined, first, second);
    ret_0 = combined[0];
    ret_1 = combined[1];
}
"""
    adapter = (SOURCE / "convex_ccd_pair_evaluate.cuh").read_text()
    reserve, body = adapter.split("// Pair evaluator body.\n")
    setup = (SOURCE / "convex_ccd_pair_geometry.cuh").read_text()
    evaluation = definitions + reserve + setup + geometry_body + margin_body + evaluate[1] + body + "}\n"
    for match, code in ((evaluate, evaluation), (geometry, ""), (margin, "")):
        source = source[:match.start()] + code + source[match.end():]
    return source


def substitute_polygon_clip(source):
    area, = QUAD_AREA.finditer(source)
    replacement = area[1] + """
    float result;
    RMC_SUPPORT_EVAL(RMC_SUPPORT_CLIP_AREA, &result, var_a.c, var_b.c, var_c.c, var_d.c);
    return result;
}
"""
    source = source[:area.start()] + replacement + source[area.end():]
    match, = POLYGON_CLIP.finditer(source)
    quad, = set(re.findall(r"\b_polygon_quad_\d+(?=\()", match[0]))
    code = f"#define RMC_CLIP_QUAD {quad}\n" + (SOURCE / "convex_polygon_clip_overlay.cuh").read_text()
    code += "\n" + match[1] + """
    generated_polygon_clip(var_plane_normal, var_plane_dist, var_face1, var_nface1, var_face2, var_nface2,
                           var_n, var_dir, var_margin, var_polygon_out, var_clipped_out, ret_0, ret_1, ret_2, ret_3);
}
"""
    return source[:match.start()] + code + source[match.end():]


def substitute_manifold_features(source):
    path = SOURCE / "convex_manifold_features_overlay.cuh"
    bodies = dict(re.findall(r"^// (_\w+)\n(.*?)(?=^// _\w+\n|\Z)", path.read_text(), re.MULTILINE | re.DOTALL))
    matches = list(MANIFOLD_FEATURE.finditer(source))
    if sorted(match["entry"] for match in matches) != sorted(bodies):
        raise RuntimeError("Expected one of each pinned Warp manifold feature callback")
    return MANIFOLD_FEATURE.sub(lambda match: match[1] + bodies[match["entry"]].rstrip() + "\n}", source)


def substitute_face_recovery(source, entry):
    matches = {face["entry"]: face for face in FACE_RECOVERY.finditer(source)}
    mesh = matches["_mesh_face"]
    header = (SOURCE / "convex_manifold_faces_overlay.cuh").read_text() + "\n"
    body = mesh[1] + """    return generated_mesh_face(var_mat, var_pos, var_vertadr, var_polyadr,
                               var_vert, var_polyvertadr, var_polyvertnum, var_polyvert,
                               var_idx, var_face_out);
}"""
    if entry not in (BOX_BOX_ENTRY, BOX_MESH_ENTRY):
        return source[:mesh.start()] + header + body + source[mesh.end():]
    box = matches["_box_face"]
    box_pair = "true" if entry == BOX_BOX_ENTRY else "false"
    box_body = box[1] + f"""    return generated_box_face(var_mat, var_pos, var_size, var_idx, {box_pair}, var_face_out);
}}"""
    return source[:box.start()] + header + box_body + source[box.end():mesh.start()] + body + source[mesh.end():]


def substitute_manifold_margins(source):
    manifold, = MANIFOLD.finditer(source)
    loop, = MARGIN_LOOP.finditer(manifold[0])
    (first_margin, normal), (second_margin, second_normal) = re.findall(
        r"= wp::mul\((var_\d+), (var_\d+)\);", loop[0],
    )
    if normal != second_normal:
        raise RuntimeError("Expected opposite witness offsets along the same manifold normal")
    count, = re.findall(r"wp::range\((var_\d+)\)", loop[0])
    (distances, total_margin), = re.findall(r"wp::sub_inplace\((var_\d+), var_\d+, (var_\d+)\)", loop[0])
    first, second = re.findall(r"wp::assign_inplace\((var_\d+),", loop[0])
    body = (f"    generated_manifold_margins({count}, {first}, {second}, {distances}, "
            f"{normal}, {first_margin}, {second_margin}, {total_margin});\n")
    start = manifold.start() + loop.start()
    stop = manifold.start() + loop.end()
    return source[:start] + body + source[stop:]


def substitute_manifold_normals(source, entry_name, enumerate_candidates=False):
    callbacks = list(MANIFOLD_NORMALS.finditer(source))
    expected = {
        "_box_normals": (7, 0),
        "_mesh_normals": (3, 0),
        "_box_edge_normals": (5, 4),
        "_mesh_edge_normals": (3, 2),
    }
    names = expected.keys() | {"_box_normals2", "_capsule_edge_normals"}
    if sorted(match["entry"] for match in callbacks) != sorted(names):
        raise RuntimeError("Expected the pinned Warp manifold normal callbacks")
    header = (SOURCE / "convex_manifold_normals_overlay.cuh").read_text() + "\n"
    if enumerate_candidates:
        header += (SOURCE / "convex_manifold_candidates_overlay.cuh").read_text() + "\n"
    source = source[:callbacks[0].start()] + header + source[callbacks[0].start():]
    rounding = "box_box" if entry_name == BOX_BOX_ENTRY else "box_mesh"
    candidate_bodies = {
        "_box_normals": """    return generated_box_face_candidates(var_feature_dim, var_feature_index, var_mat, var_dir,
                                         var_normal_out, var_index_out);
}""",
        "_mesh_normals": """    return generated_mesh_face_candidates(var_feature_dim, var_feature_index, var_mat,
                                          var_vertadr, var_polyadr, var_polynormal,
                                          {var_polymapadr, var_polymapnum, var_polymap},
                                          var_normals_out, var_indices_out);
}""",
        "_box_edge_normals": f"""    generated_box_edge_candidates(var_dim, var_mat, var_pos, var_size, var_v1i, var_v2i,
                                  var_normal_out, var_endvert_out, ret_0, ret_1, BoxEdgeRounding::{rounding});
}}""",
        "_mesh_edge_normals": """    generated_mesh_edge_candidates(var_dim, var_mat, var_pos, var_vertadr, var_polyadr, var_vert,
                                   {var_polymapadr, var_polymapnum, var_polymap},
                                   {var_polyvertadr, var_polyvertnum, var_polyvert}, var_v1i, var_v2i,
                                   var_normals_out, var_endverts_out, ret_0, ret_1);
}""",
    }

    def replace(match):
        entry, body = match["entry"], match["body"]
        if entry == "_box_normals2":
            return match[1] + """    return generated_box_normal_fallback(var_mat, var_n, var_normal_out, var_index_out);
}"""
        if entry == "_capsule_edge_normals":
            return match[1] + """    generated_capsule_edge(var_mat, var_pos, var_size, var_w, var_normal_out,
                           var_endvert_out, ret_0, ret_1);
}"""
        if enumerate_candidates:
            return match[1] + candidate_bodies[entry]
        if entry == "_box_edge_normals":
            # The box-box deployment reuses all three rounded Z products for
            # the X and Y neighbors. The box-mesh deployment keeps each Z fused.
            orders = iter(("0, 7, 7", "0, 0, 0", "0, 0, 7", "7, 0, 7", "0, 7, 0")
                          if entry_name == BOX_BOX_ENTRY else ("0, 0, 0",) * 5)
            body, rotations = re.subn(r"wp::mul\(var_mat, (var_\d+)\)",
                                      lambda op: f"generated_box_edge_rotation(var_mat, {op[1]}, {next(orders)})", body)
        else:
            body, rotations = re.subn(r"wp::mul\(var_mat, (var_\d+)\)",
                                      r"generated_candidate_rotation(var_mat, \1, 0)", body)
        body, units = re.subn(r"wp::normalize\((var_\d+)\)", r"generated_candidate_unit(\1, false)", body)
        if (rotations, units) != expected[entry]:
            raise RuntimeError(f"Unexpected Warp arithmetic in {entry}: {(rotations, units)}")
        return match[1] + body + "}"

    return MANIFOLD_NORMALS.sub(replace, source)


def substitute_manifold_contact(source):
    manifold, = MANIFOLD.finditer(source)
    symbols = {}
    for match in MANIFOLD_FEATURE.finditer(source):
        symbols[match["entry"]] = re.search(r"\b(" + match["entry"] + r"_\d+)\(", match[1])[1]
    header = (
        f'#define RMC_MANIFOLD_FEATURE {symbols["_feature_dim"]}\n'
        f'#define RMC_MANIFOLD_ALIGN_FACES {symbols["_aligned_faces"]}\n'
        f'#define RMC_MANIFOLD_ALIGN_EDGE {symbols["_aligned_face_edge"]}\n'
        + (SOURCE / "convex_manifold_contact_overlay.cuh").read_text() + "\n"
    )
    body = manifold[1] + """    generated_manifold_contact(
        {var_geom1, var_geomtype1, var_idx1, var_n1, var_face1},
        {var_geom2, var_geomtype2, var_idx2, var_n2, var_face2},
        {var_polygon, var_clipped, var_plane_normal, var_plane_dist, var_edge, var_endvert},
        var_epa_vert, var_epa_vert_index, var_epa_face, var_x1, var_x2, var_dist,
        ret_0, ret_1, ret_2, ret_3);
}"""
    return source[:manifold.start()] + header + body + source[manifold.end():]


def read_audit(kernel, symbol, shape):
    pointer, size = ct.c_uint64(), ct.c_size_t()
    check_cuda(kernel.driver.cuModuleGetGlobal_v2(ct.byref(pointer), ct.byref(size), kernel.module, symbol),
               f"locate {symbol.decode()}")
    values = np.empty(shape, dtype=np.uint32)
    if size.value != values.nbytes:
        raise RuntimeError(f"Unexpected audit size for {symbol.decode()}")
    check_cuda(kernel.driver.cuMemcpyDtoH_v2(ct.c_void_p(values.ctypes.data), pointer, size),
               f"read {symbol.decode()}")
    return values


def reference_entries(report, cache):
    entries = [node for node in report["kernel_launches"] if node["kernel"].startswith(PREFIX)]
    if len(entries) != 5 or any(node["blockX"] != BLOCK for node in entries):
        raise RuntimeError("Expected the five pinned SONIC 089 convex launches")
    owners = {}
    for entry in entries:
        name = entry["kernel"]
        module, = [item for item in report["warp_modules"] if name in item["kernels"]]
        source, = [path for path in module["files"] if path.endswith(".cu")]
        reference = cache / source
        if hashlib.sha256(reference.read_bytes()).hexdigest() != module["files"][source]:
            raise RuntimeError(f"The recorded CUDA source has changed for {name}")
        owners[name] = reference
    return owners


def export(args, report):
    scalar, vec, mat = ("real", []), ("real", [3]), ("real", [3, 3])
    signatures = [
        ("PROJECT", [vec, vec], []),
        ("LOCAL", [mat, vec, ("boolean", [])], [3]),
        ("SPHERE", [vec, vec, scalar, scalar], [3]),
        ("CAPSULE", [vec, scalar, scalar], [3]),
        ("BOX", [vec, vec], [4]),
        ("WORLD", [mat, vec, vec, vec, scalar], [3]),
        ("SUBDISTANCE", [("integer", []), ("real", [4, 3]), ("boolean", [])], [4]),
        ("VERTEX_SUM", [("integer", []), ("real", [4]), ("real", [4, 3])], [3]),
        ("AFFINE", [vec, vec, vec, vec], [3]),
    ]
    predicates = ["SUBDISTANCE", "AFFINE"]
    if args.gjk_direction:
        signatures.append(("GJK_DIRECTION", [vec, scalar, ("real", [4, 3]), ("integer", []), ("boolean", [])], [6]))
        predicates.append("GJK_DIRECTION")
    if args.gjk_loop:
        boolean, integer = ("boolean", []), ("integer", [])
        signatures.extend((
            ("GJK_INITIAL", [vec, vec, scalar, boolean], [6]),
            ("GJK_STALLED", [scalar, scalar, scalar, integer], []),
            ("GJK_DECISION", [vec, vec, vec, scalar, scalar, scalar, integer], [4]),
            ("GJK_ADVANCE", [vec, scalar, integer], [2]),
            ("GJK_WITNESS_DIRECTION", [vec, scalar], [3]),
            ("GJK_SEPARATION", [vec, vec, vec], []),
            ("GJK_DISTANCE", [scalar, integer, boolean], []),
        ))
    if args.epa_face:
        signatures.append(("EPA_FACE", [vec, vec, vec, vec], [5]))
        predicates.append("EPA_FACE")
    if args.epa_seed:
        simplex, bipyramid, integer = ("real", [4, 3]), ("real", [5, 3]), ("integer", [])
        signatures.extend((
            ("EPA_SEED_CENTER", [simplex, integer], [3]),
            ("EPA_SEED_FACES", [integer], [6, 3]),
            ("EPA_TETRA_FACE_CHOICE", [scalar, scalar, integer], [2]),
            ("EPA_TETRA_STATUS", [simplex, scalar], []),
            ("EPA_SEGMENT_DIRECTIONS", [vec, vec], [3, 3]),
            ("EPA_SEGMENT_STATUS", [bipyramid], []),
            ("EPA_TRIANGLE_NORMAL", [mat], [4]),
            ("EPA_TRIANGLE_STATUS", [bipyramid, scalar], []),
            ("EPA_SEED_BOUNDARY", [scalar, integer, integer], []),
            ("EPA_REBUILD_SIMPLEX", [mat, mat], [3, 3]),
            ("EPA_SIMPLEX_FACE", [integer], [5]),
        ))
        predicates.append("EPA_TRIANGLE_STATUS")
    if args.epa_loop:
        signatures.extend((
            ("EPA_DIRECTION", [vec, scalar], [4]),
            ("EPA_BOUNDS", [vec, vec, vec] + [scalar] * 4 + [("boolean", [])], [6]),
            ("EPA_VISIBLE", [vec, vec, scalar], []),
            ("EPA_WITHIN_BOUNDS", [scalar, ("real", [2])], []),
        ))
    if args.epa_witness:
        signatures.extend((
            ("EPA_WITNESS_NEEDS_FACE", [vec], []),
            ("EPA_WITNESS_RAY", [vec] * 4, [4]),
            ("EPA_WITNESS_RESULT", [("real", [6, 3]), vec, scalar], [7]),
        ))
    if args.ccd_phase:
        pair, kinds, integer, boolean = ("real", [2]), ("integer", [2]), ("integer", []), ("boolean", [])
        signatures.extend((
            ("CCD_DISCRETE", [kinds, pair], []),
            ("CCD_SHRINK_GEOMETRY", [kinds, pair, pair], [6]),
            ("CCD_SHRINK_CUTOFF", [scalar, pair], [3]),
            ("CCD_GJK_DECISION", [scalar, scalar, integer, boolean, boolean], []),
            ("CCD_INFLATE", [vec, vec, scalar, pair], [7]),
            ("CCD_EPA_CONTACT", [scalar, integer, kinds], [3]),
            ("CCD_DIRECT_MANIFOLD", [scalar, scalar, integer, boolean], []),
        ))
    if args.ccd_publish:
        pair, kinds, integer = ("real", [2]), ("integer", [2]), ("integer", [])
        signatures.extend((
            ("CCD_FRAME", [vec], [3, 3]),
            ("CCD_POSITION", [vec, vec, vec, scalar, scalar], [4]),
            ("CCD_FRICTION_FLOOR", [("real", [5])], [5]),
            ("CCD_GEOM_MATERIAL", [kinds, kinds, ("real", [2, 3]), ("real", [2, 2]), ("real", [2, 5]), pair], [14]),
            ("CCD_PUBLICATION", [scalar, scalar, scalar, scalar, integer, kinds], [4]),
        ))
        predicates.append("CCD_GEOM_MATERIAL")
    if args.ccd_pair:
        pair, integer = ("real", [2]), ("integer", [])
        signatures.extend((
            ("CCD_GEOM_ROTATION", [("real", [4]), ("boolean", [])], [3, 3]),
            ("CCD_MARGIN_GAP", [pair, pair], [2]),
            ("CCD_PAIR_ORIGIN", [vec, vec, scalar, integer], [4]),
            ("CCD_PAIR_DISTANCE", [scalar, scalar, scalar, integer], [2]),
        ))
    if args.manifold_clip:
        signatures.extend((
            ("CLIP_PLANE", [vec] * 3, [4]),
            ("CLIP_EDGE", [vec] * 4 + [scalar], [5]),
            ("CLIP_MARGIN", [vec] * 3 + [scalar], []),
            ("CLIP_WITNESS", [vec] * 4, [7]),
            ("CLIP_AREA", [vec] * 4, []),
        ))
    if args.manifold_features:
        signatures.extend((
            ("FEATURE_ORDER", [("integer", [])] * 3, []),
            ("FEATURE_TOLERANCES", [vec], [2]),
            ("FEATURE_EDGE", [("real", [2, 3])], []),
        ))
    if args.manifold_faces:
        boolean, integer = ("boolean", []), ("integer", [])
        signatures.extend((
            ("FACE_VERTEX", [mat, vec, vec, boolean], [3]),
            ("BOX_FACE", [mat, vec, vec, integer, boolean], [4, 3]),
            ("MANIFOLD_MARGINS", [vec] * 3 + [scalar] * 4, [7]),
        ))
        predicates.append("BOX_FACE")
    if args.manifold_normals:
        signatures.extend((
            ("ROTATE_NORMAL", [mat, vec, ("integer", [])], [3]),
            ("BOX_EDGE_ROTATION", [mat, vec] + [("integer", [])] * 3, [3]),
            ("UNIT_DIRECTION", [vec, ("boolean", [])], [3]),
            ("BOX_NORMAL_FALLBACK", [mat, vec], [4]),
            ("CAPSULE_EDGE", [vec, vec, vec, scalar], [2, 3]),
        ))
    if args.manifold_candidates:
        integer = ("integer", [])
        signatures.extend((
            ("CANDIDATE_BOX_VERTEX", [integer, vec], [3]),
            ("CANDIDATE_BOX_SIGNS", [("integer", [3]), integer], [3]),
        ))
    if args.manifold_contact:
        signatures.extend((
            ("EDGE_TRIALS", [("integer", [4]), ("boolean", [])], [4]),
            ("UNINFLATED_MARGINS", [("real", [2]), ("boolean", [2])], [3]),
        ))
    generated, operators = emit_resident_operators(
        args, SOURCE / "Agibot089ConvexSupport.mo", "agibot-089-convex-support", "RMC_SUPPORT", signatures,
        predicate_owners=predicates,
    )
    sources = []
    clipped_kernels = 0
    entries = reference_entries(report, args.deployment.parent / "warp-cache")
    if args.manifold_faces and not {BOX_BOX_ENTRY, BOX_MESH_ENTRY} <= entries.keys():
        raise RuntimeError("Expected both pinned SONIC 089 box entries for face reconstruction")
    for name, reference in entries.items():
        source = generated / (name + ".cu")
        code = substitute_support(reference.read_text(), operators, args.audit)
        if args.simplex:
            code = substitute_simplex(code, args.audit)
        if args.epa_affine:
            code = substitute_affine(code, args.audit)
        if args.gjk_direction:
            code = substitute_gjk_direction(code)
        if args.gjk_loop:
            code = substitute_gjk_loop(code, args.audit_gjk_loop)
        if args.epa_face:
            code = substitute_epa_face(code)
        if args.epa_seed:
            code = substitute_epa_seed(code)
        if args.epa_witness:
            code = substitute_epa_witness(code, args.audit_epa_witness)
        if args.epa_loop:
            code = substitute_epa_loop(code)
        if args.ccd_phase:
            code = substitute_ccd_phase(code, reuse_pair_geometry=args.ccd_pair)
        if args.ccd_publish:
            code = substitute_ccd_publication(code)
        if args.ccd_pair:
            code = substitute_ccd_pair(code)
        if args.manifold_clip and POLYGON_CLIP.search(code):
            code = substitute_polygon_clip(code)
            if args.manifold_features:
                code = substitute_manifold_features(code)
            if args.manifold_faces:
                code = substitute_face_recovery(code, name)
                if not args.manifold_contact:
                    code = substitute_manifold_margins(code)
            if args.manifold_normals:
                code = substitute_manifold_normals(code, name, args.manifold_candidates)
            if args.manifold_contact:
                code = substitute_manifold_contact(code)
            clipped_kernels += 1
        source.write_text(code)
        sources.append(source)
    if args.manifold_clip and clipped_kernels != 4:
        raise RuntimeError("Expected the four SONIC 089 CCD entries that construct contact manifolds")

    def compile_kernel(source):
        build.build_cuda(
            str(source), SM, str(source.with_suffix(".cubin")), pch_dir=context.runtime.get_nvrtc_pch_dir(),
        )
        print(f"Built {source.stem}", flush=True)

    with ThreadPoolExecutor(max_workers=3) as pool:
        list(pool.map(compile_kernel, sources))
    return generated


class ConvexSupportStage:
    def __init__(self, data, report, generated):
        self.report = report
        self.device = data.qpos.device
        self.worlds = data.nworld
        self.capacity = data.naconmax
        self.binaries = {}
        self.bound = {}
        for node in report["kernel_launches"]:
            name = node["kernel"]
            if name.startswith(PREFIX):
                path = generated / (name + ".cubin")
                self.binaries[name] = (Kernel(path, name), node)
        if len(self.binaries) != 5:
            raise RuntimeError("Expected all five captured convex kernels")

    def bind(self, original):
        if original in self.bound:
            return self.bound[original]
        module = original.module.load(self.device, BLOCK)
        name = codegen.cuda_kernel_forward_name(original, name=module.get_kernel_mangled_name(original))
        kernel, node = self.binaries[name]
        reference_args = original.adj.args
        nccd, = [index for index, arg in enumerate(reference_args) if arg.label == "nccd_in"]
        launch_threads = collision_convex._ccd_grid_size(original, self.capacity, self.device)
        grid = dimensions(ceil(launch_threads / BLOCK), BLOCK)
        if self.worlds == self.report["worlds"] and any(grid[key] != node[key] for key in grid):
            raise RuntimeError("The convex dispatch does not match the captured launch geometry")
        self.bound[original] = kernel, node, grid, reference_args, nccd, launch_threads
        return self.bound[original]

    def launch(self, original, kwargs):
        kernel, node, grid, reference_args, _, launch_threads = self.bind(original)
        args = [*kwargs["inputs"], *kwargs["outputs"]]
        if (kwargs["dim"] != launch_threads or kwargs["block_dim"] != BLOCK
                or len(args) != len(reference_args) or original.adj.kernel_dim != 1):
            raise RuntimeError("The recorded CUDA-entry ABI cannot dispatch this CCD launch")
        bounds = context._build_launch_bounds_from_tuple((launch_threads,), 1)
        packed = [context.pack_arg(original, arg.type, arg.label, value, self.device)
                  for arg, value in zip(reference_args, args)]
        kernel.launch(grid, [bounds, *packed], shared_bytes=node["dynamicSharedMemory"])

    @contextmanager
    def replace(self):
        original_launch = wp.launch
        calls = []

        def dispatch(kernel, *args, **kwargs):
            if kernel.key != BUILDER_KEY:
                return original_launch(kernel, *args, **kwargs)
            self.launch(kernel, kwargs)
            calls.append(kernel)

        with patch.object(wp, "launch", dispatch):
            yield
        if len(calls) != 5 or len(set(calls)) != 5:
            raise RuntimeError("Expected each convex collision launch once per captured step")

    def close(self):
        wp.synchronize()
        for kernel, _ in self.binaries.values():
            kernel.close()

    def resources(self):
        reference = {name: resources for module in self.report["warp_modules"]
                     for name, resources in module["driver_resources"].items()}
        return {name: dict(candidate=kernel.resources(), reference=reference[name])
                for name, (kernel, _) in self.binaries.items()}

    def audit(self):
        wp.synchronize()
        report = {}
        for name, (kernel, _) in self.binaries.items():
            audit = read_audit(kernel, b"agibot_support_audit", (8, 40))
            report[name] = {shape: row[:3].tolist() for kind, shape in SHAPES.items()
                            if (row := audit[kind])[0]}
            for kind, shape in SHAPES.items():
                if audit[kind, 3]:
                    print(json.dumps(dict(kernel=name, shape=shape, witness_indices=audit[kind, 4:9].view(np.int32).tolist(),
                                          witness_values=audit[kind, 9:34].view(np.float32).tolist())),
                          flush=True)
        return report

    def simplex_audit(self):
        wp.synchronize()
        report = {}
        for name, (kernel, _) in self.binaries.items():
            rows = read_audit(kernel, b"agibot_simplex_audit", (2, 27))
            report[name] = {kind: row[:2].tolist() for kind, row in zip(("weights", "witness"), rows)}
            for kind, row in zip(("weights", "witness"), rows):
                if row[1]:
                    values = row[3:].view(np.float32)
                    print(json.dumps(dict(kernel=name, operation=kind, count=int(row[2]),
                                          simplex=values[:12].reshape(4, 3).tolist(), weights=values[12:16].tolist(),
                                          actual=values[16:20].tolist(), reference=values[20:24].tolist())), flush=True)
        return report

    def affine_audit(self):
        wp.synchronize()
        report = {}
        for name, (kernel, _) in self.binaries.items():
            row = read_audit(kernel, b"agibot_affine_audit", (20,))
            report[name] = row[:2].tolist()
            if row[1]:
                values = row[2:].view(np.float32)
                print(json.dumps(dict(kernel=name, operation="affine", vertices=values[:9].reshape(3, 3).tolist(),
                                      point=values[9:12].tolist(), actual=values[12:15].tolist(),
                                      reference=values[15:18].tolist())), flush=True)
        return report

    def gjk_loop_audit(self):
        wp.synchronize()
        return {name: read_audit(kernel, b"agibot_gjk_loop_audit", (4,)).tolist()
                for name, (kernel, _) in self.binaries.items()}

    def epa_witness_audit(self):
        wp.synchronize()
        return {name: read_audit(kernel, b"agibot_epa_witness_audit", (4,)).tolist()
                for name, (kernel, _) in self.binaries.items()}


def compare_contacts(candidate, expected, first, stop):
    if first == stop:
        return

    def ordered_fields(outputs):
        # A convex manifold can publish multiple points with the same identity.
        fields = [array.numpy()[first:stop].view(np.uint32) for array in outputs[:-2]]
        geom, world, point_id = fields[9], fields[11], fields[13]
        identity = np.column_stack((world, geom, point_id))
        keys = [field.reshape(stop - first, -1).T for field in fields]
        order = np.lexsort(np.concatenate((*keys, identity[:, ::-1].T), axis=0))
        return identity[order], [field[order] for field in fields]

    actual_ids, actual = ordered_fields(candidate)
    reference_ids, reference = ordered_fields(expected)
    np.testing.assert_array_equal(actual_ids, reference_ids, err_msg="Convex contact identities")
    for field, (left, right) in enumerate(zip(actual, reference)):
        changed = (left != right).reshape(stop - first, -1).any(axis=1)
        if changed.any():
            np.testing.assert_array_equal(left[changed], right[changed],
                err_msg=f"Convex contact field {field}, (world, geom A, geom B, point) {reference_ids[changed].tolist()}")


def center_in_geom(model, geometry, kind):
    if kind != 7:
        return np.zeros(3, dtype=np.float32)
    mesh = int(model.geom_dataid.numpy()[0, geometry])
    start = model.mesh_vertadr.numpy()[mesh]
    extent = model.mesh_vertnum.numpy()[mesh]
    return model.mesh_vert.numpy()[start:start + extent].mean(axis=0)


def probe_poses(cases, center, axis):
    # The first half cover axis-aligned and tie cases. The other half exercise rotated hulls.
    angle = np.zeros(cases)
    angle[cases // 2:] = np.linspace(0.11, 0.49, cases - cases // 2)
    axis = np.asarray(axis, dtype=np.float64)
    axis /= np.linalg.norm(axis)
    w = np.cos(0.5 * angle)
    xyz = np.sin(0.5 * angle[:, None]) * axis
    quats = np.column_stack((w, xyz))
    skew = np.cross(xyz, center)
    position = -(center + 2 * (w[:, None] * skew + np.cross(xyz, skew)))
    return position, quats


def geometry_pair(kernel):
    closure = inspect.getclosurevars(kernel.adj.func).nonlocals
    return closure["geomtype1"], closure["geomtype2"]


def box_face_poses(coords, quats, left, right, sizes, cases):
    _, orientation = probe_poses(cases, np.zeros(3), (1, 2, -1))
    quats[:cases, [left, right]] = orientation[:, None, :]
    index = np.arange(cases)
    axes = (index // 2) % 3
    signs = np.where(index % 2 == 0, 1, -1)
    unit = np.eye(3)[axes] * signs[:, None]
    skew = np.cross(orientation[:, 1:], unit)
    directions = unit + 2 * (orientation[:, :1] * skew + np.cross(orientation[:, 1:], skew))
    depth = np.linspace(0.001, 0.004, cases)
    separation = sizes[left, axes] + sizes[right, axes] - depth
    coords[:cases, right] = directions * separation[:, None]


def overlap_inputs(stage, model, kernel, with_margin, directed_box_faces):
    kinds = geometry_pair(kernel)
    types = model.geom_type.numpy()
    left = int(np.flatnonzero(types == kinds[0])[0])
    right = int(np.flatnonzero(types == kinds[1])[int(kinds[0] == kinds[1])])
    cases = min(16, stage.worlds)
    coords = np.zeros((stage.worlds, model.ngeom, 3), dtype=np.float32)
    quats = np.zeros((stage.worlds, model.ngeom, 4), dtype=np.float32)
    quats[..., 0] = 1.0
    if directed_box_faces:
        box_face_poses(coords, quats, left, right, model.geom_size.numpy()[0], cases)
    else:
        for geometry, kind, axis in ((left, kinds[0], (1, 2, -1)), (right, kinds[1], (-1, 1, 2))):
            center = center_in_geom(model, geometry, kind)
            coords[:cases, geometry], quats[:cases, geometry] = probe_poses(cases, center, axis)
        # Most cases overlap, and the last is separated when there is more than one world.
        offsets = np.linspace(0.0001, 0.003, cases, dtype=np.float32)
        if cases > 1:
            offsets[-1] = 1.0
        coords[:cases, right, 0] += offsets
    pairs = np.tile(np.array([left, right], dtype=np.int32), (stage.capacity, 1))
    worlds = np.zeros(stage.capacity, dtype=np.int32)
    worlds[:cases] = np.arange(cases)
    inputs = dict(
        geom_xpos_in=wp.array(coords, dtype=wp.vec3),
        geom_xquat_in=wp.array(quats, dtype=wp.quat),
        ncollision_in=wp.array([cases], dtype=int),
        collision_pair_in=wp.array(pairs, dtype=wp.vec2i),
        collision_pairid_in=wp.full(stage.capacity, wp.vec2i(-1, -1), dtype=wp.vec2i),
        collision_worldid_in=wp.array(worlds, dtype=int),
    )
    if with_margin:
        margins = np.zeros((cases, model.ngeom), dtype=np.float32)
        margins[:, left] = np.linspace(0.0005, 0.0025, cases, dtype=np.float32)
        margins[:, right] = 0.00125
        inputs["geom_margin"] = wp.array(margins, dtype=float)
    return inputs, kinds


def sorted_workspace(arrays, formals, rows, prefix):
    fields = [array.numpy().view(np.uint8).reshape((rows, -1))
              for arg, array in zip(formals, arrays) if arg.label.startswith(prefix)]
    # Scratch allocation order can vary. Keep each slot's fields together while ordering slots.
    packed = np.concatenate(fields, axis=1)
    keys = packed.view(np.dtype((np.void, packed.shape[1]))).ravel()
    return packed[np.argsort(keys)]


def overlap_buffers(kwargs, formals, replacements, nccd, cases, horizon_capacity):
    inputs = [replacements.get(arg.label, value) for arg, value in zip(formals, kwargs["inputs"])]
    inputs[nccd] = wp.zeros_like(inputs[nccd])
    # Each run has independent, zero-initialized scratch when it starts.
    for index, arg in enumerate(formals[:len(inputs)]):
        if arg.label.startswith(CCD_WORKSPACES):
            scratch = inputs[index]
            width = (horizon_capacity if arg.label == "epa_horizon_in" and horizon_capacity is not None
                     else scratch.shape[1])
            inputs[index] = wp.zeros((cases, width), dtype=scratch.dtype)
    outputs = [wp.empty_like(array) for array in kwargs["outputs"][:-2]]
    outputs += [wp.zeros_like(array) for array in kwargs["outputs"][-2:]]
    return dict(kwargs, inputs=inputs, outputs=outputs)


def verify_box_face_coverage(formals, inputs, outputs, count, cases):
    published = {arg.label: values.numpy()[:count] for arg, values in zip(formals[len(inputs):], outputs)
                 if arg.label in ("contact_frame_out", "contact_worldid_out")}
    worlds = published["contact_worldid_out"]
    contact_count = np.bincount(worlds, minlength=cases)
    if np.any(contact_count < 2):
        raise RuntimeError(f"Expected a contact manifold for each directed box face, got {contact_count.tolist()}")
    arrays = {arg.label: values for arg, values in zip(formals, inputs)}
    pair = arrays["collision_pair_in"].numpy()[0]
    coords = arrays["geom_xpos_in"].numpy()
    expected = coords[worlds, pair[1]] - coords[worlds, pair[0]]
    normals = published["contact_frame_out"][:, 0]
    alignment = np.sum(normals * expected, axis=1) / np.linalg.norm(expected, axis=1)
    if np.any(np.abs(alignment) < 0.999):
        raise RuntimeError("A directed box probe hit a different face")
    return min(6, cases)


def verify_overlaps(stage, model, launches, verify_epa_workspace=False, horizon_capacity=None, epa_reference=None,
                    verify_manifold_workspace=False, with_margin=False, directed_box_faces=False,
                    workspace_capacity=None):
    results = {}
    errors = []
    for kernel, kwargs in launches.items():
        _, _, _, formals, nccd, _ = stage.bind(kernel)
        replacements, kinds = overlap_inputs(stage, model, kernel, with_margin, directed_box_faces)
        if workspace_capacity is not None:
            replacements["naccdmax_in"] = workspace_capacity
        missing = set(replacements) - {arg.label for arg in formals[:len(kwargs["inputs"])]}
        if missing:
            raise RuntimeError(f"Missing captured overlap inputs {sorted(missing)}")
        cases = min(16, stage.worlds)
        candidate = overlap_buffers(kwargs, formals, replacements, nccd, cases, horizon_capacity)
        reference = overlap_buffers(kwargs, formals, replacements, nccd, cases, horizon_capacity)
        stage.launch(kernel, candidate)
        wp.launch(kernel, **reference)
        inputs, outputs = candidate["inputs"], candidate["outputs"]
        ref_inputs, ref_outputs = reference["inputs"], reference["outputs"]
        count = int(ref_outputs[-2].numpy()[0])
        np.testing.assert_array_equal(outputs[-2].numpy(), [count])
        np.testing.assert_array_equal(outputs[-1].numpy(), ref_outputs[-1].numpy())
        np.testing.assert_array_equal(inputs[nccd].numpy(), ref_inputs[nccd].numpy())
        pair = "–".join(SHAPES[kind] for kind in kinds)
        try:
            compare_contacts(outputs, ref_outputs, 0, count)
        except AssertionError as error:
            errors.append(f"{pair} {error}")
        results[pair] = dict(contacts=count, scratch_requests=int(ref_inputs[nccd].numpy().sum()))
        if directed_box_faces:
            results[pair]["faces"] = verify_box_face_coverage(formals, ref_inputs, ref_outputs, count, cases)
        if horizon_capacity is not None:
            overflow = ref_outputs[-1].numpy() & int(OverflowType.EPA_HORIZON)
            results[pair]["horizon_overflows"] = int(np.count_nonzero(overflow))
        if workspace_capacity is not None:
            overflow = ref_outputs[-1].numpy() & int(OverflowType.CCD)
            results[pair]["workspace_overflows"] = int(np.count_nonzero(overflow))
            if not results[pair]["workspace_overflows"]:
                raise RuntimeError(f"The {pair} probe did not exhaust the CCD workspace")
        if verify_epa_workspace:
            actual = sorted_workspace(inputs, formals, cases, "epa_")
            stock = sorted_workspace(ref_inputs, formals, cases, "epa_")
            expected = stock
            if epa_reference is not None:
                isolated = overlap_buffers(kwargs, formals, replacements, nccd, cases, horizon_capacity)
                epa_reference.launch(kernel, isolated)
                np.testing.assert_array_equal(isolated["inputs"][nccd].numpy(), inputs[nccd].numpy())
                np.testing.assert_array_equal(isolated["outputs"][-1].numpy(), outputs[-1].numpy())
                np.testing.assert_array_equal(isolated["outputs"][-2].numpy(), outputs[-2].numpy())
                compare_contacts(outputs, isolated["outputs"], 0, count)
                expected = sorted_workspace(isolated["inputs"], formals, cases, "epa_")
            np.testing.assert_array_equal(actual, expected, err_msg=f"{pair} EPA scratch state")
            results[pair]["epa_workspace_slots"] = cases
            results[pair]["stock_workspace_slots_different"] = int(np.any(actual != stock, axis=1).sum())
        if verify_manifold_workspace:
            actual = sorted_workspace(inputs, formals, cases, "multiccd_")
            expected = sorted_workspace(ref_inputs, formals, cases, "multiccd_")
            np.testing.assert_array_equal(actual, expected, err_msg=f"{pair} manifold scratch state")
            results[pair]["manifold_workspace_slots"] = cases
    if errors:
        raise RuntimeError("\n".join(errors))
    if horizon_capacity is not None and not any(result["horizon_overflows"] for result in results.values()):
        raise RuntimeError(f"The {horizon_capacity}-entry EPA horizon probe did not overflow")
    if horizon_capacity is None and workspace_capacity is None and not all(result["contacts"] for result in results.values()):
        raise RuntimeError(f"The synthetic cases must exercise every convex contact path: {results}")
    return results


def verify(generated, report, model, worlds, deterministic, audit, simplex=False, epa_affine=False,
           self_contact=False, audit_gjk_loop=False, epa_loop=False, epa_scratch_reference=None,
           audit_epa_witness=False, manifold_clip=False, manifold_faces=False, ccd_pair=False):
    initial = self_contact_state(model) if self_contact else start_state(model, "collision")
    engine, data = gpu_data(model, initial, worlds)
    if deterministic:
        engine.opt.deterministic = DeterminismType.ALL
    stage = ConvexSupportStage(data, report, generated)
    epa_reference = None
    original_launch = wp.launch
    scratch = None
    workspaces = {}
    launches = 0
    contacts = Counter()
    cases = {}

    def evidence():
        return dict(
            worlds=worlds, deterministic=deterministic, launches=launches, self_contact=self_contact,
            checked_contacts=contacts.total(), live_convex_contacts=dict(contacts),
            support_audit=stage.audit() if audit else {},
            simplex_audit=stage.simplex_audit() if audit and simplex else {},
            affine_audit=stage.affine_audit() if audit and epa_affine else {},
            gjk_loop_audit=stage.gjk_loop_audit() if audit_gjk_loop else {},
            epa_witness_audit=stage.epa_witness_audit() if audit_epa_witness else {},
            resources=stage.resources(),
        )

    def dispatch(kernel, *args, **kwargs):
        nonlocal scratch, launches
        if kernel.key != BUILDER_KEY:
            return original_launch(kernel, *args, **kwargs)
        cases.setdefault(kernel, kwargs)
        expected = kwargs["outputs"]
        _, _, _, formals, nccd, _ = stage.bind(kernel)
        original_count = kwargs["inputs"][nccd]
        if scratch is None:
            scratch = [wp.empty_like(array) for array in expected]
        count = wp.clone(original_count)
        copied_inputs = [*kwargs["inputs"]]
        copied_inputs[nccd] = count
        if self_contact:
            for i, (arg, source) in enumerate(zip(formals, copied_inputs)):
                if arg.label.startswith(CCD_WORKSPACES):
                    if arg.label not in workspaces:
                        workspaces[arg.label] = wp.empty_like(source)
                    copied_inputs[i] = workspaces[arg.label]
                    wp.copy(copied_inputs[i], source)
        first = int(expected[-2].numpy()[0])
        wp.copy(scratch[-2], expected[-2])
        wp.copy(scratch[-1], expected[-1])
        stage.launch(kernel, dict(kwargs, inputs=copied_inputs, outputs=scratch))
        result = original_launch(kernel, *args, **kwargs)
        stop = int(expected[-2].numpy()[0])
        np.testing.assert_array_equal(scratch[-2].numpy(), [stop])
        np.testing.assert_array_equal(scratch[-1].numpy(), expected[-1].numpy())
        np.testing.assert_array_equal(count.numpy(), original_count.numpy())
        if stop > data.naconmax:
            raise RuntimeError("The replay overfilled the convex output buffer")
        if first != stop:
            compare_contacts(scratch, expected, first, stop)
            pair = "–".join(SHAPES[kind] for kind in geometry_pair(kernel))
            contacts[pair] += stop - first
        launches += 1
        return result

    try:
        if epa_scratch_reference is not None:
            epa_reference = ConvexSupportStage(data, report, epa_scratch_reference)
        rng = np.random.default_rng(157)
        with patch.object(wp, "launch", dispatch):
            for step in range(STEPS):
                if step % 4 == 0:
                    wp.copy(data.ctrl, wp.array(rng.uniform(-1, 1, data.ctrl.shape).astype(np.float32)))
                mjw.step(engine, data)
        if launches != STEPS * 5:
            raise RuntimeError("Expected five convex launches per physics step")
        if self_contact and (not contacts["capsule–mesh"] or not contacts["mesh–mesh"]):
            raise RuntimeError("The self-contact rollout must exercise capsule–mesh and mesh–mesh publication")
        overlaps = verify_overlaps(stage, engine, cases, epa_loop, epa_reference=epa_reference,
                                   verify_manifold_workspace=manifold_clip)
        overflow = verify_overlaps(stage, engine, cases, epa_loop, horizon_capacity=2,
                                   epa_reference=epa_reference) if epa_loop else {}
        exhausted = verify_overlaps(stage, engine, cases, workspace_capacity=0) if ccd_pair else {}
        margined = verify_overlaps(stage, engine, cases, verify_manifold_workspace=True,
                                   with_margin=True) if manifold_faces else {}
        box_faces = {}
        if manifold_faces:
            box, = (kernel for kernel in cases if geometry_pair(kernel) == (6, 6))
            box_faces = verify_overlaps(stage, engine, {box: cases[box]}, verify_manifold_workspace=True,
                                        directed_box_faces=True)
        return dict(overlap_probes=overlaps, horizon_probes=overflow, margin_probes=margined,
                    box_face_probes=box_faces, workspace_probes=exhausted, **evidence())
    except (AssertionError, RuntimeError):
        print(json.dumps(evidence()), flush=True)
        raise
    finally:
        if epa_reference is not None:
            epa_reference.close()
        stage.close()


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("compiler", type=Path)
    parser.add_argument("msl", type=Path)
    parser.add_argument("output", type=Path)
    parser.add_argument("deployment", type=Path)
    parser.add_argument("xml", type=Path)
    parser.add_argument("--generated", type=Path)
    parser.add_argument("--worlds", type=int)
    parser.add_argument("--deterministic", action="store_true")
    parser.add_argument("--audit", action="store_true")
    parser.add_argument("--simplex", action="store_true", help="Replay the generated GJK simplex operators")
    parser.add_argument("--gjk-direction", action="store_true", help="Replay the generated GJK search direction")
    parser.add_argument("--gjk-loop", action="store_true", help="Replay the generated GJK loop arithmetic")
    parser.add_argument("--audit-gjk-loop", action="store_true", help="Audit complete GJK results against captured CUDA")
    parser.add_argument("--epa-affine", action="store_true", help="Replay the generated EPA affine coordinates")
    parser.add_argument("--epa-face", action="store_true", help="Replay the generated EPA face projection")
    parser.add_argument("--epa-seed", action="store_true", help="Replay generated EPA initialization and simplex faces")
    parser.add_argument("--ccd-phase", action="store_true", help="Replay generated GJK and EPA phase dispatch")
    parser.add_argument("--ccd-publish", action="store_true", help="Replay generated convex contact publication")
    parser.add_argument("--ccd-pair", action="store_true", help="Replay generated convex pair evaluation and margins")
    parser.add_argument("--epa-loop", action="store_true", help="Replay the generated EPA expansion arithmetic")
    parser.add_argument("--epa-witness", action="store_true", help="Replay the generated rigid EPA witnesses")
    parser.add_argument("--audit-epa-witness", action="store_true", help="Audit EPA witnesses against captured CUDA")
    parser.add_argument("--manifold-clip", action="store_true", help="Replay the generated manifold clipping arithmetic")
    parser.add_argument("--manifold-features", action="store_true", help="Replay generated manifold features and clipping")
    parser.add_argument("--manifold-faces", action="store_true", help="Replay generated box and mesh faces and witness margins")
    parser.add_argument("--manifold-normals", action="store_true", help="Replay generated face and edge normal arithmetic")
    parser.add_argument("--manifold-candidates", action="store_true", help="Replay the Rumoca manifold candidate traversal")
    parser.add_argument("--manifold-contact", action="store_true", help="Replay the Rumoca manifold contact schedule")
    parser.add_argument("--epa-scratch-reference", type=Path,
                        help="Matching CCD binaries to use as the EPA scratch reference")
    parser.add_argument("--self-contact", action="store_true", help="Start from the pinned upper body contact pose")
    args = parser.parse_args()
    args.manifold_candidates |= args.manifold_contact
    args.manifold_normals |= args.manifold_candidates
    args.manifold_faces |= args.manifold_normals
    args.manifold_features |= args.manifold_faces
    args.manifold_clip |= args.manifold_features
    args.ccd_publish |= args.ccd_pair
    args.ccd_phase |= args.ccd_publish
    if args.ccd_phase:
        args.gjk_loop = args.epa_loop = args.epa_seed = args.epa_witness = True
    args.gjk_loop |= args.audit_gjk_loop
    if args.gjk_loop:
        args.audit_gjk_loop |= args.audit
        args.simplex = args.gjk_direction = True
    if args.epa_loop:
        args.epa_affine = args.epa_face = True
    elif args.epa_scratch_reference is not None:
        parser.error("--epa-scratch-reference requires --epa-loop")
    args.epa_witness |= args.audit_epa_witness
    args.epa_face |= args.epa_seed
    if args.epa_witness:
        args.epa_affine = True
        args.audit_epa_witness |= args.audit
    args.compiler = args.compiler.resolve()
    args.msl = args.msl.resolve()
    check_gpu_versions()
    report = json.loads(args.deployment.read_text())
    worlds = report["worlds"] if args.worlds is None else args.worlds
    if (worlds < 1 or report["scene"] != "collision" or report["fixture"]["cuda_sm"] != SM
            or hashlib.sha256(args.xml.read_bytes()).hexdigest() != report["model_sha256"]):
        parser.error("Expected the pinned SONIC 089 convex collision deployment on sm86")
    with wp.ScopedDevice("cuda:0"):
        generated = args.generated.resolve() if args.generated else export(args, report)
        result = verify(
            generated, report, load(args.xml.resolve()), worlds, args.deterministic, args.audit,
            args.simplex, args.epa_affine, args.self_contact, args.audit_gjk_loop, args.epa_loop,
            args.epa_scratch_reference, args.audit_epa_witness, args.manifold_clip, args.manifold_faces,
            ccd_pair=args.ccd_pair,
        )
        print(json.dumps(result), flush=True)
        if args.audit_gjk_loop and any(not calls or any(mismatches)
                                      for calls, *mismatches in result["gjk_loop_audit"].values()):
            raise RuntimeError("The recorded CCD launches did not pass the GJK result bit comparison")
        if args.audit_epa_witness and any(not calls or mismatches
                                         for calls, mismatches, _, _ in result["epa_witness_audit"].values()):
            raise RuntimeError("The recorded CCD launches did not pass the EPA witness bit comparison")
        if args.audit:
            checked = [counts for kernel in result["support_audit"].values() for counts in kernel.values()]
            if not checked or any(point or index for _, point, index in checked):
                raise RuntimeError("The recorded CCD launches did not pass the support-point bit comparison")
            if args.simplex:
                checked = [counts for kernel in result["simplex_audit"].values() for counts in kernel.values()]
                if any(not calls or mismatches for calls, mismatches in checked):
                    raise RuntimeError("The recorded CCD launches did not pass the simplex bit comparison")
            if args.epa_affine and any(not calls or mismatches for calls, mismatches in result["affine_audit"].values()):
                raise RuntimeError("The recorded CCD launches did not pass the EPA affine bit comparison")


if __name__ == "__main__":
    main()
