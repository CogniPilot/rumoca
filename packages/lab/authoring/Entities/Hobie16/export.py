"""Export the open Hobie authoring file as the shared simulator GLB."""

from pathlib import Path
import sys

import bpy


def export_weave():
    """Cut holes into the depth-writing fabric, even above transparent water."""
    fabric = bpy.data.materials["Open-weave trampoline"]
    nodes = fabric.node_tree
    surface = next(node for node in nodes.nodes if node.type == "BSDF_PRINCIPLED")
    opacity = surface.inputs["Alpha"]
    source = opacity.links[0].from_socket
    cutoff = nodes.nodes.new("ShaderNodeMath")
    cutoff.operation = "GREATER_THAN"
    cutoff.inputs[1].default_value = 0.45
    nodes.links.new(source, cutoff.inputs[0])
    nodes.links.new(cutoff.outputs[0], opacity)


def export(output):
    export_weave()
    bpy.ops.export_scene.gltf(filepath=str(output), export_format="GLB", export_yup=True)


if __name__ == "__main__":
    export(Path(sys.argv[sys.argv.index("--") + 1]).resolve())
