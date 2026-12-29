"""Bake intermediate glTF maps from the two F-16 material source images."""
from argparse import ArgumentParser
from pathlib import Path

from PIL import Image, ImageChops, ImageEnhance, ImageFilter, ImageOps

parser = ArgumentParser(description=__doc__)
parser.add_argument("directory", type=Path, help="Working directory for the derived texture maps")
output = parser.parse_args().directory
output.mkdir(exist_ok=True, parents=True)
source = Path(__file__).resolve().parents[6] / "modelica/packs/RumPakStd/Entities/F16/Resources/Materials"
skin = Image.open(source / "painted-aluminum-v4-source.png").convert("RGB").resize((1024, 1024), Image.Resampling.LANCZOS)
# Remove the broad shading in the source before using it as reflectance.
broad = skin.filter(ImageFilter.GaussianBlur(93))
grain = ImageEnhance.Contrast(ImageChops.subtract(skin, broad, offset=128)).enhance(1.28)
for name, color in [("upper", (91, 100, 111)), ("lower", (157, 161, 164)),
                    ("forward", (132, 141, 150)), ("radome", (99, 104, 109))]:
    albedo = ImageChops.add(grain, Image.new("RGB", grain.size, color), offset=-128)
    albedo.save(output / f"painted-aluminum-{name}.jpg", quality=94)

height = ImageOps.grayscale(grain).filter(ImageFilter.GaussianBlur(0.55))
dx = height.filter(ImageFilter.Kernel((3, 3), (-1, 0, 1, -2, 0, 2, -1, 0, 1), scale=4, offset=128))
dy = height.filter(ImageFilter.Kernel((3, 3), (1, 2, 1, 0, 0, 0, -1, -2, -1), scale=4, offset=128))
Image.merge("RGB", (dx, dy, Image.new("L", dx.size, 255))).save(output / "painted-aluminum-normal.png")
height.point(lambda x: min(201, max(102, 145 - (x - 128) * 3))).save(output / "painted-aluminum-roughness.png")

# One physical finish per quarter of the source swatch. Use local differences
# for relief, keeping the color of the source independent of tangent normals.
atlas = Image.open(source / "cockpit-atlas.png").convert("RGB")
for index, (finish, roughness, strength) in enumerate([
    ("graphite", 170, 0.48), ("enamel", 128, 0.35),
    ("fleece", 232, 0.95), ("webbing", 203, 0.56),
]):
    w, h = atlas.width // 2, atlas.height // 2
    x, y = (index % 2) * w, (index // 2) * h
    swatch = atlas.crop((x + 6, y + 6, x + w - 6, y + h - 6)).resize((512, 512), Image.Resampling.LANCZOS)
    swatch.save(output / f"cabin-{finish}.jpg", quality=93)
    value = ImageOps.grayscale(swatch)
    relief = ImageChops.subtract(value, value.filter(ImageFilter.GaussianBlur(5)), offset=128)
    bump = relief.filter(ImageFilter.GaussianBlur(0.48))
    slopes = [bump.filter(ImageFilter.Kernel((3, 3), kernel, scale=1 / strength, offset=128))
              for kernel in [(-1, 0, 1, -2, 0, 2, -1, 0, 1), (1, 2, 1, 0, 0, 0, -1, -2, -1)]]
    Image.merge("RGB", (*slopes, Image.new("L", bump.size, 255))).save(output / f"cabin-{finish}-normal.png")
    relief.point(lambda v: max(0, min(255, roughness + 0.85 * (128 - v)))).save(
        output / f"cabin-{finish}-roughness.png")
