"""Produce the F-16 exterior material's glTF texture inputs from its source albedo."""
from pathlib import Path

from PIL import Image, ImageChops, ImageEnhance, ImageFilter, ImageOps

HERE = Path(__file__).resolve().parent
skin = Image.open(HERE / "painted-aluminum-v3-source.png").convert("RGB").resize((768, 768), Image.Resampling.LANCZOS)
# Remove the broad shading in the source before using it as reflectance.
broad = skin.filter(ImageFilter.GaussianBlur(56))
grain = ImageEnhance.Contrast(ImageChops.subtract(skin, broad, offset=128)).enhance(0.9)
for name, color in [("upper", (111, 117, 124)), ("lower", (153, 156, 159)), ("radome", (119, 123, 128))]:
    albedo = ImageChops.add(grain, Image.new("RGB", grain.size, color), offset=-128)
    albedo.save(HERE / f"painted-aluminum-{name}.jpg", quality=90)

height = ImageOps.grayscale(grain).filter(ImageFilter.GaussianBlur(0.55))
dx = height.filter(ImageFilter.Kernel((3, 3), (-1, 0, 1, -2, 0, 2, -1, 0, 1), scale=4, offset=128))
dy = height.filter(ImageFilter.Kernel((3, 3), (1, 2, 1, 0, 0, 0, -1, -2, -1), scale=4, offset=128))
Image.merge("RGB", (dx, dy, Image.new("L", dx.size, 255))).save(HERE / "painted-aluminum-normal.png")
height.point(lambda x: min(188, max(136, 160 - (x - 128) * 2))).save(HERE / "painted-aluminum-roughness.png")
