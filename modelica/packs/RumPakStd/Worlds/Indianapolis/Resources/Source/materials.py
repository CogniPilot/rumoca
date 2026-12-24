"""Build shared glTF textures from checked-in scans and original facade art."""


import numpy as np
from PIL import Image, ImageDraw, ImageFilter


GROUND_SCAN = {
    "Asphalt": ("asphalt_01", 2.1, (.93, .95, .98)),
    "Walks": ("concrete_pavement", 1.8, (1.17, 1.15, 1.12)),
}

SURFACE_SPANS = {name: data[1] for name, data in GROUND_SCAN.items()}
SURFACE_SPANS.update(Grass=5.8, Concrete=3.2)

# The atlas spans four bays and one storey, at dimensions measured in metres.
FACADE = {
    "Loft": (3.1, 3.55, (143, 90, 75)),
    "Office": (3.2, 3.65, (165, 156, 137)),
    "Glass tower": (2.5, 3.8, (108, 128, 139)),
    "House brick": (3.25, 3.0, (148, 91, 71)),
    "House siding": (3.7, 3.05, (160, 156, 134)),
    "Warehouse": (4.0, 4.2, (145, 141, 123)),
    "Retail": (4.0, 4.3, (135, 116, 96)),
}
STREET_LEVEL = {"Loft", "Office", "Glass tower"}


def read_scan(source, name, channel):
    with Image.open(source / f"{name}_{channel}_1k.jpg") as image:
        return image.convert("RGB")


def daylight_color(image, factors):
    values = np.asarray(image, dtype=np.float32) * factors
    return Image.fromarray(np.uint8(np.clip(values, 0, 255)))


def save_image(image, destination, name, quality=86):
    image.save(destination / name, quality=quality, optimize=True)
    return name


def ground_materials(source, destination):
    materials = {}
    for surface, (asset, _, tint) in GROUND_SCAN.items():
        stem = "indy-" + asset.replace("_", "-")
        color = daylight_color(read_scan(source, asset, "diff"), tint)
        normal = read_scan(source, asset, "nor_gl")
        arm = read_scan(source, asset, "arm")
        channels = {}
        for role, image in (("color", color), ("normal", normal), ("arm", arm)):
            channels[role] = save_image(image, destination, f"{stem}-{role}.jpg", 85)
        channels["normalScale"] = {"Asphalt": .55, "Walks": .65}[surface]
        materials[surface] = channels
    return materials


def masonry_backdrop(style, masonry, base_color, rng, size):
    width, height = size
    if style in {"Loft", "House brick", "Retail"}:
        patch = daylight_color(masonry.resize((210, 210), Image.Resampling.LANCZOS), (.77, .57, .49))
        image = Image.new("RGB", size)
        for y in range(0, height, patch.height):
            for x in range(0, width, patch.width):
                image.paste(patch, (x, y))
        return image
    scale = rng.normal(0, 1.45, (height, width, 1))
    falloff = np.linspace(.96, 1.05, height)[:, None, None]
    image = Image.fromarray(np.uint8(np.clip(np.array(base_color) * falloff + scale, 0, 255)))
    draw = ImageDraw.Draw(image)
    if style == "House siding":
        for y in range(14, height, 17):
            draw.line((0, y, width, y), fill=(113, 111, 101), width=2)
            draw.line((0, y + 2, width, y + 2), fill=(188, 182, 162))
    if style in {"Office", "Warehouse"}:
        for y in (21, 86, 151, 216):
            draw.line((0, y, width, y), fill=(119, 114, 105), width=1)
    return image


def shade_glazing(image, rect, rng, storefront, tower):
    x, y, width, height = rect
    glass = np.empty((height, width, 3), dtype=np.float32)
    start = np.array([73, 92, 111] if tower else [70, 89, 104])
    end = np.array([26, 36, 43])
    sky = np.linspace(0, 1, height)[:, None]
    glass[:] = (start * (1 - sky) + end * sky)[:, None, :]
    glass += rng.uniform(-13, 13)
    # Broad skyline and awning reflections keep a pane from reading as a flat color.
    height_at_bay = rng.integers(int(.40 * height), int(.76 * height), size=5)
    for i, threshold in enumerate(height_at_bay):
        section = slice(i * width // 5, (i + 1) * width // 5)
        glass[threshold:, section] *= .75
    if storefront:
        glass[-max(6, height // 8):, :] *= np.array([1.23, 1.08, .92])
    image.paste(Image.fromarray(np.uint8(np.clip(glass, 0, 255))), (x, y))


def window(image, relief, gloss, box, style, rng):
    draw = ImageDraw.Draw(image)
    depth = ImageDraw.Draw(relief)
    roughness = ImageDraw.Draw(gloss)
    x, y, w, h = box
    storefront, tower = style == "Retail", style == "Glass tower"
    sash = 3 if tower else 5
    trim = (118, 127, 129) if tower else (151, 140, 125)
    draw.rectangle((x - 5, y - 4, x + w + 5, y + h + 6), fill=(48, 42, 36))
    draw.rectangle((x, y, x + w, y + h), fill=trim)
    depth.rectangle((x - 5, y - 4, x + w + 5, y + h + 6), fill=72)
    depth.rectangle((x, y, x + w, y + h), fill=163)
    shade_glazing(image, (x + sash, y + sash, w - 2 * sash, h - 2 * sash), rng, storefront, tower)
    glass = (x + sash, y + sash, x + w - sash, y + h - sash)
    depth.rectangle(glass, fill=99)
    roughness.rectangle(glass, fill=65 if tower or storefront else 103)
    if storefront or w >= 85:
        mullion = x + w // 2
        draw.line((mullion, y + 3, mullion, y + h - 3), fill=(68, 71, 69), width=4)
        depth.line((mullion, y + 3, mullion, y + h - 3), fill=144, width=4)
    if style not in {"Glass tower", "Warehouse"}:
        width = 4 if storefront else 7
        draw.rectangle((x - 7, y + h, x + w + 7, y + h + width), fill=(167, 157, 137))
        draw.line((x - 7, y + h + width, x + w + 7, y + h + width), fill=(79, 68, 56), width=2)
        depth.rectangle((x - 7, y + h, x + w + 7, y + h + width), fill=177)


def relief_normal(image):
    height = np.asarray(image, dtype=np.float32) / 255
    dx = (np.roll(height, -1, axis=1) - np.roll(height, 1, axis=1)) * 2.3
    dy = (np.roll(height, -1, axis=0) - np.roll(height, 1, axis=0)) * 2.3
    vectors = np.stack((-dx, dy, np.ones_like(dx)), axis=-1)
    vectors /= np.linalg.norm(vectors, axis=-1, keepdims=True)
    return Image.fromarray(np.uint8((vectors * .5 + .5) * 255))


def water_normal(destination):
    t = np.linspace(0, 2 * np.pi, 128, endpoint=False)
    x, y = np.meshgrid(t, t)
    swell = np.sin(3 * x + 9 * y + 1.2 * np.sin(2 * x - y))
    capillary = np.sin(11 * x - 19 * y + np.sin(4 * x + 2 * y))
    height = Image.fromarray(np.uint8(126 + 19 * swell + 7 * capillary))
    return save_image(relief_normal(height), destination, "indy-water-normal.png")


def surface_maps(source, destination, name, roughness, normal_scale):
    with Image.open(source / f"{name}.png") as image:
        color = np.asarray(image.convert("RGB").resize((1024, 1024), Image.Resampling.LANCZOS),
                           dtype=np.float32)
    # Blend opposite edges in a narrow band before deriving the matching linear maps.
    for axis in (0, 1):
        tile = np.swapaxes(color, 0, axis)
        ramp = (.5 * np.cos(np.linspace(0, np.pi / 2, 40)) ** 2)[:, None, None]
        blend = (tile[-40:][::-1] - tile[:40]) * ramp
        tile[:40] += blend
        tile[-40:] -= blend[::-1]
    albedo = Image.fromarray(np.uint8(np.clip(color, 0, 255)))
    luma = albedo.convert("L")
    smooth = np.asarray(luma.filter(ImageFilter.GaussianBlur(3)), dtype=np.float32)
    relief = (np.asarray(luma, dtype=np.float32) - smooth) / 255
    height = Image.fromarray(np.uint8(np.clip(127 + relief * 490, 0, 255)))
    arm = np.stack((.97 + relief * .65, roughness + relief * .45, np.zeros_like(relief)), axis=-1)
    channels = {
        "color": (albedo, "jpg"),
        "normal": (relief_normal(height), "png"),
        "arm": (Image.fromarray(np.uint8(np.clip(arm, 0, 1) * 255)), "png"),
    }
    return {**{role: save_image(image, destination, f"indy-{name}-{role}.{suffix}")
               for role, (image, suffix) in channels.items()}, "normalScale": normal_scale}


def facade_images(style, masonry):
    size = (768, 256)
    rng = np.random.default_rng(9148 + list(FACADE).index(style))
    color = masonry_backdrop(style, masonry, FACADE[style][2], rng, size)
    depth = Image.new("L", size, 126)
    rough = Image.new("L", size, 220)
    draw = ImageDraw.Draw(color)
    draw.line((0, 0, size[0], 0), fill=(85, 80, 75), width=5)
    for bay in range(4):
        x = bay * 192
        if style == "Glass tower":
            window(color, depth, rough, (x + 9, 22, 173, 186), style, rng)
        elif style == "Retail":
            window(color, depth, rough, (x + 12, 56, 162, 167), style, rng)
            draw.rectangle((x + 10, 22, x + 174, 46), fill=(53, 63, 64))
        elif style == "Warehouse":
            window(color, depth, rough, (x + 31, 40, 130, 67), style, rng)
            if bay % 2:
                draw.rectangle((x + 44, 147, x + 147, 242), fill=(100, 102, 97))
                for y in range(153, 243, 9):
                    draw.line((x + 44, y, x + 147, y), fill=(76, 77, 72))
        elif style.startswith("House"):
            window(color, depth, rough, (x + 54, 53, 77, 121), style, rng)
        else:
            for left in (24, 104):
                window(color, depth, rough, (x + left, 39 + 9 * (bay % 2), 62, 153), style, rng)
    relief = relief_normal(depth)
    arm = Image.merge("RGB", (Image.new("L", size, 255), rough, Image.new("L", size, 0)))
    return color, relief, arm


def material_library(source, destination):
    textures = source / "materials"
    materials = ground_materials(textures, destination)
    materials["Grass"] = surface_maps(textures, destination, "verge-grass", .88, .48)
    materials["Concrete"] = surface_maps(textures, destination, "bridge-concrete", .79, .29)
    materials["Water"] = {"normal": water_normal(destination), "normalScale": .62, "roughness": .31}
    masonry = read_scan(textures, "brick_wall_02", "diff")
    for style in FACADE:
        stem = "indy-facade-" + style.lower().replace(" ", "-")
        materials[style] = {role: save_image(image, destination, f"{stem}-{role}.jpg")
                            for role, image in zip(("color", "normal", "arm"), facade_images(style, masonry))}
        materials[style]["normalScale"] = .6
    bark = read_scan(textures, "tree_small_02", "branch_diff")
    materials["Tree bark"] = {"color": save_image(bark.resize((512, 512)), destination, "indy-tree-bark.jpg")}
    leaf = read_scan(textures, "tree_small_02", "leaves_diff")
    with Image.open(textures / "tree_small_02_leaves_alpha_1k.png") as alpha:
        leaf.putalpha(alpha.convert("L"))
    leaf = leaf.crop((0, 0, round(leaf.width * .49), leaf.height)).resize((384, 768), Image.Resampling.LANCZOS)
    materials["Leaves"] = {"color": save_image(leaf, destination, "indy-tree-leaves.png"), "alphaCutoff": .48}
    return materials
