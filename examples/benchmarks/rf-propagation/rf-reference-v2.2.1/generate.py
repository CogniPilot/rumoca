"""Record Sionna RT reference observations for future Modelica RF parity tests."""
import cmath
import json
import math
from importlib.metadata import version
from pathlib import Path
from tempfile import TemporaryDirectory

import mitsuba as mi

mi.set_variant("llvm_ad_mono_polarized")

import numpy as np
from sionna.rt import PathSolver, PlanarArray, Receiver, Transmitter, load_scene
from sionna.rt.rcs import ConstantRCSSensingTarget, RCSSolver


C = 299_792_458
WALL_X = 16
WALL_HALF_SIZE = 5
CARRIERS = (1.8e9, 3.5e9, 28e9)
SEED = 42


def write_wall(directory):
    path = Path(directory)
    (path / "wall.ply").write_text(f"""ply
format ascii 1.0
element vertex 4
property float x
property float y
property float z
element face 2
property list uchar int vertex_indices
end_header
{WALL_X} {-WALL_HALF_SIZE} {-WALL_HALF_SIZE}
{WALL_X} {WALL_HALF_SIZE} {-WALL_HALF_SIZE}
{WALL_X} {WALL_HALF_SIZE} {WALL_HALF_SIZE}
{WALL_X} {-WALL_HALF_SIZE} {WALL_HALF_SIZE}
3 0 1 2
3 0 2 3
""")
    scene_path = path / "scene.xml"
    scene_path.write_text("""<scene version="3.0.0">
    <bsdf type="itu-radio-material" id="mat-itu_concrete">
        <string name="type" value="concrete"/>
        <float name="thickness" value="0.2"/>
    </bsdf>
    <shape type="ply" id="wall">
        <string name="filename" value="wall.ply"/>
        <ref id="mat-itu_concrete"/>
    </shape>
</scene>
""")
    return str(scene_path)


def values(paths):
    valid = np.asarray(paths.valid).reshape(-1)
    if not valid.any():
        return None
    if valid.sum() != 1:
        raise ValueError(f"expected one path, found {valid.sum()}")
    coeff, delay = paths.cir(out_type="numpy", normalize_delays=False)
    gain = complex(coeff.reshape(-1)[valid][0])
    return {
        "delay_s": float(delay.reshape(-1)[valid][0]),
        "doppler_hz": float(np.asarray(paths.doppler).reshape(-1)[valid][0]),
        "power_gain": abs(gain) ** 2,
        "cir_at_zero": [gain.real, gain.imag],
    }


def simulate(carrier, radar, velocity, wall):
    scene = load_scene(wall)
    scene.frequency = carrier
    scene.tx_array = PlanarArray(num_rows=1, num_cols=1, polarization="V", pattern="iso")
    scene.rx_array = scene.tx_array
    rcs = 3
    distance = 48 if radar else 32
    scene.add(Transmitter("tx", position=[0, 0, 0]))
    scene.add(Receiver("rx", position=[0 if radar else distance, 0, 0],
                       velocity=[0 if radar else velocity, 0, 0]))
    wavelength = C / carrier
    if radar:
        scene.add(ConstantRCSSensingTarget("target", sigma=rcs, position=[distance, 0, 0],
                                           velocity=[velocity, 0, 0]))
        result = RCSSolver(deterministic=True)(
            scene, max_depth=1, buffer_size_per_sp=32, samples_per_sp=32,
            specular_reflection=False, refraction=False, seed=SEED)
        power = wavelength**2 * rcs / ((4 * math.pi)**3 * distance**4)
        path_length = 2 * distance
        length_rate = 2 * velocity
    else:
        result = PathSolver()(
            scene, max_depth=0, max_num_paths_per_src=32, samples_per_src=32,
            specular_reflection=False, diffuse_reflection=False, refraction=False,
            diffraction=False, seed=SEED)
        power = (wavelength / (4 * math.pi * distance))**2
        path_length = distance
        length_rate = velocity

    observed = values(result)
    expected = None
    if wall:
        assert observed is None, observed
    else:
        delay = path_length / C
        doppler = -length_rate / wavelength
        gain = math.sqrt(power) * cmath.exp(-2j * math.pi * carrier * delay)
        expected = {
            "delay_s": delay,
            "doppler_hz": doppler,
            "power_gain": power,
            "cir_at_zero": [gain.real, gain.imag],
        }
        assert observed is not None
        for key in ("delay_s", "doppler_hz", "power_gain"):
            assert math.isclose(observed[key], expected[key], rel_tol=2e-5), (key, observed, expected)
        observed_gain = complex(*observed["cir_at_zero"])
        assert abs(observed_gain - gain) / abs(gain) < 0.015, (observed, expected)

    return {
        "scene": "wall" if wall else "empty",
        "kind": "monostatic_point_reflector" if radar else "direct_link",
        "carrier_hz": carrier,
        "distance_m": distance,
        "radial_velocity_m_per_s": velocity,
        "radar_cross_section_m2": rcs if radar else None,
        "analytic": expected,
        "reference": observed,
    }


def main():
    assert version("sionna-rt") == "2.2.1"
    with TemporaryDirectory(prefix="rf-reference-wall-") as directory:
        wall = write_wall(directory)
        cases = [
            simulate(carrier, radar, velocity, scene)
            for carrier in CARRIERS
            for radar in (False, True)
            for velocity in (-6, 4)
            for scene in (None, wall)
        ]
    print(json.dumps({
        "sionna_rt": version("sionna-rt"),
        "mitsuba": version("mitsuba"),
        "drjit": version("drjit"),
        "numpy": version("numpy"),
        "variant": mi.variant(),
        "seed": SEED,
        "wall": {"x_m": WALL_X, "width_m": 2 * WALL_HALF_SIZE, "height_m": 2 * WALL_HALF_SIZE},
        "cases": cases,
    }, indent=2, allow_nan=False))


if __name__ == "__main__":
    main()
