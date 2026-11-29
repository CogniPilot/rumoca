#!/usr/bin/env python3
"""Build native adapters, replay one overlap fixture and measure the recorded trajectories."""

import argparse
import csv
import hashlib
import json
import math
import os
from pathlib import Path
from statistics import median
import subprocess
import tempfile
from time import perf_counter
from xml.etree import ElementTree as ET


HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[2]
DT, STEPS = .001, 2000
RADIUS, DISTANCE, MASS = .25, .30, 1.0
THRESHOLD = -.001


def run(command, cwd, env=None):
    result = subprocess.run(command, cwd=cwd, env=env, capture_output=True, text=True, check=False)
    if result.returncode:
        raise RuntimeError(f"{command[0]} exited {result.returncode}\n{result.stdout}\n{result.stderr}")
    return result


def build_modelica(args, build):
    env = os.environ.copy()
    paths = [str(ROOT)]
    setup = 'loadModel(Modelica, {"4.1.0"});'
    if args.msl:
        msl = args.msl.resolve()
        paths.insert(0, str(msl))
        for directory in ('Modelica', 'Modelica 4.1.0'):
            package = msl / directory / 'package.mo'
            if package.is_file():
                setup = f'loadFile({json.dumps(str(package))});'
                break
    if existing := env.get('OPENMODELICALIBRARY'):
        paths.append(existing)
    env['OPENMODELICALIBRARY'] = os.pathsep.join(paths)
    env.setdefault('MAKEFLAGS', '-j2')
    model = build / 'OverlapRecovery.mo'
    model.write_bytes((HERE / 'OverlapRecovery.mo.in').read_bytes())
    mos = build / 'build.mos'
    mos.write_text(f'''setCommandLineOptions("--std=3.6 -n=2");
{setup} getErrorString();
loadModel(Collision); getErrorString();
loadModel(MultiBodyLie); getErrorString();
loadFile({json.dumps(str(model))}); getErrorString();
buildModel(OverlapRecovery, stopTime={DT*STEPS}, numberOfIntervals={STEPS}, method="dassl", tolerance=1e-9,
  outputFormat="csv", variableFilter="time|xA.*|xB.*|vA.*|vB.*"); getErrorString();
''')
    report = run([args.omc, str(mos)], build, env)
    binary = build / 'OverlapRecovery'
    if not binary.is_file():
        raise RuntimeError(report.stdout + report.stderr)
    version = run([args.omc, '--version'], build).stdout.strip()
    override = f'-override=radius={RADIUS},initialDistance={DISTANCE},mass={MASS}'
    return [str(binary), override, '-noEventEmit'], f'OpenModelica {version}, 64-bit real, DASSL tolerance 1e-9'


def build_mujoco(args, build):
    sdk = args.mujoco_dir.resolve()
    library = sdk / 'lib' / 'libmujoco.so.4.0.1'
    if not library.is_file():
        library = sdk / library.name
    binary = build / 'mujoco-recovery'
    run([args.cc, '-O3', '-std=c11', '-Wall', '-Wextra', '-Werror', f'-I{sdk / "include"}',
         str(HERE / 'mujoco.c'), str(library), f'-Wl,-rpath,{library.parent}', '-lm', '-o', str(binary)], build)
    xml = build / 'overlap.xml'
    model = ET.Element('mujoco', model='overlap-recovery')
    ET.SubElement(model, 'option', gravity='0 0 0', timestep=str(DT), integrator='Euler', solver='Newton',
                  iterations='100', tolerance='1e-10')
    defaults = ET.SubElement(model, 'default')
    ET.SubElement(defaults, 'geom', type='sphere', size=str(RADIUS), mass=str(MASS), friction='0 0 0',
                  condim='1', margin='0', gap='0', solref='.02 1', solimp='.9 .95 .001 .5 2')
    world = ET.SubElement(model, 'worldbody')
    for name, east in (('a', -DISTANCE/2), ('b', DISTANCE/2)):
        body = ET.SubElement(world, 'body', name=name, pos=f'{east} 0 0')
        ET.SubElement(body, 'freejoint')
        ET.SubElement(body, 'geom')
    ET.ElementTree(model).write(xml, encoding='unicode')
    return [str(binary), str(xml), str(STEPS)]


def build_bullet(args, build):
    sdk = args.bullet_dir.resolve()
    binary = build / 'bullet-recovery'
    run([args.cxx, '-O3', '-std=c++17', '-ffp-contract=off', '-Wall', '-Wextra', '-Werror', '-isystem',
         str(sdk / 'include' / 'bullet'), str(HERE / 'bullet.cpp'), f'-L{sdk / "lib"}', f'-Wl,-rpath,{sdk / "lib"}',
         '-lBulletDynamics', '-lBulletCollision', '-lLinearMath', '-o', str(binary)], build)
    return [str(binary), *map(str, (DT, STEPS, RADIUS, DISTANCE, MASS))]


def build_rapier(args, build):
    target = Path(os.environ.get('CARGO_TARGET_DIR', build / 'rapier-target')).resolve()
    run([args.cargo, 'build', '--release', '--locked', '--jobs', '2', '--target-dir', str(target),
         '--manifest-path', str(HERE / 'rapier' / 'Cargo.toml')], build)
    return [str(target / 'release' / 'rapier-overlap-recovery'), *map(str, (DT, STEPS, RADIUS, DISTANCE, MASS))]


def trajectory(raw):
    """Use the agreed sample times and project every engine onto the same observables."""
    samples = {}
    for row in csv.DictReader(raw.splitlines()):
        timestamp = float(row['time'])
        index = round(timestamp / DT)
        if abs(timestamp - index * DT) > 1e-9 or not 0 <= index <= STEPS:
            continue
        fields = [tuple(float(row[f'{name}[{axis}]']) for axis in range(1, 4)) for name in ('xA', 'xB', 'vA', 'vB')]
        if not all(math.isfinite(value) for field in fields for value in field):
            raise ValueError(f'Nonfinite sphere state at t={timestamp}')
        samples[index] = fields
    if len(samples) != STEPS + 1:
        raise ValueError(f'Expected {STEPS+1} report samples, found {len(samples)}')
    x_a, x_b, v_a, v_b = samples[0]
    if (math.dist(x_a, (-DISTANCE/2, 0, 0)) > 1e-6 or math.dist(x_b, (DISTANCE/2, 0, 0)) > 1e-6
            or math.hypot(*v_a, *v_b) > 1e-9):
        raise ValueError('The sampled initial state differs from the shared fixture')

    rows = []
    initial_momentum = [MASS*(a+b) for a,b in zip(v_a, v_b)]
    for index in range(STEPS + 1):
        positions = samples[index][:2]
        v_a, v_b = samples[index][2:]
        momentum = [MASS*(a+b) for a,b in zip(v_a, v_b)]
        speed = max(math.hypot(*v_a), math.hypot(*v_b))
        gap = math.dist(*positions)-2*RADIUS
        geometric_speed = 0 if index == 0 else max(math.dist(a,b)/DT for a,b in zip(positions, samples[index-1][:2]))
        rows.append((index*DT, gap, speed, geometric_speed, math.dist(momentum, initial_momentum)))
    return rows


def record(command, build, output, label, repeats, version=None):
    raw_path = output / f'{label}-state.csv'
    elapsed = []
    for _ in range(repeats):
        start = perf_counter()
        result = run(command + [f'-r={raw_path}'] if label == 'modelica' else command, build)
        elapsed.append((perf_counter()-start)*1000)
        if label != 'modelica':
            raw_path.write_text(result.stdout)
    rows = trajectory(raw_path.read_text())
    with (output / f'{label}-trajectory.csv').open('w') as file:
        writer = csv.writer(file)
        writer.writerow(('time_s', 'gap_m', 'peak_body_speed_m_s', 'peak_body_displacement_speed_m_s', 'momentum_drift_kg_m_s'))
        writer.writerows(rows)
    return {
        'implementation': version or result.stderr.strip(),
        'initial_gap_m': rows[0][1],
        'gap_m_by_time_s': {str(i*DT): rows[i][1] for i in (1, 5, 10, 25, 50, 100, 200, 400, 1000, STEPS)},
        'first_sample_with_gap_at_least_minus_1mm_s': next((t for t, g, *_ in rows if g >= THRESHOLD), None),
        'peak_sampled_speed_m_s': max(row[2] for row in rows),
        'peak_displacement_speed_m_s': max(row[3] for row in rows),
        'integral_of_peak_body_speed_m': sum(DT*(a[2]+b[2])/2 for a,b in zip(rows, rows[1:])),
        'max_momentum_drift_kg_m_s': max(row[4] for row in rows),
        'process_wall_ms': {'median': median(elapsed), 'samples': elapsed},
    }


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--output', type=Path, required=True)
    parser.add_argument('--omc', default=os.environ.get('MODELICA_MODELS_OMC', 'omc'))
    parser.add_argument('--msl', type=Path, default=os.environ.get('MODELICA_MODELS_MSL'))
    parser.add_argument('--mujoco-dir', type=Path, default=os.environ.get('MUJOCO_DIR'))
    parser.add_argument('--bullet-dir', type=Path, default=os.environ.get('BULLET_DIR'))
    parser.add_argument('--rapier', action='store_true', help='build and run the pinned native Rapier adapter')
    parser.add_argument('--cargo', default=os.environ.get('CARGO', 'cargo'))
    parser.add_argument('--cc', default=os.environ.get('CC', 'cc'))
    parser.add_argument('--cxx', default=os.environ.get('CXX', 'c++'))
    parser.add_argument('--repeats', type=int, default=3)
    args = parser.parse_args()
    if args.repeats < 1:
        parser.error('--repeats must be positive')

    output = args.output.resolve()
    output.mkdir(parents=True, exist_ok=True)
    sources = [HERE/'run.py', HERE/'OverlapRecovery.mo.in', HERE/'mujoco.c', HERE/'bullet.cpp',
               ROOT/'Collision/package.mo', ROOT/'MultiBodyLie/Collision.mo', ROOT/'MultiBodyLie/package.mo']
    if args.rapier:
        sources += [HERE/'rapier'/name for name in ('Cargo.toml', 'Cargo.lock', 'src/main.rs')]
    report = {
        'fixture': {'radius_m': RADIUS, 'initial_center_distance_m': DISTANCE, 'each_mass_kg': MASS,
                    'sample_dt_s': DT, 'steps': STEPS, 'threshold_gap_m': THRESHOLD},
        'sources_sha256': {str(path.relative_to(ROOT)): hashlib.sha256(path.read_bytes()).hexdigest()
                           for path in sources},
        'runs': {},
    }
    with tempfile.TemporaryDirectory(prefix='world-contact-recovery-') as temporary:
        build = Path(temporary)
        modelica, version = build_modelica(args, build)
        report['runs']['modelica'] = record(modelica, build, output, 'modelica', args.repeats, version)
        if args.mujoco_dir:
            mujoco = build_mujoco(args, build)
            report['runs']['mujoco'] = record(mujoco, build, output, 'mujoco', args.repeats)
        if args.bullet_dir:
            bullet = build_bullet(args, build)
            for label, split in (('bullet-split', '1'), ('bullet-velocity', '0')):
                report['runs'][label] = record([*bullet, split], build, output, label, args.repeats)
        if args.rapier:
            rapier = build_rapier(args, build)
            report['runs']['rapier'] = record(rapier, build, output, 'rapier', args.repeats)
    summary = json.dumps(report, indent=2)
    (output / 'summary.json').write_text(summary+'\n')
    print(summary)


if __name__ == '__main__':
    main()
