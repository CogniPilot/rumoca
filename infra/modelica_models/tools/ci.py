#!/usr/bin/env python3
"""Cross-platform orchestration for Modelica tests and planning plots."""

from __future__ import annotations

import argparse
import csv
import json
import math
import os
from pathlib import Path
import re
import shutil
import subprocess
import sys
import tempfile
from typing import Sequence


OPENMODELICA_IMAGE = "openmodelica/openmodelica:v1.27.0-minimal"

# Packaged environments may provide absolute defaults. Native use relies on
# environment overrides or executable discovery through PATH.
DEFAULT_DOCKER = None
DEFAULT_OMC = None
DEFAULT_RUMOCA = None


class TaskError(RuntimeError):
    """An expected task failure with a concise user-facing message."""


def main(arguments: Sequence[str] | None = None) -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument(
        "command",
        nargs="?",
        default="test",
        choices=("test", "ci", "omc", "rumoca", "plots"),
        help="task to run (default: test)",
    )
    options = parser.parse_args(arguments)

    try:
        repository = find_repository_root(Path.cwd())
        if options.command in ("test", "ci"):
            run_command(
                [
                    sys.executable,
                    "-m",
                    "unittest",
                    "RumPakStd.Entities.Multirotor.Rdd2.Test.test_waypoint_qualification",
                    "tools.tests.test_eskf_throughput",
                    "tools.tests.test_openmodelica",
                ],
                repository,
                "Repository tool regression controls",
            )
        if options.command in ("test", "ci", "omc"):
            run_openmodelica_tests(repository)
        if options.command in ("test", "ci", "rumoca"):
            run_command(
                [
                    sys.executable,
                    "-m",
                    "unittest",
                    "discover",
                    "-s",
                    "tools/estimator_comparison",
                    "-p",
                    "test_*.py",
                ],
                repository,
                "Estimator scoring and IMU calibration regressions",
            )
            run_rumoca_tests(repository)
        if options.command in ("test", "ci", "plots"):
            run_planning_plots(repository)
    except (OSError, subprocess.CalledProcessError, TaskError) as error:
        print(f"modelica-models-ci: {error}", file=sys.stderr)
        return 1
    return 0


def find_repository_root(start: Path) -> Path:
    for directory in (start, *start.parents):
        if (directory / "Tests/run.mos").is_file() and (
            directory / "Entities/package.mo"
        ).is_file():
            return directory
    raise TaskError(f"could not find the repository root above {start}")


def run_openmodelica_tests(repository: Path) -> None:
    print("==> OpenModelica assertion suite", flush=True)
    run_omc_script(repository, "Tests/run.mos")
    run_omc_script(repository, "Tests/run-loglinear.mos")
    run_omc_script(repository, "Tests/run-position-loop.mos")
    run_omc_script(repository, "Tests/run-manual-guidance.mos")
    run_omc_script(repository, "Tests/run-rate-feedforward.mos")
    run_omc_script(repository, "Tests/run-horizon.mos")
    run_omc_script(repository, "Tests/run-observability-constraint.mos")
    run_omc_script(repository, "Tests/run-general-relativity.mos")
    run_omc_script(repository, "Tests/check-vehicle-boundaries.mos")


def run_rumoca_tests(repository: Path) -> None:
    print("==> Rumoca compiler checks", flush=True)
    rumoca = program("MODELICA_MODELS_RUMOCA", DEFAULT_RUMOCA, "rumoca")
    require_program(rumoca, "Rumoca")

    # Rumoca resolves libraries on MODELICAPATH, so Tests.All models that use
    # the Modelica Standard Library compile against the same pinned MSL as OMC.
    # Loading the MSL costs memory on every compile, so only this lowering gets it.
    msl_environment = os.environ.copy()
    msl_environment["MODELICAPATH"] = os.pathsep.join(
        filter(None, (str(modelica_library_root()), os.environ.get("MODELICAPATH")))
    )

    with tempfile.TemporaryDirectory(prefix="modelica-models-rumoca-") as temporary:
        output = Path(temporary)
        run_command(
            [
                rumoca,
                "compile",
                "Tests/package.mo",
                "--model",
                "Tests.All",
                "--source-root",
                str(repository),
                "--emit",
                "dae-json",
                "--output",
                str(output / "Tests.All.dae.json"),
            ],
            repository,
            "Rumoca DAE lowering for Tests.All",
            msl_environment,
        )
        # The Microduck assembly uses MSL rotational flanges, so its start-pose
        # check gets the MSL as well.
        run_command(
            [
                rumoca,
                "sim",
                "Tests/package.mo",
                "--model",
                "Tests.MicroduckTests.InitialPose",
                "--source-root",
                str(repository),
                "--t-end",
                "0.0",
                "--solver",
                "rk-like",
                "--output",
                str(output / "microduck-initial-pose.html"),
            ],
            repository,
            "Rumoca simulation for Tests.MicroduckTests.InitialPose",
            msl_environment,
        )
        check_eskf_throughput(repository, rumoca, output)
        # DAE and eFMI export can succeed even when the composed mission's
        # simulation event plan is invalid. Initialize the UKF missions here
        # so this compiler boundary fails before the long qualification runs.
        # The held-GPS seed fixture runs across multiple estimator ticks to
        # check covariance admission and prevent duplicate packet fusion.
        for model_file, model, end_time, filename in (
            ("Tests/package.mo", "Tests.LieGroupTests.SO2", "0.0", "SO2.html"),
            ("Tests/package.mo", "Tests.LieGroupTests.SE2", "0.0", "SE2.html"),
            (
                "Tests/package.mo",
                "Tests.CovarianceRootTests",
                "0.0",
                "covariance-root.html",
            ),
            (
                "Entities/Multirotor/Rdd2/Test/UkfWaypointMission.mo",
                "RumPakStd.Entities.Multirotor.Rdd2.Test.UkfWaypointMission",
                "0.0",
                "ukf-waypoint-init.html",
            ),
            (
                "Entities/Multirotor/Rdd2/Test/UkfGlobalWaypointMission.mo",
                "RumPakStd.Entities.Multirotor.Rdd2.Test.UkfGlobalWaypointMission",
                "0.0",
                "ukf-global-waypoint-init.html",
            ),
            (
                "Tests/package.mo",
                "Tests.StrapdownEstimatorInterfaceTests",
                "0.02",
                "strapdown-interface.html",
            ),
            (
                "Tests/package.mo",
                "Tests.StrapdownGpsSeedTests",
                "0.02",
                "strapdown-gps-seed.html",
            ),
            (
                "Tests/package.mo",
                "Tests.StrapdownGpsSeedTimestampTests",
                "0.02",
                "strapdown-gps-seed-timestamp.html",
            ),
        ):
            run_command(
                [
                    rumoca,
                    "sim",
                    model_file,
                    "--model",
                    model,
                    "--source-root",
                    str(repository),
                    "--t-end",
                    end_time,
                    "--solver",
                    "rk-like",
                    "--output",
                    str(output / filename),
                ],
                repository,
                f"Rumoca simulation for {model}",
            )

        named_models = (
            (
                "Entities/FixedWing/Cubs2/OuterLoop.mo",
                "RumPakStd.Entities.FixedWing.Cubs2.OuterLoop",
                "--target",
                "galec-production",
                "cubs2-controller",
            ),
            (
                "Entities/FixedWing/Cubs2/AvionicsPlant.mo",
                "RumPakStd.Entities.FixedWing.Cubs2.AvionicsPlant",
                "--emit",
                "dae-json",
                "cubs2-plant.dae.json",
            ),
            (
                "Entities/FixedWing/Cubs2/AvionicsSystem.mo",
                "RumPakStd.Entities.FixedWing.Cubs2.AvionicsSystem",
                "--emit",
                "dae-json",
                "cubs2-avionics-system.dae.json",
            ),
            (
                "Entities/FixedWing/Cubs2/Test/Scenarios.mo",
                "RumPakStd.Entities.FixedWing.Cubs2.Test.Scenarios.Mission",
                "--emit",
                "dae-json",
                "cubs2-mission.dae.json",
            ),
            (
                "Entities/Multirotor/Rdd2/Controller.mo",
                "RumPakStd.Entities.Multirotor.Rdd2.Controller",
                "--target",
                "galec-production",
                "rdd2-controller",
            ),
            (
                "Entities/Multirotor/Rdd2/NavigationEstimator.mo",
                "RumPakStd.Entities.Multirotor.Rdd2.NavigationEstimator",
                "--target",
                "galec-production",
                "rdd2-estimator",
            ),
            (
                "Tests/StrapdownEstimatorInterfaceTests.mo",
                "Tests.StrapdownEstimatorInterfaceTests",
                "--emit",
                "dae-json",
                "strapdown-estimator-interface.dae.json",
            ),
            (
                "Tests/SemiDirectBiasCorrectionReplay.mo",
                "Tests.SemiDirectBiasCorrectionReplay",
                "--target",
                "galec-production",
                "eskf-correction-kernel",
            ),
            (
                "Tests/CovarianceRootReplay.mo",
                "Tests.CovarianceRootReplay",
                "--target",
                "galec-production",
                "covariance-root-kernel",
            ),
            (
                "Tests/RawPredictionReplay.mo",
                "Tests.RawPredictionReplay",
                "--target",
                "galec-production",
                "raw-prediction-kernel",
            ),
            (
                "Tests/SquareRootCorrectionReplay.mo",
                "Tests.SquareRootCorrectionReplay",
                "--target",
                "galec-production",
                "square-root-correction-kernel",
            ),
            (
                "Tests/BarometerConsiderReplay.mo",
                "Tests.BarometerConsiderReplay",
                "--target",
                "galec-production",
                "barometer-consider-kernel",
            ),
            (
                "Estimation/FusionHorizon/OutputPredictor.mo",
                "Estimation.FusionHorizon.OutputPredictor",
                "--target",
                "galec-production",
                "fusion-horizon-output-predictor",
            ),
            (
                "Estimation/FusionHorizon/AidingBuffer.mo",
                "Estimation.FusionHorizon.AidingBuffer",
                "--target",
                "galec-production",
                "fusion-horizon-aiding-buffer",
            ),
            (
                "Estimation/StrapdownINS/UKF/Estimator.mo",
                "Estimation.StrapdownINS.UKF.Estimator",
                "--target",
                "galec-production",
                "strapdown-ukf-estimator",
            ),
            (
                "Entities/Multirotor/Rdd2/Plant.mo",
                "RumPakStd.Entities.Multirotor.Rdd2.Plant",
                "--emit",
                "dae-json",
                "rdd2-plant.dae.json",
            ),
            (
                "Entities/Multirotor/Rdd2/AvionicsSystem.mo",
                "RumPakStd.Entities.Multirotor.Rdd2.AvionicsSystem",
                "--emit",
                "dae-json",
                "rdd2-avionics-system.dae.json",
            ),
            (
                "Entities/Multirotor/Rdd2/Test/WaypointMission.mo",
                "RumPakStd.Entities.Multirotor.Rdd2.Test.WaypointMission",
                "--emit",
                "dae-json",
                "rdd2-waypoint-mission.dae.json",
            ),
            (
                "Entities/Multirotor/Rdd2/Test/ManualFlightMission.mo",
                "RumPakStd.Entities.Multirotor.Rdd2.Test.ManualFlightMission",
                "--emit",
                "dae-json",
                "rdd2-manual-flight-mission.dae.json",
            ),
        )
        for model_file, model_name, option, format_name, artifact in named_models:
            run_command(
                [
                    rumoca,
                    "compile",
                    model_file,
                    "--model",
                    model_name,
                    "--source-root",
                    str(repository),
                    option,
                    format_name,
                    "--output",
                    str(output / artifact),
                ],
                repository,
                f"Rumoca {format_name} compile for {model_name}",
            )

        check_eskf_native(repository, output)
        check_eskf_correction(repository, output)
        check_eskf_correction(repository, output, square_root=True)
        suffix = {"win32": ".dll", "darwin": ".dylib"}.get(sys.platform, ".so")
        run_command(
            [
                sys.executable,
                str(
                    repository
                    / "tools/estimator_comparison/check_correction_covariance.py"
                ),
                "--dense",
                str(output / ("eskf-correction-kernel" + suffix)),
                "--root",
                str(output / ("square-root-correction-kernel" + suffix)),
                "--output",
                str(output / "correction-joint-covariance.json"),
            ],
            repository,
            "Reject impossible ESKF error/noise covariances",
        )
        check_covariance_root(repository, output)
        check_barometer_consider(repository, output)
        check_raw_prediction(repository, output)
        check_horizon_native(repository, output)
        check_ukf_native(repository, rumoca, output)
        check_pin_dependent_lowering(repository, rumoca, output)



def validate_eskf_throughput(report: dict) -> float:
    """Reject missing measurements and the native-compilation performance cliff."""
    if not isinstance(report, dict):
        raise TaskError("ESKF benchmark returned no measurement object")
    seconds = report.get("hot_average_seconds")
    if (not isinstance(seconds, (int, float)) or isinstance(seconds, bool)
            or not math.isfinite(seconds) or seconds <= 0.0):
        raise TaskError("ESKF benchmark did not report finite positive execution time")
    final_time = report.get("last_final_time")
    points = report.get("last_points")
    if (not isinstance(final_time, (int, float))
            or not math.isclose(final_time, 0.1, abs_tol=1.0e-9)
            or not isinstance(points, int) or isinstance(points, bool) or points < 2):
        raise TaskError("ESKF benchmark did not complete the bounded simulation")
    # A generous CI-host budget catches the >40x interpreter regression. It
    # excludes preparation and is not a realtime or vehicle qualification.
    if seconds > 5.0:
        raise TaskError(f"ESKF execution exceeded its 5 s budget: {seconds:.3f} s")
    return seconds


def check_eskf_throughput(repository: Path, rumoca: str, output: Path) -> None:
    print("    Bounded ESKF native throughput regression", flush=True)
    command = [rumoca, "sim", "bench", "-c",
               "Entities/Multirotor/Rdd2/Test/rumoca-scenario.waypoint-mocap.toml",
               "--t-end", "0.1", "--warmups", "0", "--iterations", "1",
               "--json", "--cache-dir", str(output / "eskf-benchmark-cache")]
    try:
        result = subprocess.run(command, cwd=repository, text=True,
                                capture_output=True, timeout=180,
                                env={**os.environ, "RAYON_NUM_THREADS": "1"})
    except subprocess.TimeoutExpired as error:
        raise TaskError("ESKF benchmark exceeded its 180 s preparation/run limit") from error
    if result.returncode:
        print(result.stderr, file=sys.stderr, end="")
        result.check_returncode()
    try:
        report = json.loads(result.stdout)
    except json.JSONDecodeError as error:
        raise TaskError("ESKF benchmark returned no valid JSON measurement") from error
    seconds = validate_eskf_throughput(report)
    print(f"    ESKF: 0.1 simulated seconds in {seconds:.3f} execution seconds",
          flush=True)


def check_eskf_native(repository: Path, output: Path) -> None:
    """Check simultaneous corrections through the actual deployment export."""
    compiler = program("MODELICA_MODELS_CC", None, "cc")
    require_program(compiler, "C99 compiler for the ESKF aiding regression")
    code = output / "rdd2-estimator/Vehicles_Rdd2_NavigationEstimator/ProductionCode"
    objects = []
    for source in ("Vehicles_Rdd2_NavigationEstimator", "rumoca_galec_kernels"):
        object_file = output / (source + ".o")
        run_command(
            [
                compiler,
                "-std=c99",
                "-O2",
                "-I" + str(code),
                "-c",
                str(code / (source + ".c")),
                "-o",
                str(object_file),
            ],
            repository,
            "Build ESKF generated C " + source,
        )
        objects.append(str(object_file))
    for probe, defines in (
        ("eskf_aiding", []),
        ("barometer_datum", []),
        ("barometer_consider_datum", []),
        ("barometer_consider_datum", ["-DJOINT_BAROMETER_BIAS"]),
    ):
        label = probe + ("-joint" if defines else "")
        executable = output / (label + "-test.exe")
        run_command(
            [
                compiler,
                "-std=c99",
                "-O2",
                *defines,
                "-I" + str(code),
                str(repository / "tools/estimator_comparison" / (probe + ".c")),
                *objects,
                "-lm",
                "-o",
                str(executable),
            ],
            repository,
            "Build ESKF generated C regression " + label,
        )
        run_command([str(executable)], repository, "ESKF generated C " + label)


def check_eskf_correction(
    repository: Path, output: Path, square_root: bool = False
) -> None:
    """Compare deployment corrections with an independent float64 reference."""
    compiler = program("MODELICA_MODELS_CC", None, "cc")
    require_program(compiler, "C99 compiler for the ESKF correction regression")
    probe = "square-root-correction" if square_root else "eskf-correction"
    model = (
        "SquareRootCorrectionReplay"
        if square_root
        else "SemiDirectBiasCorrectionReplay"
    )
    bridge = "square_root_correction.c" if square_root else "semidirect_correction.c"
    code = output / f"{probe}-kernel/Tests_{model}/ProductionCode"
    suffix = {"win32": ".dll", "darwin": ".dylib"}.get(sys.platform, ".so")
    library = output / (probe + "-kernel" + suffix)
    run_command(
        [
            compiler,
            "-std=c99",
            "-O2",
            "-pipe",
            "-fPIC",
            "-dynamiclib" if sys.platform == "darwin" else "-shared",
            "-I" + str(code),
            str(repository / "tools/estimator_comparison" / bridge),
            str(code / f"Tests_{model}.c"),
            str(code / "rumoca_galec_kernels.c"),
            "-lm",
            "-o",
            str(library),
        ],
        repository,
        "Build ESKF generated C correction regression",
    )
    for seed in (20261007, 911):
        run_command(
            [
                sys.executable,
                str(
                    repository
                    / "tools/estimator_comparison/check_semidirect_correction.py"
                ),
                "--library",
                str(library),
                "--seed",
                str(seed),
                "--output",
                str(output / f"{probe}-{seed}.json"),
            ],
            repository,
            f"Independent ESKF correction regression, seed {seed}",
        )


def check_barometer_consider(repository: Path, output: Path) -> None:
    compiler = program("MODELICA_MODELS_CC", None, "cc")
    require_program(compiler, "C99 compiler for pressure-datum regression")
    code = (
        output
        / "barometer-consider-kernel/Tests_BarometerConsiderReplay/ProductionCode"
    )
    suffix = {"win32": ".dll", "darwin": ".dylib"}.get(sys.platform, ".so")
    library = output / ("barometer-consider-kernel" + suffix)
    run_command(
        [
            compiler,
            "-std=c99",
            "-O2",
            "-pipe",
            "-fPIC",
            "-dynamiclib" if sys.platform == "darwin" else "-shared",
            "-I" + str(code),
            str(repository / "tools/estimator_comparison/barometer_consider.c"),
            str(code / "Tests_BarometerConsiderReplay.c"),
            str(code / "rumoca_galec_kernels.c"),
            "-lm",
            "-o",
            str(library),
        ],
        repository,
        "Build generated pressure-datum consider regression",
    )
    for checker, label in (
        ("check_barometer_consider", "barometer-consider"),
        ("check_joint_barometer", "joint-barometer"),
    ):
        for seed in (20261008, 911):
            run_command(
                [
                    sys.executable,
                    str(repository / "tools/estimator_comparison" / (checker + ".py")),
                    "--library",
                    str(library),
                    "--seed",
                    str(seed),
                    "--output",
                    str(output / f"{label}-{seed}.json"),
                ],
                repository,
                f"Independent {label} regression, seed {seed}",
            )


def check_raw_prediction(repository: Path, output: Path) -> None:
    compiler = program("MODELICA_MODELS_CC", None, "cc")
    require_program(compiler, "C99 compiler for raw ESKF prediction")
    code = output / "raw-prediction-kernel/Tests_RawPredictionReplay/ProductionCode"
    suffix = {"win32": ".dll", "darwin": ".dylib"}.get(sys.platform, ".so")
    library = output / ("raw-prediction-kernel" + suffix)
    run_command(
        [
            compiler,
            "-std=c99",
            "-O2",
            "-pipe",
            "-fPIC",
            "-dynamiclib" if sys.platform == "darwin" else "-shared",
            "-I" + str(code),
            str(repository / "tools/estimator_comparison/raw_prediction.c"),
            str(code / "Tests_RawPredictionReplay.c"),
            str(code / "rumoca_galec_kernels.c"),
            "-lm",
            "-o",
            str(library),
        ],
        repository,
        "Build raw ESKF prediction regression",
    )
    for seed in (20261007, 20271008):
        run_command(
            [
                sys.executable,
                str(repository / "tools/estimator_comparison/check_raw_prediction.py"),
                "--library",
                str(library),
                "--seed",
                str(seed),
                "--output",
                str(output / f"raw-prediction-{seed}.json"),
            ],
            repository,
            f"Independent raw prediction regression, seed {seed}",
        )


def check_covariance_root(repository: Path, output: Path) -> None:
    """Check float32 QR factors, including the captured failing covariance reset."""
    compiler = program("MODELICA_MODELS_CC", None, "cc")
    require_program(compiler, "C99 compiler for the covariance-root regression")
    code = output / "covariance-root-kernel/Tests_CovarianceRootReplay/ProductionCode"
    suffix = {"win32": ".dll", "darwin": ".dylib"}.get(sys.platform, ".so")
    library = output / ("covariance-root-kernel" + suffix)
    run_command(
        [
            compiler,
            "-std=c99",
            "-O2",
            "-pipe",
            "-fPIC",
            "-dynamiclib" if sys.platform == "darwin" else "-shared",
            "-I" + str(code),
            str(repository / "tools/estimator_comparison/covariance_root.c"),
            str(code / "Tests_CovarianceRootReplay.c"),
            str(code / "rumoca_galec_kernels.c"),
            "-lm",
            "-o",
            str(library),
        ],
        repository,
        "Build generated C covariance-root regression",
    )
    for seed in (20271007, 20271008):
        run_command(
            [
                sys.executable,
                str(repository / "tools/estimator_comparison/check_covariance_root.py"),
                "--library",
                str(library),
                "--seed",
                str(seed),
                "--output",
                str(output / f"covariance-root-{seed}.json"),
            ],
            repository,
            f"Independent covariance-root regression, seed {seed}",
        )


def check_horizon_native(repository: Path, output: Path) -> None:
    """Check horizon epochs in float32 through startup, reset and a long replay."""
    compiler = program("MODELICA_MODELS_CC", None, "cc")
    require_program(compiler, "C99 compiler for the horizon epoch regression")
    code = (
        output
        / "fusion-horizon-output-predictor/Estimation_FusionHorizon_OutputPredictor/ProductionCode"
    )
    executable = output / "horizon-epoch-test.exe"
    run_command(
        [
            compiler,
            "-std=c99",
            "-O2",
            "-pipe",
            "-I" + str(code),
            str(repository / "tools/estimator_comparison/horizon_epoch.c"),
            str(code / "Estimation_FusionHorizon_OutputPredictor.c"),
            str(code / "rumoca_galec_kernels.c"),
            "-lm",
            "-o",
            str(executable),
        ],
        repository,
        "Build horizon generated C epoch regression",
    )
    run_command([str(executable)], repository, "Horizon generated C epoch regression")


def check_ukf_native(repository: Path, rumoca: str, output: Path) -> None:
    """Check generated prediction numerics, not just schema-valid export."""
    compiler = program("MODELICA_MODELS_CC", None, "cc")
    require_program(compiler, "C99 compiler for the UKF codegen regression")
    export = output / "ukf-hover"
    run_command(
        [
            rumoca,
            "compile",
            "Tests/UKFHoverCodegen.mo",
            "--model",
            "Tests.UKFHoverCodegen",
            "--source-root",
            str(repository),
            "--target",
            "galec-production",
            "--output",
            str(export),
        ],
        repository,
        "Rumoca UKF hover code generation",
    )
    code = export / "Tests_UKFHoverCodegen" / "ProductionCode"
    executable = output / "ukf-hover-test.exe"
    run_command(
        [
            compiler,
            "-std=c99",
            "-O2",
            "-I" + str(code),
            str(repository / "tools/estimator_comparison/ukf_hover.c"),
            str(code / "Tests_UKFHoverCodegen.c"),
            str(code / "rumoca_galec_kernels.c"),
            "-lm",
            "-o",
            str(executable),
        ],
        repository,
        "Build UKF generated C hover regression",
    )
    run_command([str(executable)], repository, "UKF generated C hover regression")


# Models that do not lower today for one identified upstream reason, recorded
# with the exact diagnostic and source location.
#
# This is not an ignore list. The entry fails the build if the model stops
# lowering for a DIFFERENT reason, which is the case an ignore list hides, and
# it says so plainly when the model starts lowering, which is the moment the
# entry should be promoted into named_models above and this table shrink.
#
# The pinned compiler reaches canonical DAE construction, where a fast sampled
# consumer cannot read a slower sampled producer. This ordinary discrete
# model is incorrectly treated as a cross-clock read.
# Diagnostic identities and source locations deliberately belong to this pin:
# changing the compiler or this assignment requires reviewing the boundary.
PIN_DEPENDENT_MODELS = (
    (
        "Estimation/FusionHorizon/HorizonEstimator.mo",
        "Estimation.FusionHorizon.HorizonEstimator",
        "identity 590 is not owned by clock identity 0",
        "Estimation/FusionHorizon/HorizonEstimator.mo:259:5",
        "filterPositionHeld_m := filter.estimate.positionWorldEnu_m",
    ),
)


def check_pin_dependent_lowering(repository: Path, rumoca: str, output: Path) -> None:
    print("==> Rumoca composed-model lowering (pin dependent)", flush=True)
    for (
        model_file,
        model_name,
        expected_error,
        location,
        assignment,
    ) in PIN_DEPENDENT_MODELS:
        completed = subprocess.run(
            [
                rumoca,
                "compile",
                model_file,
                "--model",
                model_name,
                "--source-root",
                str(repository),
                "--emit",
                "dae-json",
                "--output",
                str(output / "pin-dependent.dae.json"),
            ],
            cwd=repository,
            capture_output=True,
            text=True,
        )
        if completed.returncode == 0:
            print(
                f"    {model_name} now lowers. The recorded compiler "
                "gap has closed: move this entry into named_models and delete "
                "it from PIN_DEPENDENT_MODELS.",
                flush=True,
            )
            continue
        diagnostics = re.sub(r"\x1b\[[0-9;]*m", "", completed.stdout + completed.stderr)
        if not all(
            marker in diagnostics
            for marker in ("[ED020]", expected_error, location, assignment)
        ):
            raise TaskError(
                f"{model_name} failed to lower for a reason that is NOT the "
                "recorded multi-rate sampled-read gap, so a new defect has "
                f"been introduced:\n{diagnostics}"
            )
        print(
            f"    {model_name} reaches the recorded multi-rate sampled-read "
            f"boundary at {location} ({expected_error})",
            flush=True,
        )


def run_planning_plots(repository: Path) -> None:
    print("==> Planning trajectory plots", flush=True)
    artifact_directory = repository / "artifacts/planning"
    artifact_directory.mkdir(parents=True, exist_ok=True)
    remove_files(artifact_directory)

    run_omc_script(repository, "Tests/plot-planning.mos")
    render_planning_plots(artifact_directory)

    expected = (
        "dubins_families_res.csv",
        "dubins_aircraft_flightplan_res.csv",
        "dubins_polynomial_examples_res.csv",
        "dubins_families.png",
        "dubins_aircraft_flightplan.png",
        "dubins_polynomial_continuity.png",
        "dubins_bank_angle.png",
        "dubins_polynomial_paper_examples.png",
    )
    for filename in expected:
        require_nonempty_file(artifact_directory / filename)
    remove_build_products(artifact_directory)


def modelica_library_root() -> Path:
    configured = os.environ.get("MODELICA_MODELS_MSL")
    if not configured:
        raise TaskError(
            "MSL 4.1.0 is required: use 'nix run . -- test' or set "
            "MODELICA_MODELS_MSL to the extracted pinned release"
        )
    root = Path(configured).resolve()
    for relative in ("Modelica 4.1.0/package.mo",
                     "ModelicaServices 4.1.0/package.mo", "Complex.mo"):
        try:
            with (root / relative).open("rb") as stream:
                if not stream.read(1):
                    raise TaskError(f"MSL 4.1.0 file is empty: {root / relative}")
        except OSError as error:
            raise TaskError(f"MSL 4.1.0 file is not readable: {root / relative}") from error
    return root


def run_omc_script(repository: Path, script: str) -> None:
    msl = modelica_library_root()
    docker = program("MODELICA_MODELS_DOCKER", DEFAULT_DOCKER, "docker")
    if docker_daemon_is_available(docker):
        command = [docker, "run", "--rm"]
        if hasattr(os, "getuid") and hasattr(os, "getgid"):
            command.extend(("--user", f"{os.getuid()}:{os.getgid()}"))
        command.extend(
            (
                "--volume",
                f"{repository}:/workspace",
                "--volume",
                f"{msl}:/msl:ro",
                "--workdir",
                "/workspace",
                "--env",
                "OPENMODELICALIBRARY=/msl:/workspace",
                OPENMODELICA_IMAGE,
                "omc",
                script,
            )
        )
        run_command(command, repository, f"OpenModelica script {script}")
        return

    omc = program("MODELICA_MODELS_OMC", DEFAULT_OMC, "omc")
    if executable_exists(omc):
        environment = os.environ.copy()
        inherited_library = environment.get("OPENMODELICALIBRARY", "")
        environment["OPENMODELICALIBRARY"] = os.pathsep.join(
            path for path in (str(msl), str(repository), inherited_library) if path
        )
        run_command(
            (omc, script),
            repository,
            f"OpenModelica script {script}",
            environment,
        )
        return

    raise TaskError(
        "OpenModelica requires a working Docker daemon or a local 'omc' executable"
    )


def run_command(
    command: Sequence[str],
    working_directory: Path,
    label: str,
    environment: dict[str, str] | None = None,
) -> None:
    print(f"    {label}", flush=True)
    subprocess.run(
        command,
        cwd=working_directory,
        env=environment,
        check=True,
    )


def program(environment: str, packaged: str | None, fallback: str) -> str:
    return os.environ.get(environment) or packaged or fallback


def executable_exists(executable: str) -> bool:
    path = Path(executable)
    return (
        path.is_file()
        if path.parent != Path(".")
        else shutil.which(executable) is not None
    )


def require_program(executable: str, label: str) -> None:
    if not executable_exists(executable):
        raise TaskError(f"{label} executable not found: {executable}")


def docker_daemon_is_available(docker: str) -> bool:
    if not executable_exists(docker):
        return False
    return (
        subprocess.run(
            (docker, "info"),
            stdin=subprocess.DEVNULL,
            stdout=subprocess.DEVNULL,
            stderr=subprocess.DEVNULL,
            check=False,
        ).returncode
        == 0
    )


def remove_files(directory: Path) -> None:
    for path in directory.iterdir():
        if path.is_file():
            path.unlink()


def remove_build_products(directory: Path) -> None:
    for path in directory.iterdir():
        if path.is_file() and path.suffix not in (".csv", ".png"):
            path.unlink()


def require_nonempty_file(path: Path) -> None:
    if not path.is_file() or path.stat().st_size == 0:
        raise TaskError(f"expected nonempty artifact {path}")


def read_csv_columns(path: Path) -> dict[str, list[float]]:
    with path.open(newline="", encoding="utf-8") as stream:
        reader = csv.DictReader(stream)
        if reader.fieldnames is None:
            raise TaskError(f"CSV file has no header: {path}")
        columns = {name: [] for name in reader.fieldnames}
        for row in reader:
            for name in reader.fieldnames:
                columns[name].append(float(row[name]))
    return columns


def render_planning_plots(directory: Path) -> None:
    try:
        import matplotlib

        matplotlib.use("Agg")
        import matplotlib.pyplot as plt
    except ImportError as error:
        raise TaskError(
            "planning plots require Matplotlib; install the project tools with "
            "'python -m pip install -e .'"
        ) from error

    families = read_csv_columns(directory / "dubins_families_res.csv")
    figure, axes = plt.subplots(figsize=(10, 6.25), dpi=160, layout="constrained")
    for name in ("lsl", "rsr", "lsr", "rsl", "rlr", "lrl"):
        axes.plot(
            families[f"{name}.x"],
            families[f"{name}.y"],
            linewidth=2,
            label=name.upper(),
        )
    configure_path_axes(axes, "All Six Dubins Path Families")
    axes.legend(loc="center left", bbox_to_anchor=(1.02, 0.5))
    figure.savefig(directory / "dubins_families.png")
    plt.close(figure)

    trajectory = read_csv_columns(directory / "dubins_aircraft_flightplan_res.csv")
    leg_indices = sorted(
        int(match.group(1))
        for name in trajectory
        if (match := re.fullmatch(r"leg\[(\d+)\]\.nominalX", name))
    )
    if not leg_indices:
        raise TaskError("flight-plan CSV contains no trajectory legs")
    legs = tuple(f"leg[{index}]" for index in leg_indices)
    leg_lengths = [trajectory[f"{leg}.nominalPathDistance"][-1] for leg in legs]
    waypoint_distances = [0.0]
    for leg_length in leg_lengths:
        waypoint_distances.append(waypoint_distances[-1] + leg_length)
    closed_flightplan = (
        math.hypot(
            trajectory[f"{legs[0]}.nominalX"][0]
            - trajectory[f"{legs[-1]}.nominalX"][-1],
            trajectory[f"{legs[0]}.nominalY"][0]
            - trajectory[f"{legs[-1]}.nominalY"][-1],
        )
        < 1.0e-8
    )
    figure, axes = plt.subplots(figsize=(10, 6.25), dpi=160, layout="constrained")
    for index, leg in enumerate(legs):
        axes.plot(
            trajectory[f"{leg}.nominalX"],
            trajectory[f"{leg}.nominalY"],
            color="#d95f02",
            linewidth=2.5,
            linestyle="--",
            label="Dubins plan (RLR/LRL disabled)" if index == 0 else None,
        )
        axes.plot(
            trajectory[f"{leg}.smoothX"],
            trajectory[f"{leg}.smoothY"],
            color="#1f78b4",
            linewidth=2.5,
            label="flyable Dubins-polynomial flight plan" if index == 0 else None,
        )
        final_waypoint = len(legs) + 1
        waypoint_label = (
            f"WP1 / WP{final_waypoint}"
            if index == 0 and closed_flightplan
            else f"WP{index + 1}"
        )
        add_boundary_pose(axes, trajectory, leg, 0, waypoint_label)
    if not closed_flightplan:
        add_boundary_pose(axes, trajectory, legs[-1], -1, f"WP{len(legs) + 1}")
    configure_path_axes(
        axes, "Figure-Eight Flight Plan with Coincident Center Waypoints"
    )
    axes.legend(loc="center left", bbox_to_anchor=(1.02, 0.5))
    figure.savefig(directory / "dubins_aircraft_flightplan.png")
    plt.close(figure)

    figure, axes = plt.subplots(
        2, 1, figsize=(10, 6.25), dpi=160, sharex=True, layout="constrained"
    )
    figure.suptitle(f"{len(legs)}-Leg Flyable Trajectory Continuity")
    for index, leg in enumerate(legs):
        mission_distance = [
            waypoint_distances[index] + value
            for value in trajectory[f"{leg}.nominalPathDistance"]
        ]
        axes[0].plot(
            mission_distance,
            trajectory[f"{leg}.curvature"],
            color="#1f78b4",
            linewidth=2,
        )
        axes[1].plot(
            mission_distance,
            trajectory[f"{leg}.curvatureDerivative"],
            color="#1f78b4",
            linewidth=2,
        )
    axes[0].set_title("Continuous curvature")
    axes[0].set_ylabel("curvature")
    axes[1].set_title("Continuous curvature derivative")
    axes[1].set_xlabel("nominal mission distance")
    axes[1].set_ylabel("curvature derivative")
    for axes_item in axes:
        axes_item.grid(True, color="#d9d9d9")
        for waypoint_distance in waypoint_distances[1:-1]:
            axes_item.axvline(
                waypoint_distance,
                color="#777777",
                linewidth=0.8,
                linestyle=":",
            )
    figure.savefig(directory / "dubins_polynomial_continuity.png")
    plt.close(figure)

    figure, axes = plt.subplots(figsize=(10, 6.25), dpi=160, layout="constrained")
    for index, leg in enumerate(legs):
        mission_distance = [
            waypoint_distances[index] + value
            for value in trajectory[f"{leg}.nominalPathDistance"]
        ]
        bank_angle_degrees = [
            math.degrees(value) for value in trajectory[f"{leg}.coordinatedBankAngle"]
        ]
        axes.plot(
            mission_distance,
            bank_angle_degrees,
            color="#1f78b4",
            linewidth=2,
        )
    axes.axhline(0.0, color="#202020", linewidth=1)
    for waypoint_distance in waypoint_distances[1:-1]:
        axes.axvline(
            waypoint_distance,
            color="#777777",
            linewidth=0.8,
            linestyle=":",
        )
    axes.set_title("Coordinated Bank-Angle Command (Positive Left, Negative Right)")
    axes.set_xlabel("nominal mission distance")
    axes.set_ylabel("bank angle [deg]")
    axes.grid(True, color="#d9d9d9")
    figure.savefig(directory / "dubins_bank_angle.png")
    plt.close(figure)

    examples = read_csv_columns(directory / "dubins_polynomial_examples_res.csv")
    figure, axes = plt.subplots(2, 2, figsize=(10, 8), dpi=160, layout="constrained")
    for case_index, axes_item in enumerate(axes.flat, start=1):
        prefix = f"case{case_index}"
        axes_item.plot(
            examples[f"{prefix}.nominalX"],
            examples[f"{prefix}.nominalY"],
            color="#202020",
            linewidth=2.2,
            linestyle="--",
            label="Dubins reference",
        )
        axes_item.plot(
            examples[f"{prefix}.smoothX"],
            examples[f"{prefix}.smoothY"],
            color="#2040d0",
            linewidth=2.4,
            label="optimized polynomial",
        )
        segment_index = examples[f"{prefix}.nominalSegmentIndex"]
        for junction_segment in (2, 3):
            junction_index = next(
                (
                    sample_index
                    for sample_index, value in enumerate(segment_index)
                    if int(value) == junction_segment
                ),
                None,
            )
            if junction_index is not None:
                axes_item.scatter(
                    (examples[f"{prefix}.nominalX"][junction_index],),
                    (examples[f"{prefix}.nominalY"][junction_index],),
                    color="#202020",
                    marker="x",
                    s=45,
                    zorder=5,
                )
        axes_item.set_title(f"({chr(96 + case_index)})")
        axes_item.set_aspect("equal", adjustable="datalim")
        axes_item.grid(True, color="#d9d9d9", linestyle=":")
    axes[0, 0].legend(loc="best")
    figure.suptitle("Jointly Optimized Dubins-Polynomial Examples")
    figure.supxlabel("east position")
    figure.supylabel("north position")
    figure.savefig(directory / "dubins_polynomial_paper_examples.png")
    plt.close(figure)


def configure_path_axes(axes: object, title: str) -> None:
    axes.set_title(title)
    axes.set_xlabel("east position")
    axes.set_ylabel("north position")
    axes.set_aspect("equal", adjustable="datalim")
    axes.grid(True, color="#d9d9d9")


def add_boundary_pose(
    axes: object,
    trajectory: dict[str, list[float]],
    leg: str,
    index: int,
    label: str,
) -> None:
    x = trajectory[f"{leg}.nominalX"][index]
    y = trajectory[f"{leg}.nominalY"][index]
    heading = trajectory[f"{leg}.nominalHeading"][index]
    axes.scatter((x,), (y,), color="#202020", s=30, zorder=5)
    axes.arrow(
        x,
        y,
        1.5 * math.cos(heading),
        1.5 * math.sin(heading),
        width=0.015,
        head_width=0.18,
        head_length=0.25,
        color="#202020",
        length_includes_head=True,
        zorder=4,
    )
    axes.annotate(label, (x, y), xytext=(6, 7), textcoords="offset points")


if __name__ == "__main__":
    raise SystemExit(main())
