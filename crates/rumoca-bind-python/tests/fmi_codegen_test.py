"""Installed-wheel FMI rendering through the public Model.codegen API.

These checks require the wheel's FMI feature. They do not build a native FMU
or a WebAssembly component; packaged-target runtime suites own those boundaries.
"""

from pathlib import Path, PurePosixPath
import tempfile
import uuid
import xml.etree.ElementTree as ET

import rumoca as rm

FIXTURE_ROOT = Path(__file__).resolve().parent / "fixtures"
TRANSLATION_UNITS = {
    "model.c", "rmc_rows.c", "rmc_isolators.c", "rmc_functions.c",
    "rmc_assign.c", "rmc_jacobian.c",
}


def _check_written(root: Path, files: dict[str, str], written: list[str]) -> None:
    # The publisher can canonicalize a temporary directory's ancestors.
    # Keep the rendered relative names exact under that physical root.
    base = root.resolve(strict=True)
    expected = {base / name for name in files}
    actual = {Path(path).resolve(strict=True) for path in written}
    assert len(written) == len(actual) == len(files), (written, expected)
    assert all(path.is_relative_to(base) for path in actual), (base, actual)
    assert actual == expected, (actual, expected)
    for name, content in files.items():
        assert (root / name).read_bytes() == content.encode("utf-8"), name


def test_written_destinations() -> None:
    with tempfile.TemporaryDirectory(prefix="rumoca-python-paths-") as temporary:
        parent = Path(temporary)
        root = parent / "out"
        root.mkdir()
        alias = root / ".." / "out"
        product = root / "model.c"
        product.write_bytes(b"model")
        files = {"model.c": "model"}
        written = [str(product.resolve(strict=True))]
        _check_written(alias, files, written)

        wrong = root / "other.c"
        outside = parent / "model.c"
        for copy in (wrong, outside):
            copy.write_bytes(b"model")
        for invalid in ([], written * 2, [str(wrong)], [str(outside)]):
            try:
                _check_written(alias, files, invalid)
            except AssertionError:
                continue
            raise AssertionError(f"accepted invalid written paths: {invalid}")


def _render(target: str, expected: set[str], fixture: str = "UsesLib.mo") -> dict[str, str]:
    advertised = next(item for item in rm.targets() if item.id == target)
    assert advertised.ir == "fmi"
    model = rm.Session(roots=[str(FIXTURE_ROOT / "Lib")]).load(
        FIXTURE_ROOT / fixture
    )
    result = model.codegen(target)
    assert isinstance(result, rm.CodegenResult)
    assert result.target == target
    pairs = list(result)
    files = dict(pairs)
    assert len(files) == len(pairs) == len(result), "paths must be unique"
    assert result.paths == [path for path, _ in pairs]
    assert set(files) == expected, (
        f"{target}: rendered source set {sorted(files)} does not match {sorted(expected)}"
    )
    assert [(file.path, file.content) for file in result.files] == pairs
    for path, content in pairs:
        relative = PurePosixPath(path)
        assert not relative.is_absolute() and ".." not in relative.parts
        assert isinstance(content, str) and content.strip(), path
    with tempfile.TemporaryDirectory(prefix="rumoca-python-fmi-") as temporary:
        root = Path(temporary)
        written = result.save_all(root)
        _check_written(root, files, written)
    return files


def _description(files: dict[str, str], version: str) -> ET.Element:
    root = ET.fromstring(files["modelDescription.xml"])
    assert root.tag == "fmiModelDescription"
    assert root.attrib["fmiVersion"] == version
    assert root.attrib["modelName"] == "UsesLib"
    identity = root.attrib["guid" if version == "2.0" else "instantiationToken"]
    issued = str(uuid.UUID(identity.strip("{}")))
    identifier = "Rumoca_" + issued.replace("-", "_")
    for interface in ["ModelExchange", "CoSimulation"]:
        node = root.find(interface)
        assert node is not None and node.attrib["modelIdentifier"] == identifier
    assert identifier + "_" in files["sources/model.h"]
    variables = root.find("ModelVariables")
    assert variables is not None
    assert {node.attrib["name"] for node in variables} == {
        "time", "gain", "x", "der(x)"
    }
    references = [node.attrib["valueReference"] for node in variables]
    assert len(set(references)) == len(references)
    return root


def test_codegen_fmi2_sources_and_metadata() -> None:
    expected = {"modelDescription.xml", "sources/model.h"}
    expected.update("sources/" + name for name in TRANSLATION_UNITS)
    files = _render("fmi2", expected)
    root = _description(files, "2.0")
    variables = list(root.find("ModelVariables"))
    by_name = {node.attrib["name"]: node for node in variables}
    assert float(by_name["gain"].find("Real").attrib["start"]) == 2.0
    assert float(by_name["x"].find("Real").attrib["start"]) == 1.0
    derivative = by_name["der(x)"].find("Real")
    state_index = variables.index(by_name["x"]) + 1
    assert int(derivative.attrib["derivative"]) == state_index
    for interface in ["ModelExchange", "CoSimulation"]:
        sources = root.findall(interface + "/SourceFiles/File")
        assert {node.attrib["name"] for node in sources} == TRANSLATION_UNITS
    assert "fmi2Instantiate(" in files["sources/model.c"]


def test_codegen_fmi3_sources_and_metadata() -> None:
    expected = {
        "modelDescription.xml", "sources/buildDescription.xml", "sources/model.h",
    }
    expected.update("sources/" + name for name in TRANSLATION_UNITS)
    files = _render("fmi3", expected)
    root = _description(files, "3.0")
    by_name = {node.attrib["name"]: node for node in root.find("ModelVariables")}
    assert by_name["x"].tag == by_name["gain"].tag == "Float64"
    assert float(by_name["gain"].attrib["start"]) == 2.0
    assert float(by_name["x"].attrib["start"]) == 1.0
    derivative_reference = by_name["der(x)"].attrib["valueReference"]
    state_reference = by_name["x"].attrib["valueReference"]
    assert by_name["der(x)"].attrib["derivative"] == state_reference
    derivative = root.find("ModelStructure/ContinuousStateDerivative")
    assert derivative is not None
    assert derivative.attrib["valueReference"] == derivative_reference
    build = ET.fromstring(files["sources/buildDescription.xml"])
    assert build.tag == "fmiBuildDescription" and build.attrib["fmiVersion"] == "3.0"
    configuration = build.find("BuildConfiguration")
    identifier = root.find("ModelExchange").attrib["modelIdentifier"]
    assert configuration.attrib["modelIdentifier"] == identifier
    sources = configuration.findall("SourceFileSet/SourceFile")
    assert {node.attrib["name"] for node in sources} == TRANSLATION_UNITS
    assert "fmi3InstantiateCoSimulation(" in files["sources/model.c"]


def test_codegen_fmi_ls_wasm_component_metadata() -> None:
    manifest = "extra/org.modelica.fmi-ls-wasm/manifest.xml"
    files = _render("fmi-ls-wasm", {"modelDescription.xml", manifest}, "Gain.mo")
    root = ET.fromstring(files["modelDescription.xml"])
    assert root.tag == "fmiModelDescription" and root.attrib["fmiVersion"] == "3.0"
    assert root.attrib["modelName"] == "Gain"
    identifier = "Rumoca_" + str(uuid.UUID(root.attrib["instantiationToken"])).replace("-", "_")
    assert root.find("CoSimulation").attrib["modelIdentifier"] == identifier
    assert root.find("ModelExchange") is None
    variables = root.findall("ModelVariables/Float64")
    assert {(v.attrib["name"], v.attrib["causality"]) for v in variables} == {
        ("time", "independent"), ("scale", "input"), ("y", "output"),
    }
    layered = ET.fromstring(files[manifest])
    ns = "{http://fmi-standard.org/fmi-ls-manifest}"
    assert layered.tag == ns + "fmiLayeredStandardManifest"
    assert layered.attrib[ns + "fmi-ls-name"] == "org.modelica.fmi-ls-wasm"
    assert layered.attrib[ns + "fmi-ls-version"] == "0.1.0"


def test_direct_wasm_declares_the_continuous_state_derivative() -> None:
    manifest = "extra/org.modelica.fmi-ls-wasm/manifest.xml"
    files = _render("fmi-ls-wasm", {"modelDescription.xml", manifest})
    root = ET.fromstring(files["modelDescription.xml"])
    variables = {v.attrib["name"]: v.attrib for v in root.findall("ModelVariables/Float64")}
    derivative = variables["der(x)"]
    assert derivative["derivative"] == variables["x"]["valueReference"]
    assert [v.attrib["valueReference"] for v in root.findall(
        "ModelStructure/ContinuousStateDerivative"
    )] == [derivative["valueReference"]]


def main() -> None:
    test_written_destinations()
    test_codegen_fmi2_sources_and_metadata()
    test_codegen_fmi3_sources_and_metadata()
    test_codegen_fmi_ls_wasm_component_metadata()
    test_direct_wasm_declares_the_continuous_state_derivative()
    print("fmi_codegen_test: OK (3 required FMI targets)")


if __name__ == "__main__":
    main()
