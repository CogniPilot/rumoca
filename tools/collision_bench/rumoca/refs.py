"""Use the public FMU manifest to bind the benchmark's input/output pair."""
import json
import sys
import xml.etree.ElementTree as ET

model = ET.parse(sys.argv[1]).getroot()
variables = {v.get("name"): v for v in model.findall("./ModelVariables/Float64")}
if [int(d.attrib["start"]) for d in variables["data"].findall("Dimension")] != [11]:
    raise SystemExit("Expected an FMI 3 tensor data[11]")
if variables["data"].get("causality") != "input" or variables["gap"].get("causality") != "output":
    raise SystemExit("Unexpected FMI 3 gap query contract")
print("static const char query_token[] =", json.dumps(model.attrib["instantiationToken"]), ";")
for direction, name in [("input", "data"), ("output", "gap")]:
    print(f"static const fmi3ValueReference {direction}_ref = {int(variables[name].attrib['valueReference'])};")
