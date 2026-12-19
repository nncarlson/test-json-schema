"""Exercise both alternatives of the unmodified mesh documentation schema."""
import json
from pathlib import Path
import subprocess
import sys
import tempfile

schema = Path(__file__).resolve().parents[1] / "sample-schemas" / "mesh_2d.schema.json"
external = {"mesh-file": "mesh.exo", "coord-scale-factor": 0.001}
axis = {"coarse-grid": [0, 1], "intervals": [4]}
generated = {"x-axis": axis, "y-axis": {"coarse-grid": [0, 1, 3], "intervals": [4, 8], "ratio": [1, 1.1]},
             "element-type": "tri", "metis-options": {"ncuts": 1}}


def run(*inputs):
    return subprocess.run([sys.argv[1], schema, *inputs], capture_output=True, text=True, timeout=10)


with tempfile.TemporaryDirectory() as directory:
    # Reuse the same compiled schema across both forms.
    paths = []
    for name, data in (("external", external), ("generated", generated)):
        path = Path(directory) / (name + ".json")
        path.write_text(json.dumps(data))
        paths.append(path)
    result = run(*paths)
    if result.returncode:
        raise AssertionError(result.stderr)

    path = Path(directory) / "invalid.json"
    for data, instance, keyword, location in [
        ({"mesh-file": ""}, "/mesh-file", "minLength", "external-mesh/properties/mesh-file"),
        ({"x-axis": axis}, "", "required", "generated-mesh"),
        ({**generated, "partition-file": ""}, "/partition-file", "minLength", "generated-mesh/properties/partition-file"),
        ({**generated, "y-axis": {**axis, "intervals": [0]}}, "/y-axis/intervals/0", "minimum",
         "axis-grid/properties/intervals/items"),
        ({**generated, "metis-options": {"ncuts": 0}}, "/metis-options/ncuts", "minimum",
         "metis-options/properties/ncuts"),
        ({**generated, "mesh-file": "mesh.exo"}, "/mesh-file", "false", "generated-mesh/additionalProperties"),
    ]:
        path.write_text(json.dumps(data))
        result = run(path)
        pointer = "/$defs/" + location
        if keyword != "false":
            pointer += "/" + keyword
        detail = f"{path}#{instance}\ninvalid/{keyword} {schema}#{pointer} "
        if (result.returncode != 1 or f"invalid/oneOf {schema}#/oneOf " not in result.stderr
                or detail not in result.stderr):
            raise AssertionError((data, detail, result.stderr))
