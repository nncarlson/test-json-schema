"""Validate a complete VOF input through both offline resolution mechanisms."""
import json
from pathlib import Path
import subprocess
import sys
import tempfile

samples = Path(__file__).resolve().parents[1] / "sample-schemas"
root = "vof_2d.schema.json"
# Retrieval paths resolved against the original $id of each referring schema.
# region_func in turn refers to scalar_func. Register it before its dependency.
dependencies = [
    "mesh/mesh_2d.schema.json",
    "material_distribution/region_func.schema.json",
    "core/output_times.schema.json",
    "schema/vof_time_stepping.schema.json",
    "core/vector_func.schema.json",
    "core/scalar_func.schema.json",
]


def registered(paths):
    options = []
    for path in paths:
        options.extend(["--register", "https://truchas.org/" + path, samples / Path(path).name])
    return [*options, samples / root]


def installed(directory):
    # Let the local files supply the base URIs. The root and time-step
    # documents must be siblings two levels below the installation root.
    for path in [root, *dependencies]:
        document = json.loads((samples / Path(path).name).read_text())
        del document["$id"]
        target = directory / path
        if path == root or path.startswith("schema/"):
            target = directory / "models/vof" / Path(path).name
        target.parent.mkdir(parents=True, exist_ok=True)
        target.write_text(json.dumps(document))
    return ["--schema-dir", directory, directory / "models/vof" / root]


def check(input_file, options, status, *messages):
    run = subprocess.run([sys.argv[1], *options, input_file], capture_output=True, text=True, timeout=15)
    if run.returncode != status or any(message not in run.stderr for message in messages):
        raise AssertionError((options, status, messages, run.returncode, run.stderr))


data = {
    "mesh": {"mesh-file": "mesh.exo"},
    "vof-model": {"velocity": [1.0, 0.0]},
    "initial-regions": {
        "fluid": {"type": "implicit", "function": {"type": "constant", "value": 1.0}},
        "outside": {"type": "background"},
    },
    "output-times": {"times": [0.0, 1.0]},
    "time-stepping": {"time-step": 0.01},
}

if __name__ == "__main__":
    with tempfile.TemporaryDirectory() as tmp:
        directory = Path(tmp).resolve()
        input_file = directory / "input.json"
        input_file.write_text(json.dumps(data))
        check(input_file, registered(dependencies[:-1]), 2, "reference/unresolved", "region_func.schema.json#",
              "https://truchas.org/core/scalar_func.schema.json")
        check(input_file, registered(reversed(dependencies)), 0)

        for options in (registered(dependencies), installed(directory / "schema tree")):
            input_file.write_text(json.dumps(data))
            check(input_file, options, 0)
            input_file.write_text(json.dumps({**data, "time-stepping": {"time-step": 0}}))
            check(input_file, options, 1, f"{input_file}#/time-stepping/time-step\ninvalid/exclusiveMinimum ",
                  "vof_time_stepping.schema.json#/properties/time-step/exclusiveMinimum ")
            bad = {"type": "implicit", "function": {"type": "constant", "value": "bad"}}
            input_file.write_text(json.dumps({**data, "initial-regions": {"fluid": bad}}))
            check(input_file, options, 1, f"{input_file}#/initial-regions/fluid/function/value\ninvalid/type ",
                  "scalar_func.schema.json#/$defs/constant/properties/value/type ")
