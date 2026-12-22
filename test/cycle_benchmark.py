"""Compare CPU microseconds per validation across one or more cycle_benchmark builds."""
import json
from pathlib import Path
import statistics
import subprocess
import sys
import tempfile

import vof


def cases(directory):
    axis = {"coarse-grid": [0, 1], "intervals": [8]}
    yield "mesh", vof.samples / "mesh_2d.schema.json", {"x-axis": axis, "y-axis": axis}, "valid"
    yield "VOF", vof.installed(directory / "schemas")[-1], vof.data, "valid"

    # Increase graph size without changing the nodes visited during evaluation.
    value = 0
    for _ in range(64):
        value = [value]
    for size in (0, 4096):
        tree = {"$defs": {str(i): True for i in range(size)}, "items": {"$ref": "#"}}
        yield f"depth 64 +{size}", tree, value, "valid"
    yield "1000 siblings", tree, [0] * 1000, "valid"

    for n in (100, 1000):
        chain = {str(i): {"$ref": f"#/$defs/{i+1}"} for i in range(n-1)}
        chain[str(n-1)] = {"const": 0}
        schema = {"$defs": chain, "$ref": "#/$defs/0"}
        yield f"{n} refs", schema, 0, "valid"
    yield "1000 refs invalid", schema, 1, "invalid"
    chain[str(n-1)] = {"$ref": "#/$defs/1"}
    yield "1000 refs cycle", schema, 0, "runtime/cycle"


if len(sys.argv) == 1:
    sys.exit("Usage: python3 test/cycle_benchmark.py PATH_TO_CYCLE_BENCHMARK [...]")
drivers = [Path(arg).resolve() for arg in sys.argv[1:]]
print("Median CPU time (us/validation)", *drivers)
with tempfile.TemporaryDirectory() as tmp:
    directory = Path(tmp).resolve()
    for label, schema, data, expected in cases(directory):
        if isinstance(schema, dict):
            path = directory / "schema.json"
            path.write_text(json.dumps(schema))
        else:
            path = schema
        (directory / "input.json").write_text(json.dumps(data))
        times = []
        for driver in drivers:
            output = subprocess.check_output([driver, path, directory], cwd=directory, text=True, timeout=60)
            lines = output.splitlines()
            timing, outcome = lines[:7], lines[7:]
            if not any(line.startswith(expected) for line in outcome):
                raise AssertionError((label, expected, outcome))
            times.append(statistics.median(map(float, timing)))
        print(f"{label:20}", *(f"{t:10.3f}" for t in times), flush=True)
