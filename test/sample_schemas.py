"""Check offline compilation of each reference schema and its dependencies."""
import json
from pathlib import Path
import subprocess
import sys
import tempfile
from urllib.parse import urldefrag, urljoin

samples = Path(__file__).resolve().parents[1] / "sample-schemas"
documents = {path.name: json.loads(path.read_text()) for path in samples.glob("*.schema.json")}

# These roots contain pattern or depend on a schema that does.
blocked = {
    "flow_2d", "flow_thermal_2d", "flow_thermal_solver", "material", "materials",
    "probes", "thermal_2d", "thermal_preconditioner", "thermal_solver",
}


def references(value):
    # In these particular samples every $ref occurs in a schema and there
    # are no nested $id declarations. This is a fixture-specific mapping.
    if isinstance(value, dict):
        if "$ref" in value and not value["$ref"].startswith("#"):
            yield value["$ref"]
        for child in value.values():
            yield from references(child)
    elif isinstance(value, list):
        for child in value:
            yield from references(child)


def dependencies(root):
    # Match the final path component to the flat sample directory. Give
    # each dependency the retrieval URI expected by the referring schema.
    registered = {}
    pending = [root]
    while pending:
        document = documents[pending.pop()]
        for ref in references(document):
            uri = urldefrag(urljoin(document["$id"], ref)).url
            name = uri.rsplit("/", 1)[-1]
            if name in registered:
                if uri not in (registered[name], documents[name].get("$id")):
                    raise AssertionError((root, name, uri, registered[name]))
                continue
            registered[name] = uri
            pending.append(name)
    return registered


with tempfile.TemporaryDirectory() as tmp:
    # Either validation outcome demonstrates successful compilation.
    instance = Path(tmp) / "input.json"
    instance.write_text("null")
    compiled = 0
    for root in sorted(documents):
        command = [sys.argv[1]]
        for name, uri in dependencies(root).items():
            command.extend(["--register", uri, samples / name])
        run = subprocess.run([*command, samples / root, instance], capture_output=True, text=True, timeout=15)
        if root.split(".")[0] in blocked:
            if run.returncode != 2 or not run.stderr.startswith("unsupported/keyword ") or '/pattern ' not in run.stderr:
                raise AssertionError((root, run.stderr))
        elif run.returncode in (0, 1):
            compiled += 1
        else:
            raise AssertionError((root, run.stderr))
    print(f"{compiled} roots compiled, {len(documents) - compiled} blocked by pattern")
