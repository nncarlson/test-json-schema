"""Exercise both file readers and the validator through the CLI."""
import json
from pathlib import Path
import subprocess
import sys
import tempfile


def check(schema, data, status, expected="", pointer="", instance="", options=()):
    schema_file.write_text(schema)
    input_file.write_text(data)
    run = subprocess.run([sys.argv[1], *options, schema_file, input_file], capture_output=True, text=True, timeout=10)
    source = input_file if expected == "read/json" and schema == "true" else schema_file
    if "--register" in options and source == schema_file:
        source = schema_file.resolve().as_uri()
    marker = f"{expected} {source}#{pointer} "
    if expected == "read/json":
        marker = f'Error reading JSON from "{source}"'
    if (run.returncode != status or (expected and marker not in run.stderr)
            or (status == 1 and "invalid/" not in run.stderr)
            or (status == 1 and instance is not None and f"{input_file}#{instance}\n" not in run.stderr)):
        raise AssertionError((schema, data, status, marker, run.returncode, run.stderr))


with tempfile.TemporaryDirectory() as directory:
    schema_file = Path(directory) / "schema.json"
    input_file = Path(directory) / "input.json"
    count = 0
    containers = ("properties", "propertyNames", "required", "dependentRequired", "dependentSchemas",
                  "additionalProperties", "minProperties", "maxProperties", "items", "minItems", "maxItems",
                  "contains", "uniqueItems")
    composition = ("allOf", "anyOf", "oneOf", "not", "if-then-else")
    deferred = {"patternProperties"}
    deferred_groups = {
        ("propertyNames", "propertyNames validation with pattern"),
        ("not", "collect annotations inside a 'not', even if collection is disabled"),
    }
    resources = ("ref", "id", "anchor")
    scalar = ("boolean_schema", "type", "minimum", "maximum", "multipleOf", "const", "enum", "minLength", "maxLength")
    for name in (*scalar, *resources, *containers, *composition):
        fixture = Path(__file__).parent / "official" / (name + ".json")
        for group in json.loads(fixture.read_text())["tests"]:
            version = group.get("compatibility")
            if version in ("=3", "=2019", "<=3", "3,<=4", "3,<=7", "4,<=7", "6,<=7",
                           "<=7", "<=2019", "4,<=2019", "6,<=2019"):
                continue
            assert version in (None, "3", "4", "6", "7", "2019", "2020")
            rule = group["schema"]
            if name == "multipleOf" and not float(rule["multipleOf"]).is_integer():
                # The official verdicts assume support for nonintegral divisors.
                check(json.dumps(rule), "null", 2, "unsupported/multipleOf", "/multipleOf")
                print("Deferred:", group["description"])
                continue
            if ((isinstance(rule, dict) and deferred.intersection(rule))
                    or (name, group["description"]) in deferred_groups
                    or (name == "ref" and group["description"] == "ref creates new scope when adjacent to keywords")):
                print("Deferred:", group["description"])
                continue
            options = []
            for i, (uri, document) in enumerate(group.get("externalSchemas", {}).items()):
                external = Path(directory) / f"registered-{i}.json"
                external.write_text(json.dumps(document))
                options.extend(["--register", uri, external])
            for test in group["tests"]:
                assert "compatibility" not in test
                schema = json.dumps(group["schema"])
                data = json.dumps(test["data"])
                if test["valid"]:
                    check(schema, data, 0, options=options)
                elif (name in resources or name in containers or name in composition
                      or (isinstance(rule, dict) and "properties" in rule)):
                    check(schema, data, 1, instance=None, options=options)
                elif group["schema"] is False:
                    check(schema, data, 1, "invalid/false")
                else:
                    keyword = name
                    if name in ("minimum", "maximum"):
                        exclusive = "exclusive" + name.title()
                        if exclusive in group["schema"]:
                            keyword = exclusive
                    check(schema, data, 1, "invalid/" + keyword, "/" + keyword)
                count += 1
    print(count, "official cases passed")

    for schema, code, pointer in [
        (None, "schema/form", ""),
        ([], "schema/form", ""),
        ({"type": []}, "schema/empty", "/type"),
        ({"type": "string "}, "schema/type_name", "/type"),
        ({"type": "any"}, "schema/type_name", "/type"),
        ({"type": False}, "schema/type_name", "/type"),
        ({"type": ["null", {}]}, "schema/type_name", "/type/1"),
        ({"type": ["number", "number"]}, "schema/duplicate", "/type/1"),
        ({"multipleOf": 0}, "schema/multipleOf", "/multipleOf"),
        ({"multipleOf": -0.0}, "schema/multipleOf", "/multipleOf"),
        ({"multipleOf": -1.5}, "schema/multipleOf", "/multipleOf"),
        ({"multipleOf": True}, "schema/multipleOf", "/multipleOf"),
        ({"multipleOf": "3"}, "schema/multipleOf", "/multipleOf"),
        ({"items": {"multipleOf": 0.5}}, "unsupported/multipleOf", "/items/multipleOf"),
        ({"enum": {}}, "schema/enum", "/enum"),
        ({"x/~": True}, "unsupported/keyword", "/x~1~0"),
        ({"type ": "string"}, "unsupported/keyword", "/type "),
        ({"title": 4}, "schema/annotation", "/title"),
        ({"examples": {}}, "schema/annotation", "/examples"),
        ({"properties": {"a/b": {"deprecated": 1}}}, "schema/annotation", "/properties/a~1b/deprecated"),
        ({"readOnly": "true"}, "schema/annotation", "/readOnly"),
        ({"writeOnly": None}, "schema/annotation", "/writeOnly"),
        ({"$schema": 1}, "schema/dialect", "/$schema"),
        ({"type": [], "$schema": "urn:other"}, "unsupported/dialect", "/$schema"),
    ]:
        check(json.dumps(schema), "null", 2, code, pointer)
    check("{", "null", 2, "read/json")
    check("true", "[", 2, "read/json")
    check("{}", "false", 0)
    # Metadata supplies no assertions and examples are never compiled as schemas.
    check('{"examples":[],"deprecated":false,"readOnly":false,"writeOnly":false}', "null", 0)
    annotated = '{"examples":[null,1,1,{"$ref":"missing.json"}],"deprecated":true,' \
                '"readOnly":true,"writeOnly":true,"type":"string"}'
    check(annotated, '"other"', 0)
    check(annotated, "1", 1, "invalid/type", "/type")
    # One iterator changes category repeatedly. Equality and hashing also
    # traverse nested containers, borrowing independent child views.
    mixed = [1, "x ", False, None, {"a": [1, "y"]}, [], 2.5, "", True, {}, [2]]
    check(json.dumps({"const": mixed, "uniqueItems": True}), json.dumps(mixed), 0)
    check('{"uniqueItems":true}', json.dumps(mixed + [mixed[4]]), 1, "invalid/uniqueItems", "/uniqueItems")
    check(json.dumps({"const": mixed}), json.dumps(mixed[:1] + ["x"] + mixed[2:]), 1, "invalid/const", "/const")
    # Divisibility is exact for the stored int64 or integer-valued real64.
    for divisor, valid, invalid in [
        ("6.0", ["0", "-0.0", "-12", "18.0", "6e1", "false", "null", "[]"], ["-9", "4.5", "6.000000000000001"]),
        ("2", ["-9223372036854775808", "1e308"], ["9007199254740993", "9223372036854775807"]),
        ("3", ["9007199254740993", "9007199254740990.0"], ["9007199254740992", "9007199254740994.0"]),
        ("9007199254740993", ["9007199254740993"], ["9007199254740992.0"]),
        ("9223372036854775808.0", ["-9223372036854775808", "18446744073709551616.0"], ["9223372036854775807"]),
        ("1e100", ["0", "1e100", "-2e100"], ["1", "1.5e100"]),
    ]:
        schema = '{"multipleOf":' + divisor + '}'
        for data in valid:
            check(schema, data, 0)
        for data in invalid:
            check(schema, data, 1, "invalid/multipleOf", "/multipleOf")
    check('{"minimum":2,"multipleOf":2}', '0', 1, 'invalid/minimum', '/minimum')
    check('{"items":{"multipleOf":2}}', '[4,3]', 1, 'invalid/multipleOf', '/items/multipleOf', '/1')
    check('{"type":"integer"}', "1e20", 0)
    check('{"type":"integer"}', "-1.2", 1, "invalid/type", "/type")
    check('{"$schema":"https://json-schema.org/draft/2020-12/schema",'
          '"default":{"type":42},"type":["number","integer"]}', "3.5", 0)
    check('{"type":"object"}', '{"x":1,"x ":2}', 0)

    for key in ("minimum", "maximum", "exclusiveMinimum", "exclusiveMaximum"):
        for bad in (None, True, "1", [], {}):
            check(json.dumps({key: bad}), "0", 2, "schema/bound", "/" + key)
        check(json.dumps({key: 0}), "false", 0)
        check(json.dumps({key: 0}), "0.0", 1 if key.startswith("exclusive") else 0,
              "invalid/" + key if key.startswith("exclusive") else "", "/" + key)

    for schema, data, keyword in [
        ('{"minimum":9007199254740993}', '9007199254740992.0', 'minimum'),
        ('{"maximum":9007199254740992.0}', '9007199254740993', 'maximum'),
        ('{"maximum":9223372036854775807}', '9223372036854775808.0', 'maximum'),
        ('{"minimum":-1}', '-1.25', 'minimum'),
        ('{"maximum":-1.25}', '-1', 'maximum'),
        ('{"const":9007199254740993}', '9007199254740992.0', 'const'),
        ('{"const":"a "}', '"a"', 'const'),
        ('{"const":{"a ":1}}', '{"a":1}', 'const'),
        ('{"const":[1,2]}', '[2,1]', 'const'),
        ('{"enum":[[1],{}]}', '[1,2]', 'enum'),
        ('{"enum":[true,1],"const":1}', 'true', 'const'),
        ('{"minimum":4,"exclusiveMinimum":2}', '3', 'minimum'),
        ('{"maximum":1,"enum":[2]}', '2', 'maximum'),
        ('{"type":"number","minimum":0}', 'null', 'type'),
    ]:
        check(schema, data, 1, "invalid/" + keyword, "/" + keyword)
    check('{"enum":[1,1.0,1]}', '1', 0)
    check('{"const":{"$ref":true,"type":[null,{}]}}', '{"type":[null,{}],"$ref":true}', 0)
    check('{"minimum":-2,"maximum":-1}', '-1.25', 0)

    for schema, code, pointer in [
        ({"properties": []}, "properties", "/properties"),
        ({"properties": {"x/~": 1}}, "form", "/properties/x~1~0"),
        ({"additionalProperties": 0}, "form", "/additionalProperties"),
        ({"required": {}}, "required", "/required"),
        ({"required": ["x", 1]}, "required", "/required/1"),
        ({"required": ["", ""]}, "duplicate", "/required/1"),
        ({"prefixItems": []}, "empty", "/prefixItems"),
        ({"prefixItems": {}}, "prefixItems", "/prefixItems"),
        ({"prefixItems": [True, None]}, "form", "/prefixItems/1"),
        ({"items": []}, "form", "/items"),
        ({"items": {"$schema": 1}}, "dialect", "/items/$schema"),
        ({"items": {"required": ["a", "a"]}}, "duplicate", "/items/required/1"),
    ]:
        check(json.dumps(schema), "null", 2, "schema/" + code, pointer)
    sizes = {"Items": ("[]", "[1,2]"), "Properties": ("{}", '{"x":1,"y":2}'), "Length": ('""', '"ab"')}
    for key in ("minItems", "maxItems", "minProperties", "maxProperties", "minLength", "maxLength"):
        for bad in (-1, 0.01, True, "3", None):
            check(json.dumps({key: bad}), "null", 2, "schema/size", "/" + key)
        check(json.dumps({key: 1e30}), "false", 0)
        small, large = sizes[key[3:]]
        check(json.dumps({key: 1.0}), small if key.startswith("min") else large, 1, "invalid/" + key, "/" + key)

    check('{"required":["x","x "]}', '{"x":0}', 1, "invalid/required", "/required")
    check('{"required":["x","x "]}', '{"x":0,"x ":0}', 0)
    check('{"properties":{"x":true},"additionalProperties":false}', '{"x ":1}', 1,
          "invalid/false", "/additionalProperties", "/x ")
    check('{"additionalProperties":{"type":"number"}}', '{"":null}', 1,
          "invalid/type", "/additionalProperties/type", "/")
    check('{"items":false,"prefixItems":[true]}', '[0,1]', 1, "invalid/false", "/items", "/1")
    check('{"items":{"minItems":2}}', '[[1,2],[3]]', 1, "invalid/minItems", "/items/minItems", "/1")
    check('{"items":{"required":["x"]}}', '[{}]', 1, "invalid/required", "/items/required", "/0")
    check('{"properties":{"a/~":{"prefixItems":[{},{"items":{"const":2}}]}}}',
          '{"a/~":[0,[2,1]]}', 1, "invalid/const", "/properties/a~1~0/prefixItems/1/items/const", "/a~1~0/1/1")
    props = {str(i): {"items": {"const": {"i": i}}} for i in range(40)}
    check(json.dumps({"properties": props}), json.dumps({k: [{"i": int(k)}] for k in props}), 0)
    check(json.dumps({"properties": props}), '{"39":[{"i":0}]}', 1,
          "invalid/const", "/properties/39/items/const", "/39/0")

    # Unique items use JSON equality, including deep object comparison.
    check('{"uniqueItems":1}', '[]', 2, 'schema/uniqueItems', '/uniqueItems')
    unique = '{"uniqueItems":true}'
    check(unique, '["a","a ",{},[],false,0,true,1,null]', 0)
    check(unique, '[0,-0.0]', 1, 'invalid/uniqueItems', '/uniqueItems')
    check(unique, '[{"a":1,"b":[2,true]},{"b":[2.0,true],"a":1.0}]', 1,
          'invalid/uniqueItems', '/uniqueItems')
    check(unique, '[{"a":1,"b":2},{"b":1,"a":2}]', 0)
    # These adjacent integers round to the same binary64 value.
    check(unique, '[9007199254740992,9007199254740993]', 0)
    check(unique, '[9007199254740993,9007199254740992,9007199254740992.0]', 1,
          'invalid/uniqueItems', '/uniqueItems')
    check('{"items":{"uniqueItems":true}}', '[[],[1,1]]', 1,
          'invalid/uniqueItems', '/items/uniqueItems', '/1')
    check(unique, json.dumps(list(range(4096))), 0)
    check(unique, json.dumps([*range(4096),4095]), 1, 'invalid/uniqueItems', '/uniqueItems')

    # Match limits are checked at compilation even without contains.
    check('{"contains":[]}', '[]', 2, 'schema/form', '/contains')
    for key in ("minContains", "maxContains"):
        for invalid in (-1, 1.5, False, "1"):
            check(json.dumps({key: invalid}), "[]", 2, "schema/size", "/" + key)
    check('{"contains":{"$ref":"#/missing"}}', '[]', 2, 'reference/unresolved', '/contains/$ref')
    check('{"contains":true,"maxContains":0}', '[]', 1, 'invalid/contains', '/contains')
    check('{"contains":true,"minContains":1e30}', '[1]', 1, 'invalid/minContains', '/minContains')
    rule = '{"prefixItems":[true],"items":{"type":"integer"},"contains":{"const":1},"minContains":2,"maxContains":2}'
    check(rule, '[1,0,1]', 0)
    check(rule, '[1,1,false]', 1, 'invalid/type', '/items/type', '/2')
    check(rule, '[1,2,3]', 1, 'invalid/minContains', '/minContains')
    check(rule, '[1,1,1]', 1, 'invalid/maxContains', '/maxContains')
    check('{"items":{"contains":{"type":"number"}}}', '[[1],["x"]]', 1, 'invalid/contains', '/items/contains', '/1')
    check('{"contains":{"$ref":"#"}}', '[[true]]', 0)
    check('{"contains":{"if":{"type":"string"},"then":{"$ref":"#/contains"}}}',
          '[1,"x"]', 2, 'runtime/cycle', '/contains/then/$ref')

    # Validate the name as a string, independently of the member value.
    check('{"propertyNames":[]}', '{}', 2, 'schema/form', '/propertyNames')
    check('{"propertyNames":{"pattern":"a"}}', '{}', 2, 'unsupported/keyword', '/propertyNames/pattern')
    check('{"propertyNames":{"$ref":"#/missing"}}', '{}', 2, 'reference/unresolved', '/propertyNames/$ref')
    check('{"propertyNames":{"minLength":1}}', '{"":1}', 1, 'invalid/minLength', '/propertyNames/minLength', '/')
    check('{"propertyNames":{"const":"a "}}', '{"a":"a "}', 1, 'invalid/const', '/propertyNames/const', '/a')
    check('{"propertyNames":{"const":"a "}}', '{"a ":null}', 0)
    check('{"propertyNames":{"maxLength":1}}', '{"🌐":false}', 0)
    check('{"propertyNames":{"maxLength":1}}', '{"🌐x":false}', 1, 'invalid/maxLength', '/propertyNames/maxLength', '/🌐x')
    check('{"propertyNames":{"$ref":"#"}}', '{"a":{}}', 0)
    check('{"propertyNames":{"$ref":"#/propertyNames"}}', '{"a":1}', 2, 'runtime/cycle', '/propertyNames/$ref')
    check('{"propertyNames":{"const":"a"},"additionalProperties":false}', '{"a":1}', 1,
          'invalid/false', '/additionalProperties', '/a')
    check('{"propertyNames":{"const":"k"},"properties":{"k":{"$ref":"#/propertyNames"}}}', '{"k":1}', 1,
          'invalid/const', '/propertyNames/const', '/k')
    check('{"$defs":{"key":{"not":{"const":"a/~"}}},"items":{"propertyNames":{"$ref":"#/$defs/key"}}}',
          '[{"a/~":42}]', 1, 'invalid/not', '/$defs/key/not', '/0/a~1~0')

    # Dependency triggers are exact names. Their values can even be null.
    for schema, code, pointer in [
        ({"dependentRequired": []}, "schema/dependentRequired", "/dependentRequired"),
        ({"dependentRequired": {"a": "b"}}, "schema/dependentRequired", "/dependentRequired/a"),
        ({"dependentRequired": {"a/~": ["b", 2]}}, "schema/dependentRequired", "/dependentRequired/a~1~0/1"),
        ({"dependentRequired": {"": ["b", "b"]}}, "schema/duplicate", "/dependentRequired//1"),
        ({"dependentSchemas": False}, "schema/dependentSchemas", "/dependentSchemas"),
        ({"dependentSchemas": {"a/~": 0}}, "schema/form", "/dependentSchemas/a~1~0"),
        ({"dependentSchemas": {"x": {"$ref": "#/missing"}}}, "reference/unresolved", "/dependentSchemas/x/$ref"),
    ]:
        check(json.dumps(schema), "{}", 2, code, pointer)
    dep = '{"items":{"dependentRequired":{"a/~ ":["b","b "]}}}'
    check(dep, '[{"a/~":null},{"a/~ ":0,"b":false,"b ":null}]', 0)
    check(dep, '[{},{"a/~ ":null,"b":1}]', 1, 'invalid/dependentRequired', '/items/dependentRequired/a~1~0 ', '/1')
    check('{"dependentSchemas":{"a/~":false}}', '{"a/~":null}', 1, 'invalid/false', '/dependentSchemas/a~1~0')
    check('{"dependentSchemas":{"a":true,"b":false}}', '{"a":1,"b":0}', 1, 'invalid/false', '/dependentSchemas/b')
    check('{"dependentRequired":{},"dependentSchemas":{}}', '{}', 0)
    check('{"$ref":"#/dependentSchemas/a","dependentSchemas":{"a":{"required":["b"]}}}',
          '{}', 1, 'invalid/required', '/dependentSchemas/a/required')
    dep = '{"dependentSchemas":{"a":{"$ref":"#"}}}'
    check(dep, '{}', 0)
    check(dep, '{"a":1}', 2, 'runtime/cycle', '/dependentSchemas/a/$ref')
    dep = '{"type":"object","dependentSchemas":{"child":{"properties":{"child":{"$ref":"#"}}}}}'
    check(dep, '{"child":{"child":{}}}', 0)
    check(dep, '{"child":{"child":false}}', 1, 'invalid/type', '/type', '/child/child')

    # All three keywords take schemas even when a branch is unreachable.
    for key in ("if", "then", "else"):
        check(json.dumps({key: []}), "1", 2, "schema/form", "/" + key)
    check('{"if":true,"else":{"$ref":"#/missing"}}', '0', 2, 'reference/unresolved', '/else/$ref')
    check('{"if":false,"then":{"type":1}}', '0', 2, 'schema/type_name', '/then/type')

    # Missing branches, independent conditionals and diagnostic locations.
    check('{"if":true,"else":false}', '1', 0)
    check('{"if":false,"else":{"minimum":1}}', '0', 1, 'invalid/minimum', '/else/minimum')
    check('{"allOf":[{"if":true},{"then":false},{"else":false}]}', '0', 0)
    rule = '{"if":{"type":"integer"},"then":{"minimum":0},"else":{"type":"string"}}'
    check(rule, '-1', 1, 'invalid/minimum', '/then/minimum')
    check(rule, '"ok"', 0)
    check(rule, 'false', 1, 'invalid/type', '/else/type')
    check('{"items":' + rule + '}', '[0,"ok",false]', 1, 'invalid/type', '/items/else/type', '/2')
    check('{"if":true,"then":true,"$ref":"#/$defs/n","$defs":{"n":false}}',
          '1', 1, 'invalid/false', '/$defs/n')
    check('{"if":{"$ref":"#"},"else":true}', '1', 2, 'runtime/cycle', '/if/$ref')
    for key, selected in (("then", True), ("else", False)):
        check(json.dumps({"if": selected, key: {"$ref": "#"}}), '1', 2, 'runtime/cycle', '/'+key+'/$ref')
        check(json.dumps({"if": not selected, key: {"$ref": "#"}}), '1', 0)
    check('{"if":{"type":"array"},"then":{"items":{"$ref":"#"}},"else":{"type":"integer"}}',
          '[1,[2,false]]', 1, 'invalid/type', '/else/type', '/1/1')

    # Exercise the component assertions with the original resource identifier.
    samples = Path(__file__).resolve().parents[1] / "sample-schemas"
    # Register the scalar schema under the URI resolved from the original
    # material properties schema's HTTPS base and relative reference.
    material_props = (samples / "material_properties.schema.json").read_text()
    scalar_opts = ["--register", "https://truchas.org/core/scalar_func.schema.json", samples / "scalar_func.schema.json"]
    check(material_props, '{"density":1.2}', 0, options=scalar_opts)
    check(material_props, '{"":1.2}', 1, 'invalid/minLength', '/propertyNames/minLength', '/', options=scalar_opts)
    regions = (samples / "material_regions.schema.json").read_text()
    check(regions, '{"disk":{"material":"Cu","type":"disk","center":[0,0],"radius":1}}', 0)
    check(regions, '{"rest":{"material":"Al","type":"background"}}', 0)
    check(regions, '{"disk":{"material":"Cu","type":"disk","center":[0,0]}}', 1,
          "invalid/required", "/$defs/material-region/allOf/3/then/required", "/disk")
    tracking = (samples / "volume_tracking.schema.json").read_text()
    check(tracking, '{"material-priority":["Al","Cu"]}', 0)
    check(tracking, '{"material-priority":["Al","Cu","Al"]}', 1,
          "invalid/uniqueItems", "/properties/material-priority/uniqueItems", "/material-priority")
    schedule = json.loads((samples / "output_times.schema.json").read_text())
    check(json.dumps(schedule), '{"times":[0,2],"subintervals":[2]}', 0)
    check(json.dumps(schedule), '{"times":[0,2],"subintervals":[0]}', 1,
          "invalid/minimum", "/properties/subintervals/items/minimum", "/subintervals/0")

    for rule, code, pointer in [
        ({"$defs": []}, "schema/definitions", "/$defs"),
        ({"$defs": {"x/~": 3}}, "schema/form", "/$defs/x~1~0"),
        ({"$ref": False}, "schema/reference", "/$ref"),
        ({"$ref": "#/absent"}, "reference/unresolved", "/$ref"),
        ({"$defs": {"a": {"$ref": "#/missing"}}}, "reference/unresolved", "/$defs/a/$ref"),
        ({"$ref": "#/const", "const": True}, "reference/unresolved", "/$ref"),
        ({"$ref": "#/properties", "properties": {}}, "reference/unresolved", "/$ref"),
        ({"$ref": "#/prefixItems/00", "prefixItems": [{}]}, "reference/unresolved", "/$ref"),
        ({"$ref": "#/$defs/a", "$defs": {"a ": True}}, "reference/unresolved", "/$ref"),
        ({"$ref": "other.json"}, "reference/unresolved", "/$ref"),
        ({"$ref": "#name"}, "reference/unresolved", "/$ref"),
        ({"$ref": "#/%0z"}, "schema/fragment", "/$ref"),
        ({"$ref": "#/%"}, "schema/fragment", "/$ref"),
    ]:
        check(json.dumps(rule), "null", 2, code, pointer)
    check('{"$defs":{"unused":false}}', 'null', 0)
    check('{"$ref":"#/$defs//$defs/","$defs":{"":{"$defs":{"":true}}}}', 'null', 0)
    check('{"$ref":"#/%24defs/%ce%bc%20","$defs":{"μ ":true}}', 'null', 0)
    check('{"$ref":"#/$defs/%2520","$defs":{"%20":true}}', 'null', 0)
    check('{"$ref":"#/$defs/a~01","$defs":{"a~1":false}}', 'null', 1,
          'invalid/false', '/$defs/a~01')
    ref = '{"$ref":"#/$defs/n","minimum":2,"$defs":{"n":{"type":"integer"}}}'
    check(ref, '1', 1, 'invalid/minimum', '/minimum')
    check(ref, '2.5', 1, 'invalid/type', '/$defs/n/type')
    check(ref, '2', 0)
    for ref in ("#", ""):
        check(json.dumps({"$ref": ref}), 'null', 2, "runtime/cycle", "/$ref")
        check(json.dumps({"items": {"$ref": ref}, "type": "array"}), '[[[]],[]]', 0)
    recursive = '{"$defs":{"a":{"items":{"$ref":"#/$defs/b"}},"b":{"properties":{"a":{"$ref":"#/$defs/a"}}}},' \
                '"$ref":"#/$defs/a"}'
    check(recursive, '[{"a":[{"a":[]}]}]', 0)
    check('{"type":"array","items":{"$ref":"#"}}', '[[1]]', 1, 'invalid/type', '/type', '/0/0')
    check('{"$ref":"#/$defs/a","$defs":{"a":{"$ref":"#"}}}', 'true', 2,
          'runtime/cycle', '/$defs/a/$ref')
    check('{"items":{"$ref":"#/items"}}', '[]', 0)
    check('{"items":{"$ref":"#/items"}}', '[1]', 2, 'runtime/cycle', '/items/$ref')

    # Revisit a target at the same location and then at sibling locations.
    # A failed contains candidate must leave no active marks for the next item.
    shared = {"$ref": "#/$defs/text"}
    text_rule = {"$defs": {"text": {"type": "string"}}}
    check(json.dumps({**text_rule, "items": {"anyOf": [shared, True]}, "contains": shared}),
          '[1,2,"ok"]', 0)
    check(json.dumps({**text_rule, "propertyNames": shared, "additionalProperties": shared}),
          '{"first":"ok","a/b~":1}', 1, 'invalid/type', '/$defs/text/type', '/a~1b~0')

    # Both axes use the same definition from the documentation sample.
    mesh = json.loads((samples / "mesh_2d.schema.json").read_text())
    grid = {"$defs": {"axis-grid": mesh["$defs"]["axis-grid"]},
            "properties": {axis: {"$ref": "#/$defs/axis-grid"} for axis in ("x-axis", "y-axis")}}
    axes = {axis: {"coarse-grid": [0, 1], "intervals": [10]} for axis in grid["properties"]}
    check(json.dumps(grid), json.dumps(axes), 0)
    axes["y-axis"]["intervals"] = [0]
    check(json.dumps(grid), json.dumps(axes), 1, "invalid/minimum",
          "/$defs/axis-grid/properties/intervals/items/minimum", "/y-axis/intervals/0")

    # Force multiple reallocations while a chain of forward targets is pending.
    chain = {str(i): {"$ref": f"#/$defs/{i+1}"} for i in range(100)}
    chain["100"] = {"const": 7}
    rule = json.dumps({"$ref": "#/$defs/0", "$defs": chain})
    check(rule, "7", 0)
    check(rule, "8", 1, "invalid/const", "/$defs/100/const")
    chain["100"] = {"$ref": "#/$defs/42"}
    check(json.dumps({"$ref": "#/$defs/0", "$defs": chain}), "7", 2, "runtime/cycle", "/$defs/100/$ref")

    for key in composition[:3]:
        check(json.dumps({key: []}), "1", 2, "schema/empty", "/" + key)
        check(json.dumps({key: True}), "1", 2, "schema/" + key, "/" + key)
        check(json.dumps({key: [True, 2]}), "1", 2, "schema/form", "/" + key + "/1")
        check(json.dumps({key: [False, False]}), "1", 1, "invalid/" + key, "/" + key)
        check(json.dumps({key: [{"$ref": "#"}]}), "1", 2, "runtime/cycle", "/" + key + "/0/$ref")
    check('{"not":1}', '1', 2, 'schema/form', '/not')
    check('{"not":{"$ref":"#"}}', '1', 2, 'runtime/cycle', '/not/$ref')
    check('{"not":true}', '1', 1, 'invalid/not', '/not')
    check('{"anyOf":[true,{"$ref":"#"}]}', '1', 2, 'runtime/cycle', '/anyOf/1/$ref')
    check('{"oneOf":[true,true,false]}', '1', 1, 'invalid/oneOf', '/oneOf')
    check('{"items":{"anyOf":[{"type":"integer"},{"type":"string"}]}}', '[1,false]',
          1, 'invalid/anyOf', '/items/anyOf', '/1')
    check('{"$defs":{"n":{"type":"number"}},"allOf":[{"$ref":"#/$defs/n"},{"$ref":"#/$defs/n"}]}', '1', 0)
    check('{"allOf":[true],"anyOf":[false,true],"oneOf":[true,false],"not":false}', '1', 0)
    check('{"allOf":[true],"anyOf":[true],"oneOf":[true],"not":{"type":"number"}}', '1', 1,
          'invalid/not', '/not')
    tree = '{"oneOf":[{"type":"number"},{"type":"array","items":{"$ref":"#"}}]}'
    check(tree, '[1,[2,[3]]]', 0)
    check(tree, '[1,[2,[false]]]', 1, 'invalid/oneOf', '/oneOf')
    check('{"$defs":{"a":{"not":{"$ref":"#/$defs/a"}}},"$ref":"#/$defs/a/not"}',
          '1', 2, 'runtime/cycle', '/$defs/a/not')

    for rule, code, pointer in [
        ({"$id": 4}, "schema/id", "/$id"),
        ({"$id": "bad#fragment"}, "schema/id", "/$id"),
        ({"$id": "bad%zz"}, "schema/id", "/$id"),
        ({"$id": "bad id"}, "schema/id", "/$id"),
        ({"$anchor": "1name"}, "schema/anchor", "/$anchor"),
        ({"$anchor": ""}, "schema/anchor", "/$anchor"),
        ({"$anchor": False}, "schema/anchor", "/$anchor"),
        ({"$defs": {"a": {"$id": "x"}, "b": {"$id": "x"}}}, "reference/duplicate", "/$defs/b/$id"),
        ({"$defs": {"a": {"$anchor": "x"}, "b": {"$anchor": "x"}}}, "reference/duplicate", "/$defs/b/$anchor"),
        ({"$defs": {"bad": {"$schema": "other", "$id": "b"}}}, "unsupported/dialect", "/$defs/bad/$schema"),
    ]:
        check(json.dumps(rule), '1', 2, code, pointer)
    check('{"$defs":{"x":{"$schema":"https://json-schema.org/draft/2020-12/schema","$id":"x"}},'
          '"$ref":"x"}', "1", 0)
    check('{"$defs":{"x":{"$id":"x","$anchor":"local"}},"$ref":"#local"}',
          "1", 2, "reference/unresolved", "/$ref")

    # Only regular files below the explicitly selected directory are eligible.
    allowed = Path(directory) / "local schemas"
    allowed.mkdir()
    target = allowed / "x #1.json"
    target.write_text('{"$defs":{"n":{"type":"integer","$anchor":"num"}}}')
    external = '{"$ref":"local%20schemas/x%20%231.json#num"}'
    opts = ["--schema-dir", allowed]
    check(external, "1", 2, "reference/unresolved", "/$ref")
    check(external, "1", 0, options=opts)
    check(external, "true", 1, options=opts)
    check('{"$id":"https://example.org/base","$ref":"local%20schemas/x%20%231.json#num"}',
          "1", 2, "reference/unresolved", "/$ref", options=opts)
    outside = Path(directory) / "outside.json"
    outside.write_text("true")
    (allowed / "link.json").symlink_to(outside)
    for ref in ("../outside.json", "%2e%2e/outside.json", "link.json", "link.json%00", ""):
        check(json.dumps({"$ref": "local%20schemas/" + ref}), "1", 2, "reference/unresolved", "/$ref", options=opts)
    (allowed / "a.json").write_text('{"type":"array","items":{"$ref":"b.json"}}')
    (allowed / "b.json").write_text('{"type":"object","properties":{"array":{"$ref":"a.json"}}}')
    check('{"$ref":"local%20schemas/a.json"}', '[{"array":[{}]}]', 0, options=opts)
    check('{"$ref":"local%20schemas/a.json"}', '[{"array":[false]}]', 1, instance="/0/array/0", options=opts)

    # A registered root cannot implicitly retrieve a file that exists on disk.
    schema_file.write_text(external)
    input_file.write_text("1")
    extra = ["--register", "urn:unused", outside]
    run = subprocess.run([sys.argv[1], *extra, schema_file, input_file],
                         capture_output=True, text=True, timeout=10)
    assert run.returncode == 2 and "reference/unresolved" in run.stderr, run.stderr
    run = subprocess.run([sys.argv[1], *opts, *extra, schema_file, input_file],
                         capture_output=True, text=True, timeout=10)
    assert run.returncode == 2 and "either --register or --schema-dir" in run.stderr, run.stderr
    missing = allowed / "missing.json"
    run = subprocess.run([sys.argv[1], missing, input_file], capture_output=True, text=True, timeout=10)
    assert run.returncode == 2 and str(missing) in run.stderr and "Unable to open" in run.stderr, run.stderr

    # Literal UTF-8 and JSON escapes should produce identical lengths.
    for value in ("", " ", "a ", "\x00", "é", "界", "🌐", "e\u0301", "👩\u200d🔬"):
        for ascii_only in (False, True):
            data = json.dumps(value, ensure_ascii=ascii_only)
            check(json.dumps({"minLength": len(value), "maxLength": len(value)}), data, 0)
            check(json.dumps({"minLength": len(value)+1}), data, 1, "invalid/minLength", "/minLength")
            if value:
                check(json.dumps({"maxLength": len(value)-1}), data, 1, "invalid/maxLength", "/maxLength")
    check('{"items":{"maxLength":1}}', '["é","é"]', 1, 'invalid/maxLength', '/items/maxLength', '/1')
