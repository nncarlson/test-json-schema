# Fortran JSON Schema validator

The validator accepts boolean schemas, empty objects and the following
Draft 2020-12 keywords. All applicable assertions must pass.

- `type` accepts one standard name or a nonempty array of distinct names.
  An integral real such as 2.0 satisfies `integer`.
- `minimum`, `maximum`, `exclusiveMinimum` and `exclusiveMaximum` take
  numeric bounds. They apply only to numbers. Include `"type":"number"`
  to reject other values.
- `multipleOf` supports positive integer-valued divisors, including
  `2.0` and `2e0`. Compilation rejects fractional divisors as unsupported.
  For example, `{"multipleOf":2}` accepts `0`, `-4` and `6.0`, rejects
  `3` and `4.5`, and has no effect on nonnumeric instances.
- `minLength` and `maxLength` count Unicode code points in decoded strings.
  For example, `"\u00e9"` counts as one and `"e\u0301"` counts as two.
  Trailing spaces count. Other JSON types pass these assertions.
  Applications constructing a DOM directly should supply valid UTF-8.
- `const` accepts any JSON value. Equality compares objects by member name
  and value, arrays in order and decoded strings exactly. Booleans are
  distinct from numbers.
- `enum` accepts an array of alternatives using the same equality rules.
  Repeated values are allowed. An empty array rejects every instance.
- For objects, `properties` validates named members when present.
  `propertyNames` validates each member name as a string.
  `required` lists mandatory names. `additionalProperties` applies a schema
  to all other members, with `false` rejecting them. `minProperties` and
  `maxProperties` count all members. `dependentRequired` and
  `dependentSchemas` impose rules when particular members are present.
- For arrays, `prefixItems` gives a schema for each initial position.
  `items` covers remaining positions, or every position when the prefix
  is absent. Use `minItems` and `maxItems` to constrain length.
  `contains` tests every element against a subschema. `minContains` and
  `maxContains` constrain the number of matches. Set `uniqueItems` to
  `true` to reject duplicate elements.

These object and array rules apply recursively. Use `type` to require the
corresponding container. Size bounds must be nonnegative integers.

Numeric comparisons preserve the distinction between adjacent int64 values
even beyond 2^53. They operate on the DOM's int64 and real64 values.
Integer divisibility is exact for the stored values, even for integral
reals outside the int64 range. Decimal rounding during parsing can affect
equality, bounds and divisibility.

## Array containment

This schema requires exactly one positive number in an array of numbers.

```json
{
  "type": "array",
  "items": { "type": "number" },
  "contains": { "exclusiveMinimum": 0 },
  "minContains": 1,
  "maxContains": 1
}
```

By default, `contains` requires at least one match with no upper bound.
Set both bounds to zero to forbid matches. Without `contains`, neither
bound affects validation. Elements covered by `prefixItems` count too.
Match-count failures point to the array as a whole.

## Array uniqueness

`uniqueItems` uses the same JSON equality rules as `const` and `enum`.
For example, `[1,1.0]` contains a duplicate, while `[1,true]` does not.
Object member order is immaterial. Nested arrays compare in order.
The diagnostic identifies the array and gives both zero-based indices.
Omitting `uniqueItems` or setting it to `false` skips the check.

## Property names

This schema reserves the name `VOID` and requires nonempty names. It
accepts `{"Cu":"VOID"}` and rejects `{"VOID":"Cu"}`.

```json
{
  "type": "object",
  "propertyNames": { "minLength": 1, "not": { "const": "VOID" } }
}
```

The name subschema applies to every key, including keys covered by
`additionalProperties`. A failed name check reports the member's JSON
Pointer and identifies the property name in the message. An empty object
satisfies the name check. Use `minProperties` to require at least one member.

## Object dependencies

In this example, supplying a start time requires an end time.
When both are present, the end time must be a positive number.

```json
{
  "dependentRequired": { "start": ["end"] },
  "dependentSchemas": {
    "start": { "properties": { "end": { "type": "number", "exclusiveMinimum": 0 } } }
  }
}
```

Each present property activates its own dependencies, even if its value
is `null`. The dependency is one-way. Each list in `dependentRequired`
contains distinct property names and may be empty. Each schema in
`dependentSchemas` applies to the entire object. Neither keyword declares
a property for the purposes of `additionalProperties`. Both ignore nonobjects.

## Composition

Composition applies each subschema to the same instance value. The first
three keywords accept a nonempty array of schemas. `not` accepts one schema.

| Keyword | Condition for success |
| --- | --- |
| `allOf` | Every branch matches |
| `anyOf` | At least one branch matches |
| `oneOf` | Exactly one branch matches |
| `not` | The subschema fails validation |

For example, `{"oneOf":[{"type":"number"},{"type":"integer"}]}` accepts
`1.5` and rejects `2` because both branches match the integer. Changing
`oneOf` to `anyOf` accepts both values.

On failure, `result%message()` identifies the composition keyword and
lists supporting diagnostics in branch order. An ambiguous `oneOf` lists the matching branches. A group with too
few matches lists the failed assertions, including nested failures. Successful
groups discard speculative failures. Runtime errors such as reference cycles
propagate through all four keywords.

## Conditional schemas

`if` tests the current instance. A match selects `then` and a mismatch
selects `else`. The selected schema applies to that same instance alongside
the other rules in the object. For example, a disk needs a center and radius.

```json
{
  "type": "object",
  "required": ["type"],
  "if": { "properties": { "type": { "const": "disk" } } },
  "then": { "required": ["center", "radius"] }
}
```

A missing branch imposes no constraint. Without an `if` in the same
schema object, `then` and `else` have no effect on validation. Compilation
checks every subschema and resolves its references even when it will never
be selected. A reference may also target any of the three subschemas.

Only the selected branch contributes assertion failures to the report.
A runtime failure while evaluating the condition stops validation.

## Local references

`$defs` holds named subschemas. Compilation checks every definition, including
unused ones. A `$ref` applies its target to the current instance alongside
the other rules on the referring node. For example, both properties below
accept positive numbers, and only `fraction` has an upper limit.

```json
{
  "type": "object",
  "properties": {
    "scale": { "$ref": "#/$defs/positive" },
    "fraction": { "$ref": "#/$defs/positive", "maximum": 1 }
  },
  "$defs": {
    "positive": { "type": "number", "exclusiveMinimum": 0 }
  }
}
```

The empty reference and `#` select the root. A JSON Pointer fragment can
select any compiled schema, including a property or prefix item. Use
`~0` for a tilde, `~1` for a slash within a name and URI percent escapes
for bytes such as spaces. A missing target or a pointer into ordinary
data fails compilation. A named fragment such as `#positive` selects a schema
with `"$anchor": "positive"` within the same resource.

Recursive references can descend into members and elements. A reference
loop at the same instance location produces a runtime diagnostic when
encountered. An assertion failure reports the location of the failing
keyword in the target or referring schema.

## Offline resources

A document's retrieval URI supplies its initial base. A root `$id` establishes
a canonical URI and the retrieval URI remains usable as an alias. A nested
`$id` starts an embedded resource. Relative references use the nearest
resource's base, and a fragment such as `#` refers to that resource's root.
Duplicate resource identifiers and duplicate anchors in a resource are errors.

The validator never fetches URIs over the network. Register documents
explicitly or enable local file lookup. All references
are resolved during compilation. Validation performs no file access.

### In-memory registration

```fortran
use json_schema
implicit none
type(schema_registry) :: registry
type(compiled_schema) :: schema
character(:), allocatable :: errmsg

call registry%register('models/input.json', &
  '{"properties":{"scale":{"$ref":"../core/number.json#positive"}}}',errmsg)
if (allocated(errmsg)) error stop errmsg
call registry%register('core/number.json', &
  '{"$anchor":"positive","type":"number","exclusiveMinimum":0}',errmsg)
if (allocated(errmsg)) error stop errmsg
call schema%from_registry(registry,'models/input.json',errmsg)
if (allocated(errmsg)) error stop errmsg
```

`register` accepts JSON text or a `class(json_value)` DOM. Registration
checks schema structure and owns the translated nodes. A failed registration
leaves previous registrations intact. Relative registration names resolve
against `memory:/`. Absolute URIs, including HTTPS identifiers, also work.
The registry can therefore preserve the directory relationships of schemas
embedded in an application at build time.

`from_registry` copies the registry and links the entire collection,
including unused definitions. All references in that collection must resolve.
Registration order is immaterial. The compiled graph is independent of the
registry. Register the root as well as its dependencies. Compilation
from a registry never searches the filesystem.

### Local files

`schema%load('schemas/input.json',errmsg,directory='schemas')` permits
additional local files below `schemas`. Without `directory=`, only explicitly
supplied documents and embedded resources are available. The CLI equivalents
are illustrated below.

```sh
validate --schema-dir schemas schemas/input.json input.json
validate --register https://example.org/number.json schemas/number.json schemas/input.json input.json
```

Repeat `--register URI FILE` for multiple documents. In this mode the CLI
also registers the root under its file URI. The options `--register` and
`--schema-dir` are mutually exclusive. A root HTTPS `$id` makes relative
references resolve against that HTTPS base, even when loaded from disk.
Register the resolved URIs explicitly in that case.

The URI implementation handles relative paths, dot segments, queries,
percent escapes and fragments. It does not implement complete URI
equivalence or scheme-specific validation. Filesystem lookup accepts
query-free `file:///` URIs for regular files. It resolves symlinks before
checking directory containment. Use a trusted, stable directory since the
path check and Fortran OPEN are separate operations.

## Build and run

CMake builds the Fortran library and a file validator. A C compiler and
POSIX `realpath` and `stat` support are needed for the filesystem helper.
Tests require Python 3.
Use `-DBUILD_TESTING=OFF` to build without Python.

```sh
cmake -S . -B build/local
cmake --build build/local
ctest --test-dir build/local --output-on-failure
printf '%s\n' '{"type":"integer","minimum":1,"enum":[1,2,4]}' > build/local/rule.json
printf '%s\n' '2.0' > build/local/input.json
build/local/validate build/local/rule.json build/local/input.json
```

Pass additional input filenames to reuse the same schema. The command stops
at the first failure. Exit codes are 0 for success, 1 for an invalid instance
and 2 for a read, compilation or runtime error. The DOM stream reader accepts comments
and rejects duplicate keys.

## Library

See the [type hierarchy diagrams](type-hierarchy.md) for schema ownership,
DOM inheritance and the validation flow.

```fortran
use json, only: json_value, json_from_file
use json_schema
implicit none
type(compiled_schema) :: schema
character(:), allocatable :: errmsg
type(validation_result) :: result
class(json_value), allocatable :: input

call schema%load('rule.json',errmsg)
if (allocated(errmsg)) error stop errmsg
call json_from_file('input.json',input,errmsg)
if (allocated(errmsg)) error stop errmsg
call schema%validate(input,result)
if (.not.result%valid()) print *, result%message('input.json')
```

The vendored `json` module provides `json_from_file(filename, value, errmsg)`.
File reading, registration and compilation all leave the allocatable
character string `errmsg` unallocated on success. On failure it contains a
printable explanation, including the source and schema location when known.

| Compilation entry point | Optional arguments in order |
| --- | --- |
| `schema%load(filename, errmsg)` | `directory` |
| `schema%compile(document, errmsg)` | `source`, `base_uri`, `directory` |
| `schema%from_registry(registry, uri, errmsg)` | None |

For an existing DOM, `source` labels diagnostics and defaults to `schema`.
The retrieval URI `base_uri` defaults to `memory:/`. Supply a file URI and
`directory` for relative filesystem references. `load` derives that URI
from the filename. Only `from_registry` uses registered resources.

Each entry point replaces the previous schema. Compilation builds a temporary
graph and transfers ownership on success. After a failure, calling `validate`
reports an uncompiled schema. No pointer to either DOM is retained.

Validation reads the compiled graph and returns an independent result.
The optional argument to `result%message(instance)` labels the input and
defaults to `instance`. The structured diagnostics are private.

| Outcome | `result%valid()` | `result%failed()` | `result%message()` |
| --- | --- | --- | --- |
| Valid | true | false | Empty string |
| Invalid | false | false | Violations and their locations |
| Evaluation failed | false | true | Explanation of the failure |

The empty JSON Pointer denotes the root. Missing properties point to their
containing object. Other child failures point to the offending member or
zero-based array position.

The dialect defaults to https://json-schema.org/draft/2020-12/schema and only
that exact declaration is accepted. The compiler checks the form of
metadata and comments, then discards them.

| Keywords | Accepted value |
|---|---|
| `title`, `description`, `$comment` | String |
| `deprecated`, `readOnly`, `writeOnly` | Boolean |
| `examples` | Array of arbitrary JSON values, possibly empty |
| `default` | Any JSON value |

These keywords do not affect validation. The evaluator never inserts
defaults or enforces access restrictions. Other keywords, including extensions,
produce an unsupported diagnostic. Schema checking
stops at the first error. This is a strict subset without annotation
collection or general meta-schema checking.

### Adapting another instance representation

The evaluator accepts a JSON DOM or an application view. The view's
dynamic type identifies its JSON category. An adapter needs only the
public interfaces in [schema_instance](src/schema_instance.F90).
See the [type hierarchy](type-hierarchy.md#instance-access) and the
[vector adapter](test/vector_adapter.f90) for a complete example.

Scalar values use the same four types in every adapter.

| View | What to supply |
|---|---|
| `null_view` | No components |
| `boolean_view` | A logical `value` |
| `number_view` | A `value` of type `number`, using `number(integral_storage=.true., i=...)` for int64 or `number(r=...)` for real64 |
| `string_view` | A `value` pointer to the exact UTF-8 bytes, including trailing spaces |

A scalar can be validated directly. For example, with `string_view`
imported from `schema_instance` and a compiled schema, validate a borrowed string as follows.

```fortran
character(4), target :: label
type(string_view) :: text

label = 'mesh'
text%value => label
call schema%validate(text, result)
```

For containers, use the following adapter contract.

1. Extend `object_view` or `array_view`. Both inherit the deferred `begin`
   binding from `container_view`. Each call must allocate an independent
   extension of `child_iterator` positioned at the first child. Multiple
   schema branches can traverse the same container.
2. Implement `at_end`, `next`, `name` and `value`. Only objects are asked
   for names. Preserve their exact length. Return a `class(instance_view)`
   pointer from `value`. Keep the child valid until the iterator advances
   or is destroyed. A homogeneous vector can reuse one `number_view`.
   A mixed container can keep one slot per possible child type.
3. Keep borrowed input storage alive and unchanged throughout validation.
   The evaluator calls `check(this, errmsg)` once on the root. Override it
   if your representation can contain unsupported data, checking all
   descendants and returning an allocated error string on failure.
   The default check verifies the root category and requires an associated
   string pointer for a string root.
4. Object adapters can override `mapped` for indexed member lookup. The
   default implementation scans an independent iterator.

**Migrating an adapter.** Replace integer tags and the scalar fields on
`instance_view` with the types above. Callers using `schema%validate` on
a JSON DOM or `petaca_instance(list)` need no changes. The former
`json_instance` helper `json_view(value)` has been replaced internally
by reusable view storage. Pass the DOM directly to `schema%validate`.

### Validating a Petaca component sublist

To build the optional `petaca_schema_adapter` library, point CMake at a
Petaca source checkout. The core library is the same in both builds.

```sh
cmake -S . -B build/parameters -DPETACA_SOURCE_DIR="$HOME/Codes/petaca/master"
cmake --build build/parameters
ctest --test-dir build/parameters --output-on-failure
```

This development configuration compiles Petaca's `parameter_list_type.F90`
into the adapter library. Only the test executable needs Petaca's JSON reader.
An application already building Petaca should arrange for a single copy
of each Fortran module, including `parameter_list_type`, `json` and
`fyajl_parser_type`, when integrating the libraries.

Compile a component schema once using any of the compilation interfaces.
Pass the component's existing sublist directly to the same evaluator used
for a JSON DOM. For example, an initializer can begin with this check.

```fortran
subroutine init(params, schema, result)
  use parameter_list_type, only: parameter_list
  use petaca_schema_adapter, only: petaca_instance
  use json_schema, only: compiled_schema, validation_result
  type(parameter_list), intent(inout) :: params
  type(compiled_schema), intent(in) :: schema
  type(validation_result), intent(out) :: result

  call schema%validate(petaca_instance(params), result)
  if (.not.result%valid()) return

  ! Extract parameters, supply defaults and check application-specific relationships.
end subroutine init
```

The supplied list is the root of the instance. For example, the path
`/y-axis/intervals/0` is relative to the mesh sublist. Validation neither
inserts defaults nor retains pointers to parameters. If the caller changes
the list, the next validation observes its current contents.

| Petaca value | Interpretation |
| --- | --- |
| List or sublist | Object |
| int32 or int64 | Integer |
| Finite real32 or real64 | Number, also an integer when mathematically integral |
| Default logical or character | Boolean or UTF-8 string |
| Vector | Array of scalars |
| Matrix `a(m,n)` | Array of n arrays, each containing one column of m scalars |

Petaca's reader enforces its JSON subset when it constructs the list.
Validation uses the stored values. Integer conversions already performed
by the reader cannot be undone. Fixed-length character elements include
all padding in equality and code-point counts. Put common element
constraints under `items`.

Programs can also construct lists containing values outside this mapping.
Before evaluating the schema, the adapter checks the supplied subtree for
unsupported types and nonfinite reals, including real array elements.
These yield a `runtime/instance` diagnostic at the offending location.
This check also applies to members the schema leaves unconstrained.

See [the parameter tests](test/parameters.f90) for examples comparing the
two readers and revalidating a modified mesh sublist.

## Truchas integration tests

The 30 reference schemas contain 271 type declarations, 91 properties maps,
84 required lists, 73 additionalProperties rules and 95 numeric bounds.
Of 159 references, 100 are local and 59 use relative document paths. The
sample directory is flat. The [compilation test](test/sample_schemas.py)
tries each sample as a root, registering its dependencies under the URIs
obtained by resolving references against the referring documents' `$id`
values. Matching a URI's filename to a sample file is specific to this test.
The library itself never searches by filename.

Five `propertyNames` rules appear across four files. The rules in
`materials.schema.json` and `material_properties.schema.json` use supported
keywords. Both rules in `material.schema.json` and the one in
`probes.schema.json` rely on `pattern`, directly or via a reference.
The remaining three uses of `pattern` are in `thermal_preconditioner.schema.json`.
This is the only unsupported validation keyword in the collection. With
the registrations above, 21 roots compile and nine encounter `pattern`
directly or in a dependency. The compilation test uses a placeholder input
and accepts either validation outcome after successful compilation.

These samples were generated to document individual Truchas components.
The [VOF integration test](test/vof.py) validates a complete input
against seven documents using two offline workflows.

- Register the six dependencies of `vof_2d.schema.json` (including the
  indirect dependency `scalar_func.schema.json`) with the original files
  and their generated identifiers. A missing registration fails compilation.
- Load the root from a temporary installation tree with `--schema-dir`.
  Copies omit the generated `$id` declarations so relative references use
  the local file locations. All `$ref` values are unchanged.

Both workflows check diagnostic locations for an invalid time step and
an invalid scalar function inside a region. The original files are unchanged.

The [mesh integration test](test/mesh.py) loads the
original mesh schema and exercises both external and generated meshes.
It checks schema acceptance and diagnostic locations. Truchas still
needs to check file contents, coordinate ordering and the relationship
between breakpoint and interval counts.

## Source snapshots

- vendor/fyajl_parser_type.F90 comes from nncarlson/fyajl v2.1
  (4cf1cd6cad12cb80022a989483ac2f9f96158797). See vendor/LICENSE.fyajl.
- vendor/json.F90 comes from the private fjson checkout at
  50f10e8c69a4cd727bb6796f25821e0b049576a0. Local changes preserve
  significant trailing spaces in keys and avoid a leaked temporary in
  GNU Fortran when constructing string values.
- test/official contains the boolean, type, numeric bound, multipleOf, string length, equality,
  object, array, composition, conditional, reference, id and anchor fixtures selected from
  json-schema-org/JSON-Schema-Test-Suite, validation/tests at
  b529d5fbf5e200f4723c3a7f895ca1e8aeb07572, with its license.
  The test driver skips groups limited to earlier drafts and reports
  groups requiring unsupported keywords. It also checks the Truchas
  output schedule, material regions and volume tracking schemas with their
  original `$id` values.
