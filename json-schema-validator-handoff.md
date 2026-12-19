# Fortran JSON Schema validator: implementation hand-off

## Purpose and current decision

Design and implement a generic Fortran validator for JSON Schema Draft 2020-12, initially supporting a useful, explicitly documented subset. Prepare schemas by reading them into the existing generic JSON DOM, then **check their structure and translate them into dedicated schema structures in the same traversal**. Develop preparation and evaluation together in small end-to-end increments.

**Updated initial scope:** validate simulation JSON input represented by the generic JSON DOM. Direct validation of the Petaca `parameter_list` object model is deferred and may come much later. Do not make a parameter-list adapter or dependency a prerequisite for the first implementation. Initial input validation means parsing the input with fYAJL into the generic DOM and evaluating that DOM, not implementing streaming schema validation.

This document records design direction, not completed implementation. Illustrative procedure and type names are provisional. Inspect the actual repository, current DOM implementation, and local instructions before choosing interfaces or writing code.

## Motivation and application context

Simulation input is JSON, often restricted to a subset that existing fYAJL callbacks can enforce. Applications currently build custom input representations, especially Petaca parameter lists. A top-level initializer receives input, extracts members, and passes nested objects to initializers of derived-type components. Leaf initializers perform much of the validation. The handwritten validation can be longer than the rest of an initializer.

The goal is to replace repetitive checks with precise, executable component schemas: allowed names, required members, types, bounds, enumerations, array constraints, alternatives, and expressible dependencies. Components should own schemas near the code that consumes their input. A simulation schema can compose the component schemas, allowing whole-input validation before expensive initialization. Source locality and execution timing are independent.

The parameter list already serves as configuration; introducing another typed configuration holding structure is not part of the agreed plan. Schema validation should not mutate input. Parameter-list getters already support `default=`, which both supplies and inserts an absent value. Leave that behavior in the application. JSON Schema `default` is an annotation, not a standard instruction to insert a value. Application defaults should agree with documented defaults and preserve constraints, including conditional constraints.

Schema validation will not replace all application checks. Relationships such as monotonically increasing coordinates, lengths of two arbitrary arrays agreeing, or compatibility with external mesh contents may remain handwritten. These can have their own early checking phase where practical.

## Existing assets

- fYAJL: the existing pure Fortran event-driven JSON parser. Reuse it; do not implement another JSON lexer or parser.
- Generic JSON DOM: an implementation already exists, with a newer version using current fYAJL. Historical source: <https://github.com/nncarlson/yajl-fort/blob/master/src/json.F90>. Obtain and inspect the newer version before implementation; do not assume the historical API is authoritative.
- Historical DOM structure: abstract `json_value`, concrete object/array/scalar types, object and array iterators, and fYAJL callbacks that construct the representation. Assess accessor coverage, ownership, numeric representation, and diagnostics in the current version.
- Example component schema: `mesh_2d.schema.json`, supplied earlier in the discussion. Attachment identity: Library `libfile_0f9b306c10bc8191841442b0f009e668`; attachment file `file_000000007bac82a7bb4c9038ccd64b14`. These are attachment identifiers, not filesystem paths. Obtain the actual file before using it as a fixture or asserting its exact contents.
- The user has other component schemas. Use a small representative collection to guide scope and expose architectural needs. Do not require all collected schemas to work before demonstrating a useful subset.

The mesh example discussed uses reusable definitions/references, scalar and container constraints, and alternatives for external versus generated meshes. It is a substantial integration milestone rather than the first unit test.

## Selected architecture

1. Read schema text into the generic JSON DOM using fYAJL and the existing builder.
2. Traverse the DOM, checking supported keyword forms and constructing dedicated prepared-schema structures together.
3. Resolve references, obtain missing referenced documents through a defined resolver, and finalize lookup structures.
4. Parse simulation JSON into the generic JSON DOM.
5. Apply the prepared schema to that DOM and return validity plus structured diagnostics.

The schema text uses ordinary JSON syntax. The meta-schema describes permitted schema structure; the specification defines keyword semantics. These are separate responsibilities:

| Operation | Example failure | Implementation |
| --- | --- | --- |
| JSON parsing | Missing comma | fYAJL |
| Schema structural checking | `minimum` has a string value | Preparation code |
| Schema preparation | Unresolved reference or unsupported feature | Builder/resolver |
| Input evaluation | Negative input violates `minimum: 0` | Evaluator |

Initially, preparation checks are handwritten implementations of the supported schema-language rules. There is no dependency on running the official meta-schema through the evaluator. This avoids a bootstrap dependency and avoids making support for all features used by the official meta-schema an initial requirement. Generic meta-schema evaluation can be added later.

Do not generate Fortran source or machine code. A prepared schema is data interpreted by generic evaluation procedures. Do not initially construct prepared schemas directly in fYAJL callbacks. A generic DOM front end is already available and simplifies context handling. Direct construction could be added later without changing the prepared representation.

## Prepared-schema data model

The prepared schema must be distinct from the generic DOM. It is a graph of rules, not a tree expanded by copying references.

### Ownership and identities

A prepared-schema owner contains collections of nodes, resources, references, and owned JSON operands. Use stable integer handles for links between nodes. Avoid pointers into allocatable arrays that may move as the builder grows storage. Each node represents one schema object or boolean schema. Allocate its identity before recursively processing children.

Use a temporary builder and publish the prepared schema only after successful finalization. A failed load must not expose a partly usable schema. The finished graph is immutable; per-evaluation state lives elsewhere.

### Node contents

A node needs resource identity, source location, boolean/object form, and optional rule groups. Several groups can coexist on one node; it is not exclusively a numeric schema, object schema, or reference schema.

| Rule group | Representative contents |
| --- | --- |
| Type | Allowed JSON types |
| Numeric | Bounds, exclusive bounds, `multipleOf` |
| String | Length bounds, pattern text and prepared regex state |
| Object | Property mappings, pattern mappings, required names, additional-property schema, dependencies, property-name schema |
| Array | `prefixItems`, `items`, sizes, uniqueness, `contains` and its counts |
| Composition | `allOf`, `anyOf`, `oneOf`, `not`, `if`, `then`, `else` |
| Unevaluated locations | `unevaluatedProperties`, `unevaluatedItems` |
| Equality operands | `const` and `enum` |
| References | Ordinary and eventually dynamic reference records |
| Metadata | Supported annotations such as title, description, and default |

Concrete grouped derived types are a reasonable initial implementation. Neither bytecode nor a polymorphic class for every keyword is required. Adding fields and rule implementations is expected; replacing the ownership, reference, or evaluation model should not be necessary.

Preserve **absence separately from explicit presence**. Omitted keywords can differ from explicitly present default-like values in annotation behavior. A zero child handle can mean absent, while nonzero handles include boolean schemas. Do not synthesize present rules just to populate fields.

Keep arbitrary JSON operands under `const`, `enum`, and `default` as owned generic JSON values if convenient. This limited reuse does not turn the prepared rule graph into a generic DOM. Define lifetime and copying/moving explicitly.

### Resources and references

Distinguish a physical source document from a schema resource. Nested `$id` can introduce embedded resources. Record resource root, resolved identity/base URI, dialect, vocabulary requirements, and ordinary/dynamic anchors. Initially accept only the intended 2020-12 dialect, but attach dialect context to resources rather than assuming one global dialect throughout the design.

References retain original text, resolved URI, source keyword location, initial target, and kind. Ordinary `$ref` can resolve to a node handle. Do not copy its target into the referring node or discard adjacent rules. `$dynamicRef` must eventually retain information needed to choose a target using runtime dynamic scope.

Use a caller-supplied resource resolver or registry. Start with registered documents and local files; do not require an HTTP client. Correct URI resolution and fetching bytes are different operations. Track loading/preparation status to handle forward references, mutual references, and repeated loads.

Only recognized schema-bearing keywords establish subschema positions. An object under `default` is ordinary data; an object under `properties` maps user names to schemas. Do not recursively treat every JSON object as a schema or every appearance of `$id` in data as a resource declaration.

### Numeric and string policies

Avoid embedding an unchangeable binary64 assumption in rule operands or equality operations. Assess what the current DOM preserves. Preparation cannot recover precision discarded during parsing. JSON Schema integer semantics concern mathematical values, not merely whether the parser chose a Fortran integer representation.

Full support also requires deliberate Unicode length and regular-expression behavior. Initial limitations are acceptable when explicit; do not silently advertise full semantics. Numeric comparison, equality, Unicode, and regex support should have clear implementation boundaries so they can improve without changing graph ownership or public interfaces.

## Preparation functions

Suggested responsibilities, not fixed procedure names:

| Function | Responsibility |
| --- | --- |
| `load` | Read JSON and invoke preparation |
| `prepare` | Own transaction, context, and finalization |
| `prepare_node` | Check boolean/object form; register node; dispatch keyword checking/translation |
| Rule-group preparation helpers | Check keyword operand shapes and construct typed rules |
| Resource/anchor registration | Establish identity and lexical scope; diagnose conflicts |
| Reference recording/resolution | Defer targets, load resources, connect graph links |
| Finalization | Check capabilities, finish indexes, expose immutable graph |

Establish context-affecting metadata before translating children. Results must not depend on JSON member order. Preserve composition branches and reference boundaries rather than flattening them into a single set of properties or bounds.

Unsupported known standard features should produce explicit capability errors under the initial strict policy, not successful incomplete validation. Distinguish these from malformed schemas. Unknown extension/annotation keywords need a documented policy: unfamiliar does not automatically mean invalid under JSON Schema. Required unsupported vocabularies must not be accepted as though implemented.

## Evaluator design

The first evaluator traverses the generic input DOM. Keep input access separate from rule semantics sufficiently to permit a later parameter-list adapter, but do not build an elaborate multi-DOM abstraction prematurely.

Conceptual public use:

```fortran
call schema%load(schema_filename, diagnostics)
! Continue only after successful preparation.
call json_from_file(input_filename, input, diagnostics) ! illustrative API
call schema%validate(input, result)
```

Internally, evaluation is “apply schema node N to instance value V in context C.” A public boolean-only query is useful, but internal results must be able to carry validity, diagnostics, evaluated properties/items, and annotations as needed. The difficult 2020-12 features depend on intermediate results; a permanently logical-only evaluator would force redesign.

Per-call context includes instance location, schema evaluation path, dynamic resource scope, branch-local results, and recursion bookkeeping. Keep that state out of prepared nodes. Ordinary cyclic schema graphs are not automatically erroneous; guard against evaluation that fails to make progress and never loops indefinitely.

Preserve these semantics as implementation grows:

- All applicable adjacent keywords contribute; `$ref` does not replace its siblings.
- Multiple `patternProperties` rules may apply to one property.
- `anyOf` does not define a unique winning branch. Branch combination must support eventual annotation semantics.
- `oneOf` requires exactly one successful alternative.
- Failure inside `not` or an unsuccessful alternative is not automatically a user-facing overall failure.
- `unevaluatedProperties`/`unevaluatedItems` require bookkeeping across applicable branches and references and an appropriate evaluation order.
- Dynamic references require runtime scope, not only lexical parent links.
- Memoization, if later added, must respect instance identity and context-dependent behavior.

Do not build all advanced behavior immediately. Give it architectural accommodation and implement it in later slices.

## Diagnostics

Use structured error categories, locations, and codes rather than only formatted strings. Distinguish JSON read errors, malformed schemas, unsupported capabilities, reference/resource failures, invalid inputs, and evaluation/runtime failures.

Schema locations should include source/resource URI and JSON Pointer. Input errors should include input JSON Pointer and the responsible schema keyword location. Line/column reporting is optional and depends on source information retained by the DOM reader. Do not promise it without implementing that retention.

Preserve alternative-branch diagnostics internally so reporting can explain failures without presenting every failed speculative branch as an independent top-level error.

## Development sequence

Develop preparation and evaluation in tandem. Start each feature with small focused schemas and input cases, then integrate it into actual component schemas.

| Slice | Main demonstration |
| --- | --- |
| Boolean schemas and `type` | Complete read → prepare → evaluate path; ownership and diagnostic foundations |
| Numeric constraints, `const`, `enum` | Operand representation, comparisons, JSON equality |
| Objects and arrays | Recursive rules, names, required members, additional properties, item rules, useful paths |
| Local `$defs` and `$ref` | Shared targets, escaped pointers, forward references, recursive structures |
| Composition | Branch isolation and combination for `allOf`, `anyOf`, `oneOf`, `not` |
| Resources and external references | Retrieval/identity separation, local resolver, anchors and embedded resources |
| Mesh integration milestone | Complete real component schema and representative passing/failing simulation input |
| Further vocabulary | Conditionals, dependencies, pattern support, contains/uniqueness, unevaluated locations, dynamic references, etc. |

Ordering can change based on actual schemas; resource/location identity should be designed before its full behavior is implemented. Inventory the representative collection early: keyword use, reference arrangements, and implementation limitations. Do not distort general keyword semantics to make one example pass.

For each implemented feature, test malformed schemas, passing inputs, failing inputs, and locations in diagnostics. Use the relevant official JSON Schema Test Suite cases as conformance checks, supplementing them with preparation-specific cases and application integration cases. Report unsupported groups explicitly rather than treating the subset as full 2020-12 support.

The mesh milestone does not imply all physical/application constraints are covered. Keep tests clear about schema acceptance versus suitability for initializing a simulation.

## Decisions deferred

- Final project/repository placement and packaging; do not assume this must enlarge the single-file fYAJL parser.
- Concrete current DOM API and any minimal accessor additions.
- Exact initial keyword set after inspecting the schema collection.
- Regex backend and full numeric/Unicode policy.
- Public result formatting and optional detailed annotation collection.
- General meta-schema evaluation and custom vocabulary plugin facilities.
- Direct parameter-list validation and streaming evaluation.

Full 2020-12 support is the architectural destination. This is not a commitment to arbitrary future drafts without changes. Adding rule implementations, fields, and helper modules is normal; replacing the graph/resource model or boolean-only evaluator later is what this design seeks to avoid.

## Immediate next work for Codex

1. Inspect current code, build conventions, tests, and local instructions. Locate the newer fYAJL-based DOM.
2. Obtain the mesh schema and a few other representative component schemas; inventory features without making the entire collection the first deliverable.
3. Propose concrete Fortran types and interfaces covering ownership, node handles, resource/location identities, diagnostics, and evaluation state. Distinguish current code from proposed code.
4. Implement the first complete boolean/type slice against the generic JSON DOM, including malformed-schema and passing/failing-input tests.
5. Extend in small end-to-end increments toward the mesh integration milestone. Keep unsupported semantics visible and preserve the agreed extensibility boundaries.

## Primary references

- 2020-12 overview and meta-schemas: <https://json-schema.org/draft/2020-12/>
- Core, references, resources, vocabularies, evaluation and annotations: <https://json-schema.org/draft/2020-12/json-schema-core>
- Validation keyword definitions: <https://json-schema.org/draft/2020-12/json-schema-validation>
- Conformance fixtures: <https://github.com/json-schema-org/JSON-Schema-Test-Suite>
- Historical generic DOM: <https://github.com/nncarlson/yajl-fort/blob/master/src/json.F90>
