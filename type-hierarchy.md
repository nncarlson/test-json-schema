# Fortran type hierarchy

The schema validator uses composition. The JSON DOM uses inheritance.
These diagrams cover scalar assertions, container rules, composition and offline references.

## Schema validator

In [json_schema.f90](src/json_schema.f90), branches show owned components
and type-bound procedures. Arrows show integer indices into arrays.

```text
schema_registry                         (public)
├── documents : graph                   [allocatable]
└── register()                          JSON text or DOM

compiled_schema                         (public)
│
├── rules : graph                       [allocatable]
│   ├── entry            : integer ──────► nodes(:)
│   ├── scope            : integer ──────► resources(:) during compilation
│   ├── used             : integer
│   │
│   ├── resources(:) : resource         [allocatable]
│   │   ├── source       : character(:)
│   │   ├── dialect      : character(:)
│   │   ├── uri          : character(:)
│   │   ├── retrieval    : character(:)
│   │   ├── document     : integer ──────► resources(:)
│   │   └── root         : integer ──────────┐
│   │                                        │
│   └── nodes(:) : schema_node          ◄────┘
│       ├── resource_id  : integer ──────► resources(:)
│       ├── pointer      : character(:)
│       ├── anchor       : character(:)
│       ├── truth        : logical      [allocatable]
│       ├── allowed(:)   : logical      [allocatable]
│       ├── numeric      : numeric_rules [allocatable]
│       │   ├── present(4) : logical
│       │   ├── bound(4)   : number
│       │   └── divisor    : integer_factors [allocatable]
│       ├── string_length : size_rules  [allocatable]
│       ├── constant     : operand      [allocatable]
│       ├── choices      : operand      [allocatable]
│       ├── object       : object_rules [allocatable]
│       │   ├── limits      : size_rules
│       │   ├── required(:) : member_name [allocatable]
│       │   ├── dependent_required(:) : required_dependency [allocatable]
│       │   │   ├── trigger : character(:)
│       │   │   └── required(:) : member_name [allocatable]
│       │   ├── property_names : integer ─────────────────► nodes(:)
│       │   ├── properties  : schema_map
│       │   │   ├── names(:)    : member_name [allocatable]
│       │   │   └── children(:) : integer     [allocatable] ──► nodes(:)
│       │   └── additional  : integer ────────────────────► nodes(:)
│       ├── array        : array_rules  [allocatable]
│       │   ├── unique_items : logical
│       │   ├── limits      : size_rules
│       │   ├── prefix(:)   : integer     [allocatable] ──► nodes(:)
│       │   ├── items       : integer ────────────────────► nodes(:)
│       │   ├── contains    : integer ────────────────────► nodes(:)
│       │   └── match_limits : size_rules
│       ├── dependent_schemas : schema_map [allocatable]
│       │   ├── names(:)    : member_name [allocatable]
│       │   └── children(:) : integer     [allocatable] ──► nodes(:)
│       ├── composition  : composition_rules [allocatable]
│       │   ├── groups(3)   : branch_group
│       │   │   └── children(:) : integer [allocatable] ──► nodes(:)
│       │   └── negated     : integer ────────────────────► nodes(:)
│       ├── conditional  : conditional_rules [allocatable]
│       │   ├── predicate   : integer ────────────────────► nodes(:)
│       │   ├── when_true   : integer ────────────────────► nodes(:)
│       │   └── when_false  : integer ────────────────────► nodes(:)
│       └── reference    : reference_rule [allocatable]
│           ├── text        : character(:)
│           ├── uri         : character(:)
│           ├── fragment    : character(:)
│           └── target      : integer ────────────────────► nodes(:)
│
├── from_registry()
├── load()
├── compile()
└── validate()


validation_result                       (public)
│
├── valid()
├── failed()
├── message([instance])
├── is_valid : logical                  [private]
├── details(:) : diagnostic             [private, allocatable]
└── error : diagnostic                  [private, allocatable]
    ├── category         : character(:)
    ├── code             : character(:)
    ├── source           : character(:)
    ├── schema_pointer   : character(:)
    ├── instance_pointer : character(:)
    └── message          : character(:)
```

All deferred-length character components are allocatable. `diagnostic` is
private to validation. The `pointer` component holds the node's JSON Pointer
within its source document.

### Resources and documents

The registry owns a graph of structurally checked documents. The
`from_registry` procedure copies this graph and resolves its references
using only registered resources. Both `load` and `compile` start with an
empty graph and can optionally retrieve additional local documents.
For `from_registry`, the entry node can belong to any registered resource.

Each document root has a retrieval URI and a canonical URI, which can
differ when the document declares `$id`. An embedded resource has its own
base URI and root node. Its `document` index points back to the containing
document's resource. JSON Pointer fragments start at the target resource
root, while diagnostics retain the full path within the original document.
An anchor name belongs only to the declaring node's resource.

### Child links

The first `used` entries of `nodes` form a directed graph. Compilation reserves
each index before visiting children. Indices stay valid when the array grows.
Zero denotes an absent child rule. A boolean schema, even `false`, has its
own positive index. For example, the output schedule assertions produce
the following tree with the sample's keyword order.

```text
[1] object, required = ["times"]
 ├── properties["times"] ──────────► [2] array, minItems = 1
 │                                    └── items ──► [3] number
 ├── properties["subintervals"] ───► [4] array
 │                                    └── items ──► [5] integer, minimum = 1
 └── additionalProperties ─────────► [6] false
```

Each `member_name` holds a deferred-length string. The `property_names`
edge applies a subschema to each name as a string before the evaluator
checks its associated value. Zero means the keyword is absent.

In a `schema_map`,
`names(j)` selects `children(j)`. The `properties` map sends each member
value to its child. The `dependent_schemas` map sends the entire object
to every child whose name is present, retaining the current instance path
and cycle detection state. The `dependent_required` entries hold only names.
They introduce no graph edges.

For arrays, `prefix(j)` applies at JSON index `j-1`. The `contains` edge
applies independently to every element. Its `match_limits` count successful
evaluations of that subschema. Both rule groups and the string length assertions use
`size_rules` with optional lower and upper bounds of type `number`.
The evaluator counts members, elements or Unicode code points according
to the instance type.

### Composition links

The three group slots correspond to `allOf`, `anyOf` and `oneOf`. Each
present group owns an array of child indices in branch order. The separate
`negated` index points to the single schema under `not`, or is zero when
absent. All these links apply to the current instance value.

Each branch gets a temporary `evaluation_result`. A failed group can retain
supporting diagnostics in `details`. The evaluator tracks active nodes
at the current instance location to detect cycles. Returning from a branch
releases its marks, so another branch can evaluate the same target.

### Conditional links

The three indices refer to the schemas under `if`, `then` and `else`.
Zero denotes an absent keyword. The evaluator uses a temporary result
for the predicate and passes the caller's result to the selected branch.
All three links stay at the current instance location and share the
active node set used for cycle detection.

### Reference links

The [README example](README.md#local-references) has four schema nodes.
The two property schemas pass their values to the same target. The
`maximum` assertion belongs to node 3 alone.

```text
[1] object
 ├── scale ─────► [2] $ref ──────────────┐
 └── fraction ──► [3] maximum = 1, $ref ─┴──► [4] positive number
```

The `$defs` map itself creates no evaluation edge. Compilation builds
node 4 at `/$defs/positive`. After all nodes exist, the resolver looks
up each reference by resource and fragment and sets its target index.
The target can also be an ancestor. For example, `{"items":{"$ref":"#"}}`
links the item schema back to the root for each successive array element.

### Numeric and equality operands

Each numeric bound has a presence flag and a `number` that retains the
DOM's integer or real representation. The four slots correspond to
`minimum`, `maximum`, `exclusiveMinimum` and `exclusiveMaximum`.

For `multipleOf`, compilation factors the positive integer divisor into
an odd part and a power of two. Zero is always a multiple. For any other
integer, the evaluator checks that its odd part is divisible by the
divisor's odd part and that it has at least as many factors of two.
For example, 24 and 12 have the same odd part, 3, with three and two
factors of two respectively. The test uses no floating-point division.

[schema_instance.F90](src/schema_instance.F90) defines the shared
`number` representation. [schema_operands.f90](src/schema_operands.f90)
defines `operand`. Each operand owns an allocatable array of entries, one per
JSON value in preorder. An entry's `after` index skips its entire subtree.
For example, in `[["a"],2]` the outer array occupies entry 1, the inner
array entry 2, the string entry 3 and the number entry 4. Entry 2 has
`after = 4`. The evaluator can thus advance to the next enum choice without
following pointers into the original DOM. Copying a compiled schema also
copies its operands.

When `unique_items` is true, validation makes a second pass over the array.
A temporary table holds hashes and zero-based positions, using space
proportional to the array length. On a hash match the evaluator captures
the current item as an `operand` and revisits earlier candidates for exact
comparison. This also handles distinct integers that round to the same
real value during hashing. The table and operand belong to the current call.

## JSON DOM

In [json.F90](vendor/json.F90), branches between types show Fortran
inheritance through `extends`. Entries with a colon show data components.

```text
json_value                              (abstract)
│
├── json_integer
│   └── value : integer(int64)
│
├── json_real
│   └── value : real(real64)
│
├── json_boolean
│   └── value : logical
│
├── json_string
│   └── value : character(:)            [allocatable]
│
├── json_null
│
└── json_struct                         (abstract)
    │
    ├── json_object
    │   └── first : object_member       [pointer]
    │
    └── json_array
        ├── first : array_element       [pointer]
        └── last  : array_element       [pointer]
```

Both `object_member` and `array_element` contain an allocatable polymorphic
`class(json_value)` component. This gives the DOM its recursive structure.

## Compilation and evaluation

### Source organization

```text
json_schema
├── compile_impl
│   └── compile_node_impl
└── validate_view_impl
```

[json_schema.f90](src/json_schema.f90) declares the public types, the
private graph representation and the interfaces implemented by the
submodules. It also defines the validation result methods and the wrapper
that turns a JSON DOM into an instance view.

- [compile_impl](src/json_schema-compile_impl.f90) implements registration,
  loading and compilation. It manages resources and resolves references
  once their targets are available. Compiling from a registry links a copy
  of the registry's graph.
- [compile_node_impl](src/json_schema-compile_node_impl.f90) translates
  each schema into a node and recursively compiles its subschemas. The
  interface for `compile_node` lives in `compile_impl`, so only the
  compiler and its descendants can call it.
- [validate_view_impl](src/json_schema-validate_view_impl.f90) evaluates
  the compiled graph through the instance view shared by all adapters.

### Data flow

```text
 Schema JSON                       Input DOM        Petaca sublist
      │                                │                  │
      ▼                                ▼                  ▼
 class(json_value)                 root%get()     petaca_instance()
      │                                │                  │
      │ compile()                      └────────┬─────────┘
      ▼                                         ▼
 compiled_schema                         instance_view
      │                                         │
      └────────────────► validate_view() ◄───────┘
                               │
                               ▼
                       validation_result
```

The schema DOM is needed only during compilation. The generic
`schema%validate(value, result)` accepts a DOM or a view. The DOM overload
constructs the view internally. Neither the graph nor the result retains
the view.

### Evaluation state

The [proposal for evaluated properties and items](evaluated-locations.md)
describes a deferred extension of the internal result.

`evaluate_instance` sets the input path at the root or on descent into
a member or array element. It calls `evaluate_node` to apply the schema
at that location. Every node goes through the same sequence.

1. `check_assertions` checks the value without descending into its children.
2. `evaluate_object` or `evaluate_array` handles any container rules,
   calling `evaluate_instance` for the children that need validation.
3. Keywords such as `allOf` apply other schemas through `evaluate_node`
   with the current context. A `$ref` continues the loop in `evaluate_node`
   so long reference chains do not grow the call stack.

Two types are local to `validate_view_impl`.

```text
evaluation_context
├── path       JSON Pointer to the current instance value
└── active(:)  logical flags indexed by graph node

validation_result (public)
└── evaluation_result (extends validation_result)
```

References and branches at the same location share a context. Descending
into a member or array item gives the child its own context. For example,
a recursive schema can visit the same node at both the root and `/0`.
The evaluator allocates the flags only when needed and reuses their
storage across siblings after clearing the marks from each traversal.
Each flag occupies one byte on the four tested compilers. See the
[cycle-detection comparison](test/cycle_benchmark.md) for the tradeoffs.

The private extension currently inherits all its fields. It lets the
evaluator add branch-specific data later without changing the public type.
At the end of validation the evaluator copies the root validity flag
and moves its diagnostic allocations into the caller's result.

### Instance access

The dynamic type of an [instance_view](src/schema_instance.F90) identifies
the JSON category. The evaluator can check any root view. It can start
a traversal only on a container and look up names only on an object.

```text
instance_view (abstract)                    check()
├── null_view
├── boolean_view                            value : logical
├── number_view                             value : number
├── string_view                             value : character(:), pointer
└── container_view (abstract)               begin() deferred
    ├── object_view (abstract)              mapped()
    │   ├── dom_object
    │   └── list_view                       Petaca
    └── array_view (abstract)
        ├── dom_array
        ├── parameter_array                 Petaca
        └── vector_view                     example

child_iterator (abstract)                   at_end(), next(), name(), value()
├── dom_iterator
├── petaca_iterator
└── vector_iterator                         example
```

Each iterator lends the evaluator a pointer to its current child. Independent
iterators own separate storage. For example, to present an array containing
`[1, "x", 2]`, the DOM iterator lends its number view, then its string view,
then reuses the number view. The evaluator finishes with each child before
advancing. The same `string_view` type presents a member name when checking
`propertyNames`.

For a DOM root, `validate_json` owns a local `dom_views` variable and
borrows the appropriate slot through `get`. Compilation uses the same
technique to capture `const` and `enum` values. The resulting owned
operands keep private integer tags in their flat entry arrays.

The [DOM adapter](src/json_instance.f90) uses the native object and array
iterators. The [Petaca adapter](adapters/petaca_schema_adapter.f90) uses
a list iterator or a position in a borrowed array. It exposes a matrix
column as a vector and a vector element as a scalar. For example, JSON
Pointer `/a/1/2` selects the Fortran element `a(3,2)`.

See [the adapter contract](README.md#adapting-another-instance-representation)
and [the vector example](test/vector_adapter.f90) for extending the evaluator.
