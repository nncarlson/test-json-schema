# Evaluated properties and items

Deferred design proposal. The [to-do list](TODO.md#deferred-validation-keywords)
records when to reconsider each keyword. Both remain unsupported.

## What must a successful evaluation return?

Consider the input `{"x": 1, "y": 2}` and this schema.

```json
{
  "$defs": { "point": { "properties": { "x": true } } },
  "$ref": "#/$defs/point",
  "properties": { "y": true },
  "unevaluatedProperties": false
}
```

The root evaluates `y`. The reference target evaluates `x`. Both evaluations
apply to the same object. The root combines their results, so there are no
remaining properties and the input passes.

Now move just the final check into the reference target.

```json
{
  "$defs": {
    "point": {
      "properties": { "x": true },
      "unevaluatedProperties": false
    }
  },
  "$ref": "#/$defs/point",
  "properties": { "y": true }
}
```

The target sees the same input object. Its own rules have evaluated only
`x`, so it rejects `y`. The caller's success with `y` cannot help the target.

**A schema receives the results of its successful subschemas. It starts
with no properties or items credited to it by its caller or siblings.**
This is why the sets belong to `evaluation_result`. All these evaluations
share an `evaluation_context`, including the cycle detection flags.

See [Draft 2020-12 Core §11](https://json-schema.org/draft/2020-12/json-schema-core#section-11)
for the scope and ordering rules.

## What to record

Record only immediate children of the current instance value. When
`properties` successfully applies a schema to `address`, the enclosing
object records `address`. The schema applied to the address handles
`street` and `city` independently. Those names never enter the enclosing
object's result.

Proposed private fields of `evaluation_result` in
[validate_view_impl](src/json_schema-validate_view_impl.f90):

```fortran
logical :: all_evaluated = .false.
type(member_name), allocatable :: properties(:)
integer(int64) :: prefix_count = 0
integer(int64), allocatable :: indices(:)
```

- An object uses exact member names. Reuse `member_name` and `lookup` from
  [schema_paths](src/schema_paths.f90) to distinguish `"x"` from `"x "`.
  Storing iterator positions would require every adapter to enumerate
  object members in the same order on every pass.
- An array uses the count of consecutive evaluated items starting at zero
  and a sorted set of extra zero-based indices from `contains`. For
  example, a prefix of two and matches at indices 1 and 4 give
  `prefix_count = 2` and `indices = [4]`. For a six-element array, the
  remaining indices are 2, 3 and 5. Merge by taking the longer prefix
  and combining distinct indices beyond it. Use a growing buffer for
  matches to avoid reallocating for each item.
- Either container can set `all_evaluated` and release its lists when all
  children are covered. Otherwise unallocated lists are empty. Scalars
  need no storage. The public `validation_result` remains unchanged.

Start with linear name lookup for small objects. Measure the cost on
large objects before introducing a more elaborate set representation.

## Which rules contribute?

The following table assumes the enclosing evaluation succeeds. An
invalid subschema supplies no sets. Its diagnostics may still be needed.
A runtime failure aborts evaluation.

| Rule | Contribution at the current location |
|---|---|
| `properties` | Present names whose values received a property schema. |
| `additionalProperties` | Remaining names to which this keyword applied. Its choice of names still depends only on adjacent property rules. |
| `required`, `dependentRequired`, `propertyNames` | None. Checking a name or its presence leaves the value unevaluated. |
| `prefixItems`, `items` | The actual prefix covered, and the remaining positions if `items` is present. |
| `contains` | Every matching index, including matches beyond the minimum count. |
| `$ref`, `dependentSchemas` | The target's result and the results of all triggered schemas. A trigger alone contributes no name. |
| `allOf`, `anyOf`, `oneOf` | Union of all successful branches after checking the group's validity. |
| `not` | None. |
| `if`, `then`, `else` | A successful predicate and the selected branch, if present. A failed predicate contributes nothing. |
| `unevaluatedProperties`, `unevaluatedItems` | Every remaining child after other applicable rules finish. On success the container is fully covered. |

An omitted `items` or `additionalProperties` contributes nothing. An
explicit `true` applies to each remaining child. Preserve the compiler's
zero index for absence, including for the two new keywords.

Two existing shortcuts deserve attention. Every successful `anyOf`
branch matters. Also, when tracking is needed, evaluate a standalone
`if` even when both branches are absent. See
[Core §10.2](https://json-schema.org/draft/2020-12/json-schema-core#section-10.2).

## Changes to the evaluator

1. Add an `unevaluated` child index to each of `object_rules` and
   `array_rules`. Compile the keyword value as a schema, including boolean
   schemas. Enable each keyword only when its evaluator is ready.
2. Start each `evaluate_instance` without a request for its children's
   sets. In `evaluate_node`, collect sets if the caller requests them or
   this node has an applicable unevaluated keyword. Pass that request to
   same-location subschemas whose results can contribute. A child at a
   deeper input location makes its own decision. Schemas with neither
   keyword incur no set allocations or additional container traversals.
3. Give each child a temporary result wherever an `intent(out)` argument
   would erase the parent's accumulated data. For a member or item, record
   its name or index on success. For a schema applied at the same location,
   merge its successful sets. Preserve the existing failure and diagnostic
   handling. In `evaluate_group`, merge only after the group succeeds.
4. After all contributing rules succeed, iterate the container again if
   necessary. Skip covered children. Apply the unevaluated schema through
   `evaluate_instance` at each remaining child's path. Preserve the keyword's
   schema pointer and the child's instance pointer in failures.

### Reference chains

The current `evaluate_node` loop can replace the caller's result when it
follows a reference. A caller with an unevaluated keyword needs to finish
work after the target returns.

Keep the iterative loop. When following a reference, save a frame if
the current node has a pending final check or has accumulated sets that
its caller requested. Each frame owns the node index and its partial
result. Start the target with empty sets. Skip the frame for a node that
has nothing to contribute and no pending check.

After the last target succeeds, pop frames in reverse order. For each
frame, merge the returned sets into its partial result, run its pending
check if any, and pass the combined result outward. On failure, discard
pending frames and use the existing cycle-mark cleanup. Retain the last
target index for retracing the chain. A chain without tracking or checks
needs no frames.

For example, in a chain A → B → C where only B has a final check, B
can use C's contributions. If A is collecting results for an enclosing
schema, A's contributions remain in its own frame until B succeeds.

## Verification before enabling support

- Exercise both reference examples above, including a long chain with a
  check in the middle. Verify the reported schema and instance paths.
- Test two successful `anyOf` branches covering different children and a
  failed branch that evaluated a child before failing. Reverse branch
  order and schema keyword order.
- Compare absence with explicit `true`, and test standalone `if`, `not`,
  dependencies, nested containers and an inner unevaluated rule that
  contributes to an outer one.
- Test sparse `contains` matches, overlap with a prefix, and zero matches
  with `minContains: 0`. Include boolean and schema-valued final checks.
- Run the official Draft 2020-12 fixtures for both keywords, recording
  cases blocked by other unsupported vocabulary. Exercise the JSON DOM,
  Petaca and custom views. Include an object view that changes iteration
  order between traversals.
