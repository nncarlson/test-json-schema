# To-do

## Consolidation

- [ ] Compare cycle-detection strategies in
  [validate_view_impl](src/json_schema-validate_view_impl.f90).

  `evaluation_context%active` currently allocates one logical per occupied
  graph node when cycle detection is needed. Nested instance locations can
  keep several such arrays alive at once. Siblings reuse the storage.

  Compare the current flags with a stack of active node indices per
  instance location. A stack would allow `evaluate_node` to restore the
  entry depth on return without retracing reference chains, but membership
  checks would take linear time. Also consider 8-bit flags if supported
  across the compiler toolchains.

  Measure peak memory and validation time for representative inputs,
  large schemas, deeply nested instances and long reference chains.
  Verify that cycles at the same location are still detected and that
  sibling branches and recursive descent can revisit a node.

- [ ] Revisit how `instance_view` represents JSON value types. Compare the
  current tag and scalar components with a Fortran type hierarchy for
  JSON values. Consider representation-specific extensions of object and
  array views that implement `begin` for each adapter.

  Compare type safety, storage and code clarity. Check whether iterators
  can reuse views efficiently when successive values have different types.

## Deferred validation keywords

- [ ] Revisit `unevaluatedProperties` when an application needs to reject
  unknown properties across schemas combined with `allOf` or `$ref`.
- [ ] Revisit `unevaluatedItems` when an array schema needs to constrain
  positions left uncovered by other rules, including `contains`.

Neither keyword appears in the 30 Truchas reference schemas. Keep reporting
both as unsupported during compilation. The [design proposal](evaluated-locations.md)
covers result propagation, reference traversal and tests for both keywords.

## Possible features

- [ ] Consider allowing schema authors to supply custom validation messages
  for a schema node or individual keywords. See Ajv's
  [`errorMessage` extension](https://ajv.js.org/packages/ajv-errors.html)
  for an example.

  Fall back to generated messages and preserve the diagnostic code,
  schema location and instance location. Keep runtime errors unchanged.

- [ ] Consider using schema annotations to generate input panels and
  reference documentation. For example, a UI could use `title` for field
  labels, `description` for tooltips and `default` for suggested values.

  Compare reading the original schema DOM with retaining annotations in
  the compiled schema and exposing them through an introspection API.
