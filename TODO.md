# To-do

## Consolidation

- [ ] Compare cycle-detection strategies in
  [validate_view_impl](src/json_schema-validate_view_impl.f90).

  `evaluation_context%active` currently allocates one logical per occupied
  graph node when cycle detection is needed. Nested instance locations can
  keep several such arrays alive at once. Siblings reuse the storage.

  Compare the current flags with a stack of active node indices per
  instance location. A stack would allow `evaluate_same` to restore the
  entry depth on return without retracing reference chains, but membership
  checks would take linear time. Also consider 8-bit flags if supported
  across the compiler toolchains.

  Measure peak memory and validation time for representative inputs,
  large schemas, deeply nested instances and long reference chains.
  Verify that cycles at the same location are still detected and that
  sibling branches and recursive descent can revisit a node.
