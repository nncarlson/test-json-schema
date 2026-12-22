# To-do

## Release documentation and testing

- [ ] Write a Draft 2020-12 meta-schema for the supported subset. Verify
  that the library can compile it and that it validates itself. Compare
  its results with the compiler's structural checks on valid and malformed
  schemas. Keep compilation independent of a meta-schema validation pass.

  Document exclusions explicitly alongside the meta-schema. List unsupported
  keywords, restrictions such as integer-valued `multipleOf` divisors,
  numeric and URI limitations, and the rejection of unknown keywords.
  Identify checks that require compilation, such as resolving references
  and detecting conflicting resource identities.

## Consolidation

- [x] Compare cycle-detection strategies. Retain indexed flags with a
  compact logical kind. See the [measurements and benchmark](test/cycle_benchmark.md).

- [ ] Revisit `logical(logical8)` for cycle-detection flags in a few years.
  When the supported compiler versions provide `logical8` in
  `iso_fortran_env`, replace the `int8`-based `flag_kind` selection in
  [validate_view_impl](src/json_schema-validate_view_impl.f90). Verify
  one-byte storage and run the compiler test matrix before switching.

- [x] Replace the public instance tags with [typed views](type-hierarchy.md#instance-access).
  Iterators reuse storage for each supported child category.

- [ ] Investigate Valgrind findings reproduced with the original and typed
  views. LLVM 22.1.5 reports lost allocations including strings from the
  JSON reader. Intel 2026.3 reports uninitialized reads during real-number
  conversion. NAG 7.2 with runtime checks reports invalid reads during
  JSON object finalization. Isolate each before attributing a cause.
  Reproduce with the lifetime, registry, vector and Petaca test programs.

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
