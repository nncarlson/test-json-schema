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

- [x] Isolate Flang leaks and verify the workarounds on 22.1.5 and 23.1.7
  in Debug and Release. The JSON reader explicitly deallocates polymorphic
  values ([LLVM #237012](https://github.com/llvm/llvm-project/issues/237012)).
  Before Flang 24, composition rules use an allocatable array of branch
  groups ([LLVM PR #224345](https://github.com/llvm/llvm-project/pull/224345)).
  The remaining parameter list leak is tracked in
  [Petaca #43](https://github.com/nncarlson/petaca/issues/43).

- [ ] Verify the array component fix with Flang 24. Retest without each
  workaround as fixed runtimes become available.

- [x] Trace the NAG 7.2 invalid reads in the registry and vector tests.
  Builds 7245 and 7256 reproduce them with `-C=calls` or `-C=all`. The generated call
  check at entry to `json_object_delete` reads `__NAGf90_procref` data
  from the expired stack frame of `compile_node` after `it%at_end()`.
  Valgrind reports no errors with `-g` alone or `-g -O4`.

- [ ] Reduce the NAG procedure-check failure to a standalone compiler test.

- [ ] Investigate Intel 2026.3 uninitialized reads during real-number
  conversion under Valgrind (lifetime and Petaca tests).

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
