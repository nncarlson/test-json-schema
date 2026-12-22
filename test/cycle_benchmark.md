# Cycle detection during validation

The evaluator keeps a logical flag per occupied graph node at each
instance location that needs cycle detection. This gives constant-time
membership checks, including along long reference chains. The flags use
one byte each on the tested versions of GCC, NAG, Intel and LLVM.
The kind falls back to default logical if the processor does not provide
a logical kind with the same kind value as `int8`.

## Running the benchmark

From the project root, build the optional driver and run the cases.

```sh
cmake -S . -B build/bench -DCMAKE_BUILD_TYPE=Release
cmake --build build/bench --target cycle_benchmark
python3 -B test/cycle_benchmark.py build/bench/cycle_benchmark
```

The script accepts multiple driver paths to compare builds. Each driver
parses the input and compiles the schema once, warms up the evaluator,
then reports seven batches of repeated validations. The script checks the
outcome and reports median CPU microseconds per validation. Timing is
informational and excluded from the automated test suite.

## Implementation comparison

The comparison used GCC 16.1.1 with `-O3`. Each cell gives the range of
two batch medians with the build order reversed on the second run.
The experimental stack stored eight node indices inline and doubled
its overflow buffer as needed. Membership checks scanned the active indices.
Only the compact flags implementation is retained in the library.

| Input | Default flags (µs) | Compact flags (µs) | Stack (µs) |
|---|---:|---:|---:|
| Mesh | 3.17–3.84 | 3.22–3.27 | 3.23–3.88 |
| VOF | 8.16–8.18 | 8.18–8.29 | 8.27–8.33 |
| 64 nested arrays | 27.76–27.87 | 28.38–29.06 | 24.66–25.55 |
| Same input with 4,096 unused definitions | 37.89–38.08 | 29.83–30.18 | 25.62–25.74 |
| 1,000 siblings with 4,096 unused definitions | 287–290 | 293–300 | 289–294 |
| 100 references | 1.15–1.16 | 1.13 | 2.58–2.60 |
| 1,000 references | 11.59–12.27 | 10.62–10.65 | 195.55–195.64 |
| 1,000 references ending in a mismatch | 10.60–11.97 | 10.70–11.22 | 195.59–197.40 |
| 1,000 references ending in a cycle | 11.81–12.14 | 11.85–12.32 | 196.03–196.18 |

Separate instrumented builds counted cycle-tracking allocations and peak
live heap payload. These counts exclude allocator overhead, descriptors,
the stack's eight inline slots and all unrelated evaluator storage.

| Input | Allocations with either flag kind | Default bytes | Compact bytes | Stack allocations | Stack heap bytes |
|---|---:|---:|---:|---:|---:|
| Mesh | 2 | 376 | 94 | 0 | 0 |
| VOF | 4 | 2,592 | 648 | 0 | 0 |
| 64 nested arrays | 64 | 512 | 128 | 0 | 0 |
| Same input with 4,096 unused definitions | 64 | 1,049,088 | 262,272 | 0 | 0 |
| 1,000 siblings with 4,096 unused definitions | 1 | 16,392 | 4,098 | 0 | 0 |
| 1,000 references | 1 | 4,004 | 1,001 | 8 | 6,144 |

The stack eliminated heap allocations for the application examples with
little change in their execution times. On long chains each additional
reference scanned the previous indices, making the total search cost
quadratic. Compact flags keep linear traversal time and reduce flag
storage by 75%. The remaining cost scales with graph size and the number
of simultaneously active instance locations.
