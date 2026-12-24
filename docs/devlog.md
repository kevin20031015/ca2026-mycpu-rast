# Development log

For each milestone: the test command and its result. Commands run from the repository root
unless a directory is named. The revisions and tools are in `results/environment.txt`.

## Before milestone 1: regression baseline (2026-12-19)

Revision `4dbe6df` (every T5 exercise filled, on top of `cac8a96`). Each target runs from
`5-soc/`; the full output is in `results/regression-baseline.log`.

| Target | Result |
|---|---|
| `make test` | 116 of 116 passed |
| `make test-programs` | 24 programs passed (T5, rv32im_zicsr) |
| `make check-vga check-qr` | 22 checks passed |
| `make check-shell` | 6 checks passed |
| `make act4` | 101 of 101 passed, 10 suites |

No target fails, so there are no pre-existing failures.

## Milestone 1: one flat-colored triangle, coverage only

`RasterWalker` in `5-soc/src/main/scala/mycpu/soc/Rasterizer.scala`, tested against
`RasterModel` on the 12 vectors in `5-soc/src/test/resources/rast/m1-vectors-v0.3.csv`.

```
sbt -batch -Dmycpu.build=build "soc/testOnly mycpu.soc.RasterizerSpec"
```

Result: 3 of 3 passed (49 s).

```
[info] RasterizerSpec:
[info] The M1 vectors (v0.3)
[info] - should give shared edges to exactly one of the two triangles
[info] RasterWalker
[info] - should cover the pixels of the model in scan order, one pixel per cycle
[info] - should hold a fragment that is not taken, and lose or repeat none
[info] Tests: succeeded 3, failed 0, canceled 0, ignored 0, pending 0
```

Directed cases: fill rule and shared edges (IDs 1 and 2, IDs 10 and 11), sub-pixel vertices
(IDs 4, 8 and 9), and stalls.
