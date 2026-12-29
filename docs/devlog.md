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

## Milestone 2: depth buffer and depth test, clear, and swap

`RasterCore` in the same file: two RGB565 color buffers and one 16-bit depth buffer, with Draw,
Clear and Swap commands.

```
sbt -batch -Dmycpu.build=build "soc/testOnly mycpu.soc.RasterizerSpec"
```

Result: 7 of 7 passed (2 min 24 s).

```
[info] RasterCore
[info] - should clear the back buffer, show it only after a swap and a vertical blank, and count frames
[info] - should keep the nearer pixel whatever the order of drawing
[info] - should follow the depth rule of each mode on ties, write depth only when allowed, and clamp colors
[info] - should match the model on 300 random triangles, seed 1
[info]   + 300 triangles, 146595 covered pixels
[info] Tests: succeeded 7, failed 0, canceled 0, ignored 0, pending 0
```

Directed cases: depth ties in each blend mode, depth test and depth writes on and off, clamping,
clear, and swap.

## Milestone 3: Gouraud color

R, G and B planes, floored, clamped to 0 to 255 and packed as RGB565 (the hardware of milestone 2).
Also the model's setup against the vector file, and a command taken in the cycle of a triangle's
last pixel.

```
sbt -batch -Dmycpu.build=build "soc/testOnly mycpu.soc.RasterizerSpec"
```

Result: 10 of 10 passed (3 min 51 s).

```
[info] - should give shared edges to exactly one of the two triangles
[info] - should come out of the setup of the model, which skips the degenerate and off-screen triangles
[info] - should cover the pixels of the model in scan order, one pixel per cycle
[info] - should hold a fragment that is not taken, and lose or repeat none
[info] - should clear the back buffer, show it only after a swap and a vertical blank, and count frames
[info] - should keep the nearer pixel whatever the order of drawing
[info] - should take the next command in the cycle the last pixel of a triangle writes, and keep that write
[info] - should follow the depth rule of each mode on ties, write depth only when allowed, and clamp colors
[info] - should shade flat colors exactly, and gradients and negative slopes within one step of exact interpolation
[info] - should match the model on 1,000 random triangles, seed 1
[info]   + 1000 triangles, 508470 covered pixels
[info] Tests: succeeded 10, failed 0, canceled 0, ignored 0, pending 0
```

Directed cases: flat colors, gradients, negative slopes, a sliver, and degenerate and off-screen
triangles (IDs 6, 7 and 12).
