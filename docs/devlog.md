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

## Milestone 4: perspective-correct texturing with nearest-texel sampling

The S (s/w), T (t/w) and Q (1/w) planes, the reciprocal unit `Recip` in
`5-soc/src/main/scala/mycpu/soc/Recip.scala`, and one 128 x 128 texture.

```
sbt -batch -Dmycpu.build=build "soc/testOnly mycpu.soc.RecipSpec"
```

Result: 1 of 1 passed (2 min 38 s), 1,065,633 inputs, 0 mismatches.

```
[info] RecipSpec:
[info] Recip
[info] - should match the model on every input below 2^16, the powers of two and their neighbors, and random inputs
[info]   + 1065633 inputs (65,536 below 2^16, 97 powers of two and neighbors, 1000000 random), 0 mismatches; largest relative error 1.61e-05
[info] Tests: succeeded 1, failed 0, canceled 0, ignored 0, pending 0
```

```
sbt -batch -Dmycpu.build=build "soc/testOnly mycpu.soc.RasterizerSpec"
```

Result: 13 of 13 passed (5 min 14 s).

```
[info] - should give shared edges to exactly one of the two triangles
[info] - should come out of the setup of the model, which skips the degenerate and off-screen triangles
[info] - should cover the pixels of the model in scan order, one pixel per cycle
[info] - should hold a fragment that is not taken, and lose or repeat none
[info] - should clear the back buffer, show it only after a swap and a vertical blank, and count frames
[info] - should keep the nearer pixel whatever the order of drawing
[info] - should take the next triangle while the pixels before it are on their way, and make the other commands wait for them
[info] - should follow the depth rule of each mode on ties, write depth only when allowed, and clamp colors
[info] - should shade flat colors exactly, and gradients and negative slopes within one step of exact interpolation
[info] - should take the nearest texel, and wrap texel coordinates below 0 and from 128 on (GL_REPEAT)
[info] - should take the texel of the exact perspective-correct coordinates, away from texel edges
[info]   + 45600 pixels, 39096 away from texel edges; coordinates within 0.0095 texels of exact; straight interpolation would take another column at 45073
[info] - should multiply the texel by the Gouraud color, and leave the texture out when texturing is off
[info] - should match the model on 1,000 random triangles, seed 1
[info]   + 1000 triangles, 523616 covered pixels
[info] Tests: succeeded 13, failed 0, canceled 0, ignored 0, pending 0
```

Directed cases: texture wrapping (coordinates below 0 and from 128 on), perspective against exact
coordinates, the texel times the Gouraud color, and texel writes in order with triangles.

## Milestones 1 to 4 against an independent oracle

`RasterOracle` in `5-soc/src/test/scala/mycpu/soc/RasterOracle.scala` computes the covered pixels, the
depth, the color and the texture coordinates of a triangle from its vertices alone, without any code
of the model. The triangles of the tests are now in `RasterCases.scala`, used by the hardware tests
and by the oracle.

```
sbt -batch -Dmycpu.build=build "soc/testOnly mycpu.soc.RasterOracleSpec"
```

Result: 4 of 4 passed (18 s). The full output, with one line per directed case, is in
`results/model-oracle.log`.

```
[info] - should cover the same pixels as the oracle on the 12 triangles of the vector file
[info] - should agree with the oracle on every directed case
[info] - should agree with the oracle on 1,000 random triangles, seed 1
[info]   + 1215 triangles (215 skipped), 496963 pixels, coverage equal; largest differences: depth 1 (at 1120 pixels), color 1 (in 251 channels), texel 0.0062
[info] - should draw every pixel on a shared edge exactly once, on 1,000 random pairs, seed 2
[info]   + 1000 pairs, 905124 pixels, coverage equal; pixel centers exactly on the shared edge: 0 in the 500 pairs with a random edge, 8007 in the 500 with an edge through pixel centers; 0 holes, 0 drawn twice
[info] Tests: succeeded 4, failed 0, canceled 0, ignored 0, pending 0
```

The random triangles of `RasterizerSpec` changed: all 1,000 now come from vertices, and planes of
random numbers, which leave every range and wrap around, are a test of their own. The oracle has
nothing to say about those.

```
sbt -batch -Dmycpu.build=build "soc/testOnly mycpu.soc.RasterizerSpec"
```

Result: 14 of 14 passed (6 min 40 s). The full output is in `results/rasterizer-tests.log`, with that of
`RecipSpec` (1 of 1 passed, 1,065,633 inputs, 0 mismatches).

```
[info] RasterCore on random triangles
[info] - should match the model on 1,000 random triangles, seed 1
[info]   + 1000 triangles, 496963 covered pixels
[info] - should match the model on 200 triangles whose planes are random numbers
[info]   + 200 triangles, 93882 covered pixels
[info] Tests: succeeded 14, failed 0, canceled 0, ignored 0, pending 0
```

Two things the oracle showed:

- In 500 random pairs of triangles with a common edge, no pixel center lies exactly on that edge, so
  they do not test the fill rule. Another 500 pairs have an edge through pixel centers: 8,007 of
  them, each drawn exactly once.
- With a depth ratio of 1,024 in one triangle over the whole screen, the texture coordinates stay
  within 0.0063 texels of the exact ones.

Directed cases: the triangles of the vector file (coverage only) and of `RasterCases.Directed`, which has a floor from w = 1 to w = 1024.
