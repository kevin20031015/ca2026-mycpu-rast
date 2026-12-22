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
