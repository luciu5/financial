# Banking posterior simulation validation, 2026-11-23

The comparison uses financial 95aae83 and the revised development source,
R 4.6.1 on Linux, one BLAS thread, and eight supplied parameter draws for two
mergers on each fixture. The three-bank single-market fixture uses the Beta
shortfall quadrature. The 12-bank fixture has three active banks in each of
12 overlapping markets. Both use rate-solver tolerance 1e-8 and 250 iterations
per attempt. Each timed run calibrates once and reuses the same fit for both
scenarios. Times are medians of three fresh R processes on a shared machine.

| Fixture | Calibration old / new (s) | Two mergers old / new, one worker (s) | New, two workers (s) | Certified draw–merger pairs old / new |
| --- | ---: | ---: | ---: | ---: |
| Single market | 1.966 / 0.157 | 27.501 / 4.296 | 2.941 | 10 / 16 |
| Sparse multimarket | 0.113 / 0.090 | 3.531 / 1.307 | 1.120 | 16 / 16 |

For the last column, each side's realized marginal profit is divided by its bank
quantity. The audit uses the release-test demand and ownership derivatives,
the model's funding and liquidity costs, and the feasible direction at a
bound. A pair counts only if both scenarios pass the common 1e-5 comparison
threshold. The revised solver itself requires 1e-8 on these inputs. On the
single-market fixture all six legacy misses occurred in the pooled-liquidity
scenario. Its worst normalized residual was 0.295. All 64 revised competition
and full solutions passed the independent audit at 1e-8.

Counting time spent on all attempts, seconds per certified pair fell from
2.750 to 0.269 in the single market and from 0.221 to 0.082 in the sparse
market. Across jointly certified solutions the maximum absolute rate
difference was 4.36e-9 in decimal rates. Maximum differences in the
averaged liquidity wedge and the standard deviation of the funding gap were
3.25e-9 and 5.42e-7 respectively. These are deterministic fixtures.

Median peak process RSS for the two-fixture serial benchmark was 199 MiB on
the original version and 201 MiB on the revision. In a separate 256-draw
sparse calibration, the cached fit serialized to 2,151,063 bytes and compact
storage to 59,385 bytes. Peak process RSS, including serialization, was
192 MiB cached and 144 MiB compact. Compact storage defers calibration work
to each simulation. Cached storage is the default for repeated mergers.

## Reproduction

From the revised checkout, select the version to measure with R_LIBS and run
the following commands. Use separate output directories for each revision
and worker count. The audit writes per-bank rates, liquidity measures and
residuals for comparison by fixture, draw, scenario, stage and bank.

```sh
mkdir -p /tmp/bank-benchmark
OPENBLAS_NUM_THREADS=1 /usr/bin/time -v Rscript ci/benchmark-bank.R /tmp/bank-benchmark 1
OPENBLAS_NUM_THREADS=1 BANK_BENCH_AUDIT=1 Rscript ci/benchmark-bank.R /tmp/bank-benchmark
OPENBLAS_NUM_THREADS=1 BANK_BENCH_STORAGE=compact /usr/bin/time -v Rscript ci/benchmark-bank.R /tmp/bank-benchmark
```

Repeat the timing with two workers and the storage run with `cached`.
The extended package regressions cover constrained convergence, posterior
draw identity, selective extraction, compact and parallel replay, partial and
total failure, archived fit structure, and debt and banking economic oracles.
