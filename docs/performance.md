# Performance and benchmarking

This document records how Hedger measures ledger performance, what the numbers
currently are, the hledger facts the work established, and the approaches that
were already measured and rejected. It exists so that none of those approaches
is rediscovered and re-attempted from scratch.

Performance numbers here are local, directional measurements, not portable
service-level objectives. They move by 10–20% with run order and heap state and
will drift with toolchain and fixture changes.

## The benchmark suite

Benchmarks live in `backend/benchmark/Main.hs` as the Cabal suite
`snapshot-bench`, written with `tasty-bench`. Every generation and parse step is
forced in `env` setup, outside the timed action, so a benchmark measures the
ledger operation and not fixture construction.

The suite reports at two sizes:

| Fixture | Path | Transactions |
|---------|------|--------------|
| `medium-5000` | `examples/performance/india-us-portfolio-medium-5000.journal` | 5,000 |
| `large-50000` | `examples/performance/india-us-portfolio-large-50000.journal` | 50,000 |

Large journals are external fixture files rather than embedded Haskell.

Benchmark groups cover:

- `parse` — journal load and force.
- `query` — account and boolean hledger-query matching with pagination.
- `investments` — current summary, drill-down, and 24-period monthly summaries. Each
  reads the whole history first.
- `application` — the complete in-memory investments use case.
- `investment-parts` — the pass over the transactions, the accounts of the portfolio,
  and one XIRR solve.
- `analytics` — net worth, cashflow, and asset/liability activity.
- `cashflow-parts` and `networth-parts` — the individual reports, including the
  retained strict-current-balance oracles.
- `accounts` — account tree and register.
- `xirr` — the solver on journal-derived flows.
- `transactions` — DTO projection and JSON encoding of a 200-row page.

Correctness is covered by properties and fixtures, not by the benchmarks; a
benchmark is not a correctness test.

## Running benchmarks

Inside the dev shell:

```console
cd backend && cabal bench all
```

The suite links the threaded runtime and defaults to `-N1 -T` with Tasty fixed
to `-j1` (see the `snapshot-bench` stanza in `hedger-backend.cabal`). To compare
one case honestly, select it and run it in its own process.

## Measurement discipline

These rules were each learned the hard way.

1. **Measure the component before optimizing it.** Reasoning from a reading of
   the code produced the wrong priority order three times.
2. **Force every field of a benchmarked record.** `netWorthWeight` once forced
   the timeline and breakdowns but never the lazy `currentAssets`,
   `currentLiabilities`, or `currentNetWorth` fields, so the two strict current
   balance reports — about 75% of the request at 50,000 transactions — were
   never executed. The tell was a component reported as slower than the whole
   request that supposedly contained it. Treat any component slower than its own
   parent as a measurement bug.
3. **Measure the allocation rate before attempting parallelism.** These reports
   are allocation-bound, not CPU-bound; two hledger passes do not overlap, and
   the production server runs at unrestricted `-N`.
4. **A serial microbenchmark is not concurrency evidence.** Use `-N1`, `-j1`
   for intrinsic comparisons and a separate unrestricted-`-N` load test for
   capacity and tail latency.
5. **Sharing a large intermediate across passes is not automatically cheaper
   than recomputing it**, and the difference does not show up in allocation
   figures.

## Reference numbers

At the two fixture sizes, before and after the investments, net worth, and cashflow
calculations were rewritten:

| Fixture | Operation | Before | Now |
|---------|-----------|-------:|----:|
| 5,000 | Net worth | 55 ms | 29 ms |
| 5,000 | Cashflow | 12 ms | 9 ms |
| 5,000 | Investment monthly history, 24 periods | 192 ms | 53 ms |
| 5,000 | Investment latest-date drill-down | 86 ms | 53 ms |
| 5,000 | Complete investments use case | 273 ms | 57 ms |
| 50,000 | Net worth | 251 ms | 156 ms |
| 50,000 | Cashflow | 116 ms | 82 ms |
| 50,000 | Investment monthly history, 24 periods | 1.87 s | 452 ms |
| 50,000 | Investment latest-date drill-down | 890 ms | 492 ms |
| 50,000 | Complete investments use case | 2.69 s | 504 ms |

### Where the investments time goes

At 50,000 transactions, reading them once into positions and figures takes about 390 ms
of the 504 ms. Everything after that reads the result: all rows and the 24-period
timeline together cost little more than 100 ms, most of it spent solving for rates. A cache should therefore hold the history for a journal
revision and display commodity; the figures of a scope or day need none.

## hledger facts learned the hard way

- **Depth clipping is not a display filter.** It clips account names on the
  postings *before* aggregation and valuation. A clipped row's balance already
  includes everything beneath it, which is what makes summing rows exact at any
  depth — and clipping genuinely reduces work.
- **A multi-balance totals row is the root account's inclusive balance**, not
  the sum of the displayed rows. On a consolidated report it spans both sides and
  is useless per side, so per-side totals are the sum of retained rows.
- **`AtEnd` is much cheaper than `AtThen`.** Valuing each accumulated column
  after the sum beat valuing every posting individually by 2.4x (727 ms vs
  ~303 ms at 50,000).
- **The periodic window ends at the reporting date** (`Snapshot.asOf`). Later
  postings and price directives are excluded from the report journal, because
  hledger extends the final interval to its boundary and would count them. `AtEnd`
  of the final interval and `AtDate asOf` therefore resolve the same price.
- **The XIRR solver evaluates NPV at 1025 fixed grid points per solve.** Hoisting
  per-evaluation constants took one solve from ~394 ms to ~43 ms at 50,000 flows.

## What did not work

Each entry was implemented or measured and then rejected. The reason matters
more than the verdict, because several constrain the caching design.

| Approach | Verdict | Reason in one line |
|----------|---------|--------------------|
| Split the Net Worth and Investments APIs | Rejected | Did not reduce the work a usable screen needs; moved or duplicated it |
| Progressive rendering on top of that split | Rejected | A faster empty first response is not a faster time-to-usable-screen |
| Run the two net-worth passes in parallel | Rejected | Measured ~45% regression at the server's actual `-N`; allocation-bound |
| Share the report window across reports | Rejected | Measured regression; retaining the intermediate defeats fusion |
| Frontend parallelism as the optimization | Rejected | Reduces idle wall-clock only; raises total CPU, allocation, and GC pressure |
| Clip the consolidated report | Declined | Real 62 ms win, but needs a guard, a fallback, and a fixture |
| Further XIRR / request-local flow tuning | Closed | Cannot make the cold path interactive; safe sharing is only half the win |
| Substitute the periodic total for the strict current KPI | Rejected | Collapses strict-KPI into lenient-KPI; an observable semantic change |
| Another raw-journal cache layer | Rejected | Parsing is already off the request path |
| Eagerly precompute arbitrary hledger queries | Rejected | The query space is unbounded |
| Incremental recompute keyed on the whole journal revision | Superseded | Correct objection, wrong conclusion — see below |

### Parallel report execution regresses

Parallelizing the gain report against the balance report was implemented and
measured on one binary, varying only the RTS capability count at 50,000
transactions:

| RTS | Net worth |
|-----|----------:|
| `-N1` | 713 ms |
| `-N2` | 684 ms |
| `-N4 -qg` | 757 ms |
| `-N -qg` (12 caps) | 777 ms |
| `-N` (12 caps) | **1.032 s** |

The best case is ~4% at exactly two capabilities. The control explains why:
cashflow, which contains no parallelism, also slowed from 205 ms to 247 ms under
`-N`. These reports are allocation-bound (749 MB per net-worth request), so
concurrent execution doubles the allocation rate and stop-the-world collections
serialize the two threads. `hedger-server` is built with `-with-rtsopts=-N`, so
production runs the 1.032 s configuration — landing this would have made the
endpoint roughly 45% slower while every component benchmark still looked
healthy.

### Sharing the report window regresses

Hoisting the report window so it is derived once per request instead of twice
looked free, but it is a regression, measured twice and reverted both times:

| Variant | 50,000 net worth | Allocated |
|---------|-----------------:|----------:|
| Per-report window (kept) | ~570–627 ms | 749 MB |
| Shared window | ~743–821 ms | 742 MB |
| Shared window and shared filtered journal | ~615–695 ms | 741 MB |

Allocation falls slightly while time rises, so this is not extra work:
materializing the filtered journal and its truncated price directives into a
value retained across both reports defeats GHC's fusion and prompt collection.
The general lesson is the most important one here: **sharing a large
intermediate across report passes is not automatically cheaper than recomputing
it, and the difference does not show up in allocation figures.** A cache must
hold compact projected values — `Decimal`, `Set Text`, small strict records —
never an hledger `MultiBalanceReport`, a filtered `Journal`, or anything closing
over one.

### Substituting the periodic total for the strict KPI is an observable change

Deriving the current KPI from the final periodic column is implemented, but only
alongside an application-layer `requireComplete` projection. Substituting the
periodic total directly collapses strict-KPI into lenient-KPI, because
`reportTotals` returns a partial sum plus a `missing` set where
`currentReportValue` returns `Nothing` for any unconvertible commodity.

### Sharing the XIRR grid needs the right anchor

The 24 rates of a timeline come from nested prefixes of the same flows, so one pass per
grid point can serve all of them (`Xirr.xirrsOn`). Discounting every flow to the first
day fails for negative rates: factors on the order of `exp(690)` overflow where the
single solve stays finite. For those rates the running total is instead moved forward to
each flow's day, which keeps every factor at most one. The brackets found that way are
confirmed with the single solve's own NPV before they are refined.

## The 200 ms target and caching

At 50,000 transactions only net worth and cashflow are within 200 ms on a cold request.
Investments take about 500 ms and the account register about as long. What remains is
that the app recomputes immutable history on every request and every journal edit.

Every expensive computation is a left fold over date-sorted entries snapshotted
at period ends, and historical snapshots are immutable under append of both
transactions and price directives. The planned caching design checkpoints those
folds and keys them on a per-period prefix hash chain, so a journal append
recomputes one month instead of hundreds. The full design lives in issue
[#17](https://github.com/nixypanda/hedger/issues/17).

## Operational observability

The caching work wants metrics or structured timings for:

- snapshot reload duration and result;
- derived rebuild duration, revision, and abandoned rebuilds;
- queued, running, cancelled, and failed background jobs;
- cache hits, misses, evictions, and single-flight waiters by report family;
- calculation duration by report stage;
- response revision and whether it was served stale or refreshing;
- worker-pool saturation.

Keep to report family, normalized non-sensitive dimensions, request ID,
revision, and timing.

## Standing rules

1. Measure the component before optimizing it.
2. Force every field of a benchmarked record; a component slower than its parent
   is a measurement bug.
3. Measure the allocation rate before attempting parallelism; these reports are
   allocation-bound.
4. Sharing a large intermediate across passes is not automatically cheaper than
   recomputing it.
5. A serial microbenchmark is not concurrency evidence.
