# AdjustQ optional-input behavior contract

Status: approved behavior implemented in Python; reference for the R handoff.
Updated: 2026-11-28.

Python implementation: [df195d9bd5ca28b6e56acdbaa9cd539211c7e06f](https://github.com/NOAA-NWRFC/nwsrfs-hydro-models/commit/df195d9bd5ca28b6e56acdbaa9cd539211c7e06f),
in `nwsrfs_py/nwsrfs_py/adjustq.py`.

That commit incorporates the timestep-aware numerical changes developed in R,
plus the optional-input refactor and deliberate behavior changes described here.
It is not a claim of exact equivalence with the current R implementation.
Use this document with the Python code when adapting `nwsrfsr/R/adjustq.R`;
Python classes, argument names, caching, and pandas-specific implementation details
need not be copied literally into the R API.

This document and the expanded Python tests were not included in the referenced
commit. Publish this document with the handoff; review and commit the tests
separately before treating them as shared acceptance fixtures.

## Suggested implementation order for R

1. Make sources optional, require at least one, and validate supplied sources.
2. Build one regular grid covering all represented source periods; preserve
   simulation phase, daily-boundary conventions, and missing rows.
3. Format each source independently, without simulation extrapolation.
4. Unify source selection and dispatch gap/daily corrections by source availability.
5. Preserve observed gap endpoints and require usable simulation support; apply
   direct 24-hour daily assignment and complete-day subdaily correction.
6. Finalize output with negative-flow clipping and a warning for remaining gaps.
7. Compare complete timestamp indexes and values on identical synthetic inputs
   before updating historical baselines.

## 1. Inputs and timestep

- `daily_flow`, `inst_flow`, and `nwsrfs_sim` are optional. At least one must be supplied.
- Omission means `None`, not an empty dataset or an observation dataset whose values
  are all NaN. Track availability through the corresponding attributes being `None`.
- Preserve existing path/DataFrame input forms and validation for supplied datasets:
  at least two rows, valid unique increasing timestamps, real nonnegative flows,
  missing observations allowed, and finite simulation values. Daily timestamps
  must be midnight. Optional inputs do not imply relaxing these requirements.
- Preserve supported `dt_hours`: 1, 2, 3, 4, 6, 8, 12, 24. Infer it from regular
  simulation spacing when omitted; require it explicitly without simulation.
- An explicit timestep must match simulation spacing. Do not infer a simulation
  timestep from irregular instantaneous observations.
- Require nonnegative whole-number `blend` and `max_iterations`, rejecting
  booleans and fractions; require finite, nonnegative `error_tol`.
- Preserve naive timestamps without attaching UTC or converting clock times.
  This refactor does not introduce new timezone conversion behavior.

## 2. One output grid

- Every combination produces one ordered regular grid with spacing `dt_hours`.
- The output covers the combined represented periods of all supplied sources,
  not just simulation or daily-observation coverage.
- Bounds depend on timestamps, including timestamps whose observation values are
  NaN. Do not shorten the grid to the first or last usable flow.
- Preserve every grid row. Internal gaps, including gaps between disjoint source
  periods, remain NaN when no source can supply a value.
- Arbitrary instantaneous timestamps cannot all appear literally on a regular
  grid; their values are mapped using the agreed nearest-observation rule.

### Phase and bounds

1. **Approved phase selection (2026-11-27):** use simulation phase when simulation
   is supplied; otherwise set `phase = pd.Timedelta(0)` (a midnight-aligned grid).
   Do not infer phase from instantaneous observations. This applies to daily-only,
   instantaneous-only, and daily-plus-instantaneous inputs. Phase and total output
   coverage are separate decisions. The 15-minute instantaneous snapping tolerance
   remains unchanged, so observations outside that tolerance leave grid values
   unavailable for subsequent fallback or a missing-output warning.
2. Determine each source's represented coverage, take the earliest start and latest
   end, and round outward to this single phase-aligned grid.
3. Daily observations represent calendar days, not merely midnight point samples.
   Their coverage must include the full final daily date.
4. Instantaneous coverage runs from its first to last supplied timestamp. Round
   outward to grid points; this can introduce unavailable boundary samples.
5. **Approved removal of simulation extension (2026-11-27):** simulation supplies
   values only at its original timestamps. Do not add complete-day boundary
   samples or extrapolate its first/last values. Its represented coverage runs
   from its first through its last supplied timestamp, for all timesteps.
   Other sources may extend the shared output grid; simulation contributes NaN
   outside its supplied coverage. Retain observational fallback: eligible
   instantaneous observations and mapped daily means may supply those values.
   If no source supplies a grid point, retain NaN and issue the output-gap warning.

**Approved daily-boundary convention (2026-11-27):** preserve the current
interval-ending convention. For midnight-aligned subdaily grids, each daily mean
supplies values from one timestep after that date's midnight through the following
midnight. For example, January 1 at a six-hour timestep supplies January 1 at
06:00, 12:00, 18:00 and January 2 at 00:00. Do not add an extra initial midnight
sample for daily-only output.

Define the combined range from each source's represented period, rather than its
raw timestamps. Other sources may extend the shared grid earlier or later than
the daily represented period. At 24 hours, retain the existing convention of one
value at each daily observation's calendar date.

**Approved phase-shifted daily mapping (2026-11-27):** when phase is nonzero,
assign each daily mean to the phase-aligned timestamps within that calendar day.
At 24 hours, assign the mean at that date's phase-aligned timestamp. Each daily
record supplies exactly `24 / dt_hours` samples. Phase-zero subdaily expansion
continues to use the interval-ending convention above.

| Timestep | Phase | Samples supplied by the January 1 daily mean |
| --- | --- | --- |
| 6 hours | 0 hours | Jan 1 at 06:00, 12:00, 18:00; Jan 2 at 00:00 |
| 6 hours | 3 hours | Jan 1 at 03:00, 09:00, 15:00, 21:00 |
| 12 hours | 6 hours | Jan 1 at 06:00 and 18:00 |
| 24 hours | 6 hours | Jan 1 at 06:00 |

Determine daily represented bounds after this mapping. For January 1–3 daily
records on a 12-hour grid with a six-hour phase, the daily source contributes
from January 1 at 06:00 through January 3 at 18:00. Do not add another daily
sample by rounding these already aligned bounds outward. Missing dates retain
NaN, and daily values remain unavailable outside their represented coverage;
other sources may supply values there. This mapping agrees with calendar-day
arithmetic correction on nonzero-phase grids.

## 3. Source formatting

Each formatter receives its own source and the shared grid. Source availability
must not silently change the formatter's rules. Formatting preserves original
inputs and produces aligned Series; an absent source contributes no values.

- Daily: expand observed daily means using the approved boundary convention.
  Reindex missing dates as NaN; never forward-fill across absent daily dates.
- Instantaneous: select the nearest observation within 15 minutes, inclusive;
  ties favor the earlier timestamp. Select first, then reject missing or zero
  flow as unavailable. Do not substitute a farther positive observation.
  Missing, duplicate, and unsorted timestamps remain input errors.
- Simulation: reindex supplied values onto the shared grid without extending or
  extrapolating them. Leave NaN outside the original simulation coverage.

## 4. Flow selection and adjustment

**Approved precedence (2026-11-27):** preserve instantaneous or gap-adjusted flow where usable,
then use available simulation, then expanded daily means for remaining unavailable
values. Apply daily correction afterward. This preserves simulation shape where
available, while daily observations define correction targets. Output coverage
must not be confused with flow-value precedence.

The sequence is: use instantaneous observations; fill eligible gaps with adjusted
simulation; fill remaining unavailable values with unadjusted simulation; then
fill remaining unavailable values with expanded daily means. Apply daily
correction only after this selection sequence. Initial instantaneous precedence
does not freeze those values: daily correction may rescale them.

For example, at a 24-hour timestep with instantaneous flow of 120 cfs, simulation
of 90 cfs, and an observed daily mean of 100 cfs, initial selection chooses 120
cfs. Enabled daily correction directly assigns 100 cfs. With `max_iterations=0`
or a missing daily observation, the selected 120 cfs remains unchanged.

| Supplied sources | Calculation |
| --- | --- |
| Daily | Format daily means; no gap or daily correction |
| Instantaneous | Snap observations; no invented interpolation between them |
| Simulation | Format simulation; no observation-based correction |
| Daily + instantaneous | Combine observations, then daily correction |
| Daily + simulation | Simulation shape with daily fallback outside its coverage, then daily correction |
| Instantaneous + simulation | Gap adjustment, then remaining simulation fallback |
| All three | Gap adjustment, simulation/daily fallback, then daily correction |

- Invoke gap adjustment only when both instantaneous and simulation inputs exist.
  Their presence does not guarantee overlapping coverage: a correction needs
  usable simulation support. Do not erase valid observations outside simulation.
  Small-gap interpolation requires simulation at both observed endpoints; if
  either is unavailable, skip interpolation and use ordinary source fallback.
  Large-gap blending can use either supported endpoint independently. Blend
  windows update only interior timestamps with simulation support, never the
  observed endpoints. Retain back-before-front weighting where windows overlap.
- Retain timestep-based blend lengths, nonfinite-ratio safeguards, chronological
  processing, and back-before-front blending. `blend=0` disables blending.
  Gap length counts intervals between observed endpoints. Short gaps have
  length less than `blend`; all others use the large-gap routine. Interpolate
  endpoint ratios linearly unless difference interpolation is requested, either
  ratio is nonfinite, their absolute difference exceeds 2, or either exceeds 5.
  Blend weights decline linearly from 1 at an endpoint to 0 at `blend` intervals
  away. Front-window values win where the two windows overlap. With `blend=0`,
  leave all gaps for ordinary source fallback.
- Invoke daily correction only when daily input and another source are supplied.
  Match observations by date, and skip unavailable daily targets.
- Preserve weighted midnight-boundary correction and arithmetic correction of
  complete phase-shifted days. Subdaily correction requires complete, usable
  daily coverage: all required samples must be present and their calculated mean
  must be finite and positive. Observational fallback can complete boundary days;
  otherwise those days cannot supply correction ratios. Do not manufacture
  boundary simulation values to make a day complete. Shared midnight samples can
  still receive an available adjacent day's ratio, and iterative effects may
  propagate into neighboring days.
- At 24 hours, directly assign available daily observations, retaining fallback
  values where observations are absent.
- `max_iterations=0` disables daily correction, including direct 24-hour assignment.
  It does not disable daily formatting or daily fallback.

For subdaily correction, let `k = 24 / dt_hours`. Midnight-aligned days use
`k + 1` samples: half-weight both midnight endpoints, full-weight the interiors,
and divide by `k`. Apply the day's observed/calculated ratio to its interior
samples; at midnight, average the available adjacent-day ratios. Detect exact
midnight, not merely hour zero. Grids without midnight use arithmetic means of
the `k` samples within each complete calendar date. For each pass, measure
`abs(calculated - observed) / calculated` before applying ratios, then stop if
the maximum eligible error meets `error_tol`. Stop also when no eligible days
remain or the iteration limit is reached. Final clipping follows correction.

## 5. Final output

- Keep the common grid intact; clip negative calculated values to zero, preserving NaN.
- Issue one UserWarning per calculation when output contains NaN, reporting the
  number of missing timesteps. The message must not assume simulation is absent:
  supplied simulation can cover only part of the combined period.
- Cache the resulting Series. Reading the cached property does not recalculate
  or repeat the warning. Preserve existing output naming conventions.
- Consolidate calculation in `adjustq_calc()` and delegate `.adjustq` to it.
  **Approved compatibility measure (2026-11-27):** retain `inst_mean_q_merge()`
  as a thin forwarding wrapper, without a second implementation. Each explicit
  call emits a `DeprecationWarning` with `stacklevel=2`, directing callers to
  `.adjustq` or `adjustq_calc()`, then returns `self.adjustq_calc()`.
  The wrapper supports the same input combinations as the unified calculation.
  Normal `.adjustq` access must not route through the deprecated wrapper.
  Python may hide DeprecationWarning under its default warning filters; tests
  should explicitly capture it. No removal version has been selected.

## 6. Acceptance examples

These illustrate coverage requirements using the approved daily-boundary
convention and approved phase-shifted daily mapping.

- Daily data cover Jan 1–3; simulation covers Jan 2 only: output includes all
  three daily periods. Simulation does not restrict the range or extend its values
  indefinitely into the other periods.
- Instantaneous data extend before and after simulation: retain the surrounding
  grid and usable observations. Unsupported intervening values remain NaN.
- Daily data cover Jan 1 and Jan 3 with Jan 2 absent: retain Jan 2's grid points;
  use instantaneous/simulated values if available, otherwise retain NaN and warn.
- Instantaneous-only data at 03:00 and 09:00 with `dt_hours=6`: under the approved
  midnight phase, neither observation is within 15 minutes of a grid point.
  Output therefore contains NaN and warns. Inferring instantaneous phase would
  be a separate design change, not an implicit fallback.
- A 12-hour simulation at 06:00/18:00 defines that phase for the entire union,
  even where only daily or instantaneous observations contribute values.

## 7. R handoff and acceptance

The R handoff should include this reviewed contract, source-specific coverage
examples, and shared input/expected-output fixtures. R parity is judged against
approved shared behavior, not against every result of the existing R implementation.

Changes for R to adopt include optional sources, unified union coverage and routing,
strict observation timestamp validation, removal of simulation edge extension,
explicit timestep without simulation,
retained NaN grid points and warnings, direct 24-hour daily assignment, exact
midnight detection, and correction of complete phase-shifted days even when other
days are incomplete. Python paths, classes, and attribute names are API choices.

Acceptance tests cover all seven combinations and eight timesteps; differing and
disjoint source ranges; phase shifts; boundary snapping; absent daily dates;
all-NaN observations; zero flows; `blend=0`; `max_iterations=0`; complete-day
correction; warning behavior; and unchanged inputs. Update historical baselines
only after expected behavior changes have been reviewed.

All identified behavior decisions are approved. Record any additional decisions
here as individual implementation steps are reviewed.


## Implementation and verification status

Python now uses `_build_output_grid()`, three source formatters, and one
`adjustq_calc()` path. Gap correction requires instantaneous observations and
simulation; daily correction requires daily observations and another source.
`inst_mean_q_merge()` remains a deprecated compatibility wrapper.

The local expanded AdjustQ suite passed 551 tests during implementation. Those
test changes are separate from the referenced commit and do not establish R/Python
parity. Historical baseline files have not been regenerated. Cross-language
acceptance must compare the complete output index as well as values, including
missingness; an inner join alone can conceal extra or missing timestamps.
