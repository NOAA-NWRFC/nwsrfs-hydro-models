# AdjustQ Implementation Reference

Status: approved shared behavior for Python (`nwsrfspy`) and R (`nwsrfsr`).
Updated: 2026-11-29.

Python reference implementation:
[df195d9bd5ca28b6e56acdbaa9cd539211c7e06f](https://github.com/NOAA-NWRFC/nwsrfs-hydro-models/commit/df195d9bd5ca28b6e56acdbaa9cd539211c7e06f)
in `nwsrfs_py/nwsrfs_py/adjustq.py`.

`AdjustQ` combines up to three discharge time series into one evenly spaced
upstream flow series (in cfs):

1. **Daily mean observed flow** (`daily_flow`)
2. **Instantaneous observed gauge flow** (`inst_flow`)
3. **Model-simulated flow** (`nwsrfs_sim` in Python, `sim` in R)

Python and R can keep their own language-idiomatic APIs (argument names,
classes, CSV/DataFrame/`nwsrfs_run` loaders, caching), as long as they match
the observable behavior described below: identical output timestamps, missing
(`NaN`/`NA`) positions, flow values, validation errors, and missing-data
warnings.

## Implementation checklist

1. Make all three flow inputs optional, require at least one, and validate
   every supplied input.
2. Build one evenly spaced output timestamp axis covering the full time span
   of all supplied inputs, preserving simulation time-of-day alignment,
   daily-boundary conventions, and missing rows.
3. Map each supplied flow input independently onto that output time axis,
   without extrapolating simulation values beyond the simulation's dates.
4. Assemble the flow series in priority order (instantaneous observations,
   gap-filled simulation, unadjusted simulation, daily mean fallback) and run
   gap-filling and daily volume matching only when the required inputs exist.
5. Keep observed gap endpoints untouched and require valid simulated flow
   before applying gap interpolation or blending; apply direct daily
   assignment at 24-hour timesteps and complete-day volume matching at
   subdaily timesteps.
6. Clip negative flows to zero (leaving missing values missing) and issue one
   warning if any missing timesteps remain.
7. Verify exact timestamp, missing-value, and numeric parity between Python
   and R on identical synthetic test cases before regenerating historical
   NRKW1 baseline files.

## 1. Inputs, options, and timestep rules

- **Optional flow inputs:** `daily_flow`, `inst_flow`, and simulated flow are
  all optional, and at least one must be supplied. All seven non-empty
  combinations are supported.
- **Omitted vs. empty or all-missing:** Omitting an input means passing
  `None` (Python) or `NULL` (R), not an empty table or an observation table
  whose flow values are all missing.
- **Per-input validation:** Every supplied flow input must have:
  - at least two rows,
  - valid, unique, strictly increasing timestamps (no missing, duplicate, or
    out-of-order timestamps),
  - real, non-negative flow values (reject booleans, non-numeric, complex,
    infinite, and negative flows).
  - Missing flow values (`NaN`/`NA`) are allowed in observations (`daily_flow`
    and `inst_flow`), while simulated flow must be finite at every row.
  - Daily observation timestamps must fall on calendar dates / midnight
    (`00:00:00`).
  - All supplied inputs must share the same timezone convention. Preserve
    naive timestamps without attaching UTC or shifting clock times.
- **Supported timesteps (`dt_hours`):** Whole-hour divisors of a day:
  `1`, `2`, `3`, `4`, `6`, `8`, `12`, or `24` hours.
  - When simulation is supplied and `dt_hours` is omitted, infer `dt_hours`
    from the simulation's spacing and require every consecutive step to equal
    `dt_hours`.
  - When both simulation and `dt_hours` are supplied, verify that every
    simulation interval equals `dt_hours`.
  - When simulation is omitted, `dt_hours` must be passed explicitly; do not
    default to 6 hours or infer a timestep from irregular instantaneous
    readings.
- **Tuning options:**
  - `blend` and `max_iterations` must be non-negative whole numbers (reject
    booleans and fractions such as `2.5`).
  - `error_tol` must be a finite, non-negative real number (e.g., `0.01` = 1%).
  - `interp_type` must be `"ratio"` or `"difference"`.

## 2. Shared output time axis

Every input combination produces one evenly spaced output timestamp vector with
step size `dt_hours`.

### Alignment (time-of-day offset) and span

1. **Time-of-day alignment (approved 2026-11-27):** If simulation is supplied,
   the output timestamps keep the simulation's time-of-day offset within
   `dt_hours` (for example, a 12-hour simulation at `06:00` and `18:00` keeps
   a 6-hour offset from midnight). Without simulation, the output aligns to
   midnight (`offset = 0`). Never infer the offset from instantaneous
   observations.
2. **Union span across all supplied inputs:** Determine the time span covered
   by each supplied input, take the earliest start and latest end across all
   of them, and round outward to the nearest aligned output timestamps.
   - Use the supplied timestamps even if their flow values are missing
     (`NaN`/`NA`); do not shrink the output to the first or last non-missing
     flow.
   - Never drop rows from the output. Any internal or boundary gap where no
     input provides a value stays `NaN`/`NA`.
3. **Daily observation span and mapping (approved 2026-11-27):** Daily
   observations represent complete calendar days, not point samples at
   midnight.
   - **Subdaily, midnight-aligned (`dt_hours < 24`, `offset = 0`):** Keep the
     interval-ending convention. Each daily mean covers the timestamps from
     one timestep after that day's midnight through the following midnight
     (for 6-hour output, Jan 1 supplies `Jan 1 06:00, 12:00, 18:00` and
     `Jan 2 00:00`). The represented span runs from `first_date + dt_hours`
     through `last_date + 1 day`, so the final daily record covers its full
     day without adding an extra initial midnight before the first day.
   - **Subdaily, shifted off midnight (`dt_hours < 24`, `offset > 0`):** Each
     daily mean maps to the aligned timestamps inside that calendar day
     (`24 / dt_hours` points per day). The span runs from
     `first_date + offset` through `last_date + 1 day - dt_hours + offset`.
   - **24-hour timestep (`dt_hours = 24`):** Each daily mean maps to the
     single aligned timestamp on that calendar date (`first_date + offset`
     through `last_date + offset`).

| Timestep | Alignment offset | Timestamps supplied by the January 1 daily mean |
| --- | --- | --- |
| 6 hours | 0 hours (midnight) | Jan 1 at 06:00, 12:00, 18:00; Jan 2 at 00:00 |
| 6 hours | 3 hours | Jan 1 at 03:00, 09:00, 15:00, 21:00 |
| 12 hours | 6 hours | Jan 1 at 06:00 and 18:00 |
| 24 hours | 6 hours | Jan 1 at 06:00 |

4. **Instantaneous observation span:** Runs from the first to last supplied
   instantaneous timestamp, rounded outward to the aligned output time axis.
   Irregular readings cannot all land directly on the regular output axis and
   are snapped using the 15-minute rule in Section 3; rounding outward can
   introduce missing boundary points if the nearest reading is more than
   15 minutes away.
5. **Simulation span — no edge extrapolation (approved 2026-11-27):**
   Simulation covers only its own first through last timestamp. Do not pad
   simulation out to complete days or carry its first/last value past its
   actual dates. Other inputs may extend the output time axis beyond the
   simulation; simulation is simply `NaN`/`NA` outside its own dates, where
   observations can still fill in.

## 3. Mapping each flow input onto the output time axis

Map each supplied input independently onto the shared output timestamps without
mutating the caller's inputs. An omitted input contributes all `NaN`/`NA`.

- **Daily mean observations:** Look up each output timestamp's assigned
  calendar date using the convention in Section 2 (for subdaily
  midnight-aligned output, exact `00:00:00` uses the previous day's mean;
  all other subdaily and 24-hour timestamps use their own calendar date).
  Absent dates and dates outside the daily record stay `NaN`/`NA` — never
  forward-fill across missing days.
- **Instantaneous observations:** For each output timestamp, find the nearest
  supplied instantaneous observation within **15 minutes inclusive** (ties
  favor the earlier observation). Inspect that nearest reading first; if its
  flow is missing (`NaN`/`NA`) or zero (`0`), treat the output step as
  unavailable (`NaN`/`NA`) rather than reaching for a farther positive
  reading.
- **Simulation:** Match simulated values by exact timestamp only. Output
  timestamps outside the simulation's dates stay `NaN`/`NA`.

## 4. Flow priority, gap filling, and daily volume matching

### Flow selection priority (approved 2026-11-27)

Assemble the time series in one unified path using this priority order:

1. Snapped instantaneous gauge observations (where positive and within 15 min)
2. Gap-filled simulation (only when both `inst_flow` and simulation are
   supplied, and `blend > 0`)
3. Unadjusted simulation (where still missing)
4. Expanded daily mean observations (where still missing)

Apply daily volume matching **after** this assembly step. Selecting an
instantaneous observation first does not lock it against later daily volume
rescaling.

For example, at `dt_hours = 24` with instantaneous flow = 120 cfs, simulation =
90 cfs, and observed daily mean = 100 cfs: initial selection picks 120 cfs, and
then enabled daily matching directly assigns 100 cfs. If `max_iterations = 0`
or the daily observation is missing, the selected 120 cfs stays unchanged.

| Supplied flow inputs | Processing performed |
| --- | --- |
| Daily only | Map daily means onto the output axis; no gap filling or daily matching |
| Instantaneous only | Snap gauge readings within 15 min; no invented interpolation between readings |
| Simulation only | Place simulation on the output axis; no observation-based adjustments |
| Daily + instantaneous | Combine snapped gauge readings with daily fallback, then daily volume matching |
| Daily + simulation | Use simulation shape with daily fallback outside sim dates, then daily volume matching |
| Instantaneous + simulation | Fill gauge gaps using simulation, fill remaining missing steps with simulation |
| All three | Fill gauge gaps using simulation, apply sim then daily fallback, then daily volume matching |

### Gap filling (requires both instantaneous obs and simulation)

Identify gaps between consecutive valid snapped instantaneous observations,
measuring gap length in timestep intervals between the two observed endpoints.
Process gaps in chronological order:

- **`blend = 0`:** Skip all gap filling; leave missing steps for ordinary
  simulation/daily fallback.
- **Short gaps (`gap_length < blend`):**
  - Require non-missing simulated flow across the entire span from the start
    observed endpoint through the end observed endpoint. If any simulated value
    in that span is missing, skip the gap and let ordinary fallback handle it.
  - Linearly interpolate endpoint `obs / sim` ratios across the gap unless
    `interp_type == "difference"`, either endpoint ratio is non-finite (e.g.,
    simulated flow is zero), `abs(start_ratio - end_ratio) > 2`, or
    `max(start_ratio, end_ratio) > 5`; in any of those cases, linearly
    interpolate endpoint `obs - sim` differences instead.
  - Write adjusted values **only to the interior missing timestamps**,
    leaving both observed endpoints untouched.
- **Large gaps (`gap_length >= blend`):**
  - Blend simulated flow toward each observed endpoint over up to `blend`
    timesteps using linearly decaying weights `1 - distance_in_steps / blend`
    applied to `obs - sim` at that endpoint.
  - Each endpoint is handled independently: if one endpoint has simulated flow
    and the other does not, the supported end still blends.
  - Apply the **back window before the front window** so the front window wins
    where the two windows overlap (when `gap_length < 2 * blend`).
  - Update **only interior timestamps where simulated flow is present**, never
    the observed endpoints (even when `gap_length == blend`).

### Daily volume matching (requires daily obs + at least one other input)

- **`max_iterations = 0`:** Skip all daily volume matching (including direct
  24-hour assignment), while keeping daily fallback from the assembly step.
- **24-hour timestep (`dt_hours = 24`):** Directly assign available observed
  daily means by calendar date (even if the assembled flow was zero or
  missing), keeping fallback values where daily observations are missing.
- **Subdaily timesteps (`dt_hours < 24`):** Let `k = 24 / dt_hours`.
  - **Midnight-aligned grids** (detected by exact `00:00:00` timestamps, not
    merely `hour == 0`): Each complete calendar day uses `k + 1` consecutive
    samples starting at that day's midnight and ending at the next day's
    midnight. Compute the trapezoidal daily mean with half weight on both
    midnights and full weight on the `k - 1` interior samples, divided by `k`.
    Apply each eligible day's `observed / calculated` ratio to its interior
    samples, and at each midnight average the available adjacent-day ratios
    (using whichever single adjacent ratio exists at boundaries or next to an
    ineligible day).
  - **Shifted grids without midnight:** Each complete calendar day has `k`
    samples within that calendar date; compute the unweighted arithmetic mean
    and apply the day's `observed / calculated` ratio to all `k` samples.
    Complete days are still adjusted even if other days are incomplete.
  - **Day eligibility:** A day is eligible only when all of its required
    samples are present (no `NaN`/`NA`), its calculated daily mean is finite
    and strictly positive (`> 0`), and its observed daily mean is present.
    Never manufacture edge simulation values to make a boundary day complete.
    (A shared midnight next to an ineligible day can still receive the
    adjacent eligible day's ratio, and iterative passes may propagate small
    adjustments across adjacent midnights.)
  - **Stopping rule:** On each pass (up to `max_iterations`), compute
    `max(abs(calculated - observed) / calculated)` across eligible days before
    applying that pass's ratios, apply the ratios, and stop if no eligible days
    remain or that pass's max error is `<= error_tol`.

## 5. Final output, warnings, and compatibility

- Keep every row of the shared output time axis intact.
- Clip negative calculated values to `0`, keeping `NaN`/`NA` unchanged.
- Emit **one warning per calculation** when the output contains missing values,
  reporting the number of missing timesteps. Do not assume simulation was
  omitted (simulation may simply cover only part of the output span).
- **Python API notes:**
  - Cache the output Series (`AdjustQ_Inst` on index `datetime_local_tz`) so
    repeated `.adjustq` reads neither recalculate nor repeat the warning.
  - Consolidate calculation in `adjustq_calc()`. Retain
    `inst_mean_q_merge()` as a thin deprecated wrapper (approved 2026-11-27)
    emitting `DeprecationWarning` (`stacklevel=2`) and forwarding directly to
    `self.adjustq_calc()`. Normal `.adjustq` access must not call the
    deprecated wrapper.
- **R API notes:**
  - `adjustq(daily_flow = NULL, inst_flow = NULL, sim = NULL, ...)` returns a
    `data.frame` with columns `datetime` (`POSIXct`) and `flow_cfs` (`numeric`).
  - `sim` continues to accept either a flow `data.frame` or an `"nwsrfs_run"`
    object.
  - Flow `data.frame` inputs accept either the traditional
    `year`/`month`/`day` (`+ hour` for subdaily) columns or a `date` (`Date`) /
    `datetime` (`POSIXct`) column alongside `flow_cfs` so sub-hourly
    instantaneous gauge readings and arbitrary clock offsets work natively.

## 6. Worked test scenarios (cross-language acceptance cases)

Use these concrete scenarios to verify identical timestamps, missing-value
positions, and flow values between Python and R:

- **Partial simulation overlap:** Daily obs cover Jan 1–3; simulation covers
  Jan 2 only. Output spans all three daily periods; simulation is not extended
  into Jan 1 or Jan 3 (which fall back to daily means).
- **Instantaneous extending past simulation:** Valid gauge readings before and
  after the simulation are retained; intervening steps with neither gauge nor
  simulation stay `NaN`/`NA` and trigger one warning.
- **Missing day in daily obs:** Daily obs contain Jan 1 and Jan 3 with Jan 2
  omitted. Jan 2's output timestamps stay in the output; instantaneous or
  simulated values fill them if available, otherwise they stay `NaN`/`NA` and
  warn.
- **Off-grid instantaneous-only readings:** Instantaneous-only readings at
  `03:00` and `09:00` with `dt_hours = 6`. Without simulation, the output axis
  aligns to midnight (`00:00, 06:00, 12:00`), so neither reading is within
  15 minutes of an output timestamp; output is all `NaN`/`NA` and warns.
- **Shifted simulation alignment:** A 12-hour simulation at `06:00`/`18:00`
  sets that alignment for the entire union output, including dates where only
  daily or instantaneous observations supply flow.
- **Full matrix:** All 7 source combinations × all 8 timesteps (`1, 2, 3, 4, 6,
  8, 12, 24` h); differing and disjoint date ranges; alignment shifts; 15-min
  boundary snapping and ties; zero instantaneous and zero daily flows; all-NaN
  observation tables; `blend = 0`; `gap_length == blend`; `max_iterations = 0`;
  complete-day matching alongside incomplete days; warning behavior; and
  non-mutation of caller inputs.

Update historical NRKW1 baseline files only after cross-language parity on
complete timestamp indexes, missingness, and values is verified.

## Implementation and verification status

- **Python (`nwsrfspy`):** Implemented in `nwsrfs_py/nwsrfs_py/adjustq.py`
  (`_build_output_grid()`, three independent input mappers, unified
  `adjustq_calc()`, deprecated `inst_mean_q_merge()` wrapper). Local expanded
  Python tests passed 551 checks during implementation; those tests and
  regenerated NRKW1 baselines are tracked separately from commit `df195d9`.
- **R (`nwsrfsr`):** Implemented in `nwsrfsr/R/adjustq.R` with unit tests in
  `nwsrfsr/tests/testthat/test-adjustq.R` and live R-vs-Python cross-package
  parity checks in `dev/test-cross-package.R`.
