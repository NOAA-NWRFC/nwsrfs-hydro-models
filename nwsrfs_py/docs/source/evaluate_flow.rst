Evaluate simulated streamflow
=============================

Use ``Metric`` to compare aligned observed and simulated streamflow:

.. code-block:: python

   from nwsrfs_py.performance import Metric

   fit = Metric(observed=[1, 2, 4, 8], simulated=[1.1, 1.8, 4.5, 7])
   print(fit.nse())
   print(fit.kge(method="2012"))
   print(fit.gof())  # pandas Series; use .to_frame() for a DataFrame

Inputs are paired by position, including pandas Series. Align timestamps first.
Pairs containing a missing value are always removed. Undefined metrics return NaN; infinite
inputs are rejected. No time aggregation or flow-unit conversion is performed.

Metric method names use snake_case, such as ``ub_rmse``, ``r_sd``,
``ws_nse``, and ``kge_lf``. The constructor takes observations first;
keyword arguments help avoid reversing the series. Use ``weight`` to configure
the weighting in ``ws_nse``. The summary uses conventional metric labels.

See :doc:`performance` for individual metric definitions and options.

Metric conventions
------------------

``pbias()`` uses ``100 * sum(simulated - observed) / sum(observed)``.
For positive total observed flow, positive PBIAS means net overprediction and
negative PBIAS means net underprediction. This follows hydroGOF; Moriasi et al.
(2007) use the opposite sign. Absolute PBIAS magnitudes are the same under
either convention.

``rsr()`` divides RMSE by the observed **sample** standard deviation
(``ddof=1``). With ``n`` valid pairs, this equals
``sqrt((n - 1) / n * (1 - NSE))`` when defined. Moriasi et al. (2007,
equation 3) instead use ``sqrt(1 - NSE)``. Our hydroGOF-compatible value is
smaller by ``sqrt((n - 1) / n)``. Account for this normalization difference
when applying their RSR performance thresholds, particularly to small groups.

``kge_km()`` substitutes knowable-moment dispersion for sample standard
deviation. The 2009 variant uses dispersion ratios; the 2012 variant uses
ratios of dispersion divided by the corresponding mean. Both use mean ratios
for bias. The 2021 variant uses dispersion ratios and divides the mean
difference by observed dispersion. Pearson correlation is retained throughout.

Grouped evaluation
------------------

``Evaluation`` composes ``Groupings`` with ``Metric``. Supply a DataFrame with a
unique DatetimeIndex and select metric methods by their snake_case names.

The default metrics are ``("pbias", "nse", "r2", "kge")``, in that order.

.. code-block:: python

   from nwsrfs_py.performance import Evaluation

   import pandas as pd

   data = pd.DataFrame(
       {"flow_cfs": [1., 2., 4., 8.], "sim_flow_cfs": [1.1, 1.8, 4.5, 7.]},
       index=pd.date_range("2025-10-01", periods=4),
   )
   evaluation = Evaluation(data, observed="flow_cfs", simulated="sim_flow_cfs")
   results = evaluation.evaluate(
       grouping="water_year",
       metrics=["nse", "kge"],
   )
   print(results)              # n, mean_observed, mean_simulated, nse, kge
   print(results["nse"])       # Series across water years
   print(results.loc[2026, "nse"])

   seasonal = evaluation.evaluate(
       grouping="rolling", metrics=["nse", "kge"], window_days=15,
       metric_options={"kge": {"method": "2012"}},
   )

Every call returns a DataFrame, including calls selecting one metric. ``n`` is
the number of valid observation–simulation pairs. All groupings except
``flow_quantile`` also include ``mean_observed`` and ``mean_simulated`` in the
input flow units. Both means use the same valid pairs as the metrics; they are
NaN when no valid pairs remain. Water years use the ending
year (WY2026 runs October 2025–September 2026), including partial years.
``period_of_record`` returns one row labeled ``all``. ``month`` pools across
years in October–September order. ``month_day`` pools each calendar date starting 
in October through September.

Paired summaries and monthly climatology
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

``paired_summary("month")`` returns one row for each actual calendar month
from the first through the last evaluation timestamp, indexed by month start.
``paired_summary("water_year")`` uses the ending water year. Gaps between
periods remain visible. Each row reports the number of complete pairs
(``n``), the number expected for the full period (``n_expected``), and
their ratio (``coverage``). Both discharge means use the same valid pairs.
The threshold defaults to ``min_coverage=1.0``. Periods below it and periods
with no valid pairs have missing means and bias, with counts retained.

Coverage uses the evaluation's sampling grid, including missing timestamps,
partial record boundaries, and leap days. The summaries use the aligned
daily means or instantaneous samples already present in the evaluation.
Daily run evaluations use a one-day interval. For other inputs, the methods
use the fixed index frequency or infer the smallest spacing. Pass
``timestep="6h"`` or ``timestep="1D"`` when gaps obscure the native interval
or a single sample has no frequency. Whole-day grids follow local calendar
time. Other intervals are measured in elapsed time within local calendar
boundaries.

``monthly_climatology()`` gives equal weight to each actual monthly mean that
passes coverage, then returns twelve rows in October–September order. The
``n`` and ``n_expected`` counts cover all actual months in each group.
``n_used`` counts valid pairs in eligible months only. ``n_periods`` and
``n_periods_expected`` count eligible and total actual months. This weighting
can differ from ``evaluate(grouping="month")``, which pools original matched
records from the same calendar month across years.

Both methods compute ``pbias`` as ``100 * (mean_simulated - mean_observed)
/ mean_observed`` from the returned means. A zero observed mean gives NaN.
Discharge means keep input units. The frame's ``attrs["units"]`` records cfs
for run-based evaluations and ``None`` for flow columns from a directly
constructed evaluation, even when the input column names contain units.

.. code-block:: python

   monthly = evaluation.paired_summary("month", min_coverage=0.9)
   annual = evaluation.paired_summary("water_year", min_coverage=0.9)
   typical_month = evaluation.monthly_climatology(min_coverage=0.9)

   from nwsrfs_py.performance import Metric

   annual_nse = Metric(annual["mean_observed"], annual["mean_simulated"]).nse()

The last line computes NSE across eligible annual means. In contrast,
``evaluate(grouping="water_year", metrics="nse")`` computes one NSE per water
year using its original matched records.

Cumulative discharge volume and error
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

``Evaluation.cumulative_volume()`` integrates observed and simulated discharge
over the same complete days. It reports daily and cumulative volumes together
with their signed error (simulation minus observation). Positive error indicates
that the simulation produced more volume over the comparison period.

Evaluations created from a run use the temporal meaning and cfs units of
their existing aligned pairs. For directly constructed evaluations, supply
``flow_semantics="daily_mean"`` or ``flow_semantics="instantaneous"`` and
``flow_unit="cfs"`` or ``flow_unit="cms"``. The output unit defaults to
``"cfs-days"``; ``volume_unit="acre-ft"`` and ``volume_unit="m3"`` are
also supported.

Daily mean rates are multiplied by the elapsed length of each local calendar
day. Subdaily instantaneous rates use the same daily-mean convention as
AdjustQ, including half weights for midnight endpoints on midnight-aligned
grids. Shifted subdaily grids use complete days of equally weighted samples.
Use a timezone without clock changes in the instantaneous record. For
24-hour instantaneous samples, two consecutive midnight endpoints define
a trapezoidal daily volume. Pass ``timestep="6h"`` if gaps obscure the
native instantaneous interval.

The result uses day-start timestamps named ``date``. Each cumulative value
includes the volume of the entire day at its label. Columns ``n``,
``n_expected``, and ``coverage`` describe matched samples in each window.
Midnight endpoints count as samples even though their integration weights are
one half. Timestamp-incomplete days at the edges of an instantaneous record
are outside the represented period. On a missing day, both daily volumes
and all cumulative columns are NaN. The next complete day resumes from the
last valid total. For example, daily errors of +2, NaN, and +3 yield running
errors of +2, NaN, and +5. Those totals cover only eligible paired days in
the selection. The missing day's contribution remains unknown.

.. code-block:: python

   volumes = evaluation.cumulative_volume(
       time_slice=slice("2025-10-01", "2025-10-03"),
       flow_semantics="daily_mean", flow_unit="cfs", volume_unit="acre-ft",
   )
   daily = volumes[["observed_volume", "simulated_volume", "volume_error"]]
   totals = volumes[["cumulative_observed", "cumulative_simulated", "cumulative_error"]]

The date slice selects daily labels and starts a new accumulation.
Daily windows are formed before selecting dates, so a sample immediately
after the last selected day can still complete that day. Column units are
available in ``volumes.attrs["units"]``.

See :ref:`evaluation-performance-plots` for the monthly, annual, and cumulative
plots that use these analysis results.

Date-slice evaluation
~~~~~~~~~~~~~~~~~~~~~

Use ``date_slice=(start, end)`` with ``MM-DD`` strings to select a recurring
season. Combine it with ``period_of_record`` to calculate metrics from all
selected pairs across years, or ``water_year`` for a separate result each year:

.. code-block:: python

   # April 1 through September 30, pooled across the entire record.
   apr_sep = evaluation.evaluate(
       grouping="period_of_record", metrics=["nse", "kge"],
       date_slice=("04-01", "09-30"),
   )

   # The same season, evaluated separately within each water year.
   apr_sep_by_year = evaluation.evaluate(
       grouping="water_year", metrics=["nse", "kge"],
       date_slice=("04-01", "09-30"),
   )

   # Seasons can wrap across December–January.
   nov_mar_by_year = evaluation.evaluate(
       grouping="water_year", date_slice=("11-01", "03-31"),
   )

Both boundary dates include all times of day in the index's timezone. Equal
bounds select one calendar day per year; February 29 is supported in leap years.
These are recurring month/day bounds, not absolute datetimes. To limit the
overall period as well, construct ``Evaluation`` from a date-filtered DataFrame.

Water years retain their October–September boundaries and ending-year labels.
A slice crossing September–October is split between the corresponding water
years. Every water year present in the original data retains a row, even if
no records match the slice; empty groups have ``n=0`` and NaN means and metrics.
Partial seasons are retained. The pooled result is calculated from all selected
raw pairs, not from averages of annual metrics.

The same option is available directly on
``Groupings(data).groups("water_year", date_slice=("04-01", "09-30"))``.
It is supported only with ``period_of_record`` and ``water_year``. Persistence
(``cp``) is unavailable whenever ``date_slice`` is supplied, since selected
periods may be discontinuous. Omitting ``date_slice`` preserves the full-record
behavior.

Evaluating a simulation run
~~~~~~~~~~~~~~~~~~~~~~~~~~~

Create an evaluator directly from a ``NwsrfsRun``:

.. code-block:: python

   from nwsrfs_py.simulation import NwsrfsRun
   from nwsrfs_py.performance import Evaluation

   run = NwsrfsRun.load_example("NRKW1")
   evaluation = run.evaluation(observations="daily_flow")
   results = evaluation.evaluate(grouping="water_year", metrics=["nse", "kge"])
   pairs = evaluation.data  # Only observed and simulated columns, including NaNs.

   # Equivalent explicit constructor:
   evaluation = Evaluation.from_run(run, observations="daily_flow")

   instantaneous = run.evaluation(observations="inst_flow", tolerance="15min")
   adjusted = run.evaluation(
       observations="adjustq",
       adjustq_options={"interp_type": "difference", "tolerance": "20min"},
   )

``daily_flow`` converts simulated flow to daily means and matches daily observations
by date, using only complete daily simulation windows. For subdaily simulations
with midnight samples, both midnight endpoints receive half weight and interior
samples receive full weight. For grids without midnight samples, complete calendar
days use arithmetic means. At a 24-hour timestep, each value is used directly.
``inst_flow`` matches the nearest raw
observation within the tolerance of each simulation timestamp; exact tolerance
boundaries are included, ties favor the earlier observation, and zero flows are
retained. A nearest observation that is missing remains NaN rather than being
replaced with a farther observation.

``adjustq`` calls ``run.adjustq(include_sim=False)`` and aligns its output exactly
to simulation timestamps. Simulation can never be enabled in this observation
target. AdjustQ keeps its own processing rules, including excluding zero
instantaneous observations. The simulation index is passed as an explicit
output grid, so regular grids offset from midnight are supported. AdjustQ infers
the timestep from that grid; simulated flow values are never passed. Source-selection flags such as
``include_daily_flow=False`` can be supplied in ``adjustq_options``.

All paths retain the simulation grid (the complete daily grid for daily
evaluation). Missing observations remain NaN, and group counts reflect valid
pairs only. Sources must have unique, increasing, nonmissing timestamps and
compatible timezones. No extrapolation is performed during alignment.

The evaluator is a snapshot: create a new one after changing model parameters
or flow inputs. ``evaluation.data`` returns a copy so inspecting or editing it
does not change subsequent evaluations. For directly constructed evaluators,
it returns only the two selected columns under their original names.

Use ``evaluation.plot.scatter()`` to inspect matched pairs or compare the
ordered distributions of those same values. See :ref:`evaluation-scatter`
for panel layouts, units, and optional metric annotations.

Rolling seasonal evaluation
~~~~~~~~~~~~~~~~~~~~~~~~~~~

.. code-block:: python

   seasonal = evaluation.evaluate(
       grouping="rolling", rolling_mode="seasonal", window_days=15,
       metrics=["nse", "kge"],
   )
   # Rows: 10-01, 10-02, ..., 09-30 (365 seasonal anchors)
   print(seasonal.loc["10-01"])  # September 17–October 1, pooled across years

``rolling`` pools raw records from the anchor date and preceding days across
all years; it does not average flows before calculating metrics. A 15-day window
ending October 1 covers September 17–October 1 inclusive. Daily seasonal
groups use a 365-day calendar that skips February 29, with windows wrapping
across year boundaries. Monthly, water-year and period-of-record groups retain
February 29. Empty seasonal groups have zero pairs and NaN scores.

Use :meth:`Evaluation.plot.rolling_performance() <nwsrfs_py.plots.PlotAccessor.rolling_performance>`
to plot the flow means and selected scores against these seasonal window ends.

Chronological rolling evaluation
--------------------------------

``grouping="rolling"`` defaults to ``rolling_mode="seasonal"`` and preserves
its pooled backward calendar-position windows. Use chronological mode to compute
metrics within actual trailing windows instead::

    results = evaluation.evaluate(
        grouping="rolling", rolling_mode="chronological", window_days=15,
        metrics=["nse", "pbias"],
    )
    selected = results.loc["2000-10-01":"2001-09-30"]

Select output rows afterward, as above, to retain earlier context for the first
selected window. Constructing a new Evaluation from sliced inputs would discard
that context. No new Evaluation period-selection argument is introduced.

For each local calendar-day anchor, the window contains original records from
midnight N-1 days before the anchor up to, but excluding, the following midnight.
Labels are a DatetimeIndex spanning every date from the first through last
source date, including missing days. Leap days and chronological boundaries are
retained. Initial windows may contain fewer than N days; empty groups have zero
valid pairs and NaN metrics. Calendar-day boundaries follow the source timezone,
including DST changes. ``window_days`` remains an integer 1–365.

``Groupings(data).groups("rolling", rolling_mode="chronological", window_days=15)``
yields those same original-record windows. Groupings does not resample, enforce
coverage or calculate metrics. Evaluation removes invalid pairs within each
window and calculates metrics on the original values, not averages of daily
scores or plotting summaries. ``cp`` is supported with its existing consecutive
retained-pair semantics; gaps are not filled. Recurring ``date_slice`` remains
unavailable for either rolling mode.

Use :meth:`Evaluation.plot.rolling_performance() <nwsrfs_py.plots.PlotAccessor.rolling_performance>`
with ``rolling_mode="chronological"`` to plot these paired flow means and scores
against actual dates. The plot accepts ``time_slice`` or ``water_year`` to select
displayed windows after evaluation. The generic ``timeseries()`` plot prepares source-specific
daily summaries before averaging them over trailing windows. See :doc:`plot_sources`.

Flow-quantile evaluation
~~~~~~~~~~~~~~~~~~~~~~~~

.. code-block:: python

   by_flow = evaluation.evaluate(grouping="flow_quantile", metrics=["nse", "kge"])
   # Rows: q0-q50, q50-q80, q80-q90, q90-q95, q95-q100
   # Columns: n, quantile_min, quantile_max, nse, kge

   quartiles = evaluation.evaluate(
       grouping="flow_quantile", metrics=["rmse"],
       quantiles=[0, 25, 50, 75, 100],
   )

Bands use observed-flow percentiles over the entire period of record: q0 is
the minimum and q100 is the maximum (non-exceedance percentiles). Thresholds
use linear interpolation of all nonmissing observations, even when the paired
simulation is missing. Metrics use only valid observation–simulation pairs.
The ``quantile_min`` and ``quantile_max`` columns report the flow thresholds
defining each band, in input flow units, rather than the minimum and maximum
records within the band. These thresholds are retained even for empty bands;
both are NaN when no nonmissing observations exist.

Each band includes its upper threshold; the first band also includes the
minimum. Values equal to a shared threshold go into the lower band. Tied flows
are never split, so actual band counts may differ from the nominal percentages.
Repeated thresholds can produce empty bands, which retain their rows with
``n=0`` and NaN scores. Leap days are included. Direct grouping is also available
through ``Groupings(data).groups("flow_quantile", flow_column="flow_cfs")``.

``cp`` is unavailable for seasonal and flow-quantile groupings because separate periods are not
consecutive observations. No resampling or gap filling is performed.

See :doc:`performance` for API details and :doc:`performance_references` for
the publications behind the metrics.
