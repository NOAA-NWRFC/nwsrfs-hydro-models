Evaluate simulated streamflow
=============================

Use :class:`~nwsrfspy.performance.Evaluation` to compare simulated and
observed discharge over a record, by season, or by flow range. The
examples use the NRKW1 run below. If you already have paired data,
you can :ref:`start with a DataFrame <evaluate-aligned-data>`.

.. contents:: On this page
   :local:
   :depth: 1

Compare a run with daily observations
--------------------------------------

.. code-block:: python

   from nwsrfspy.simulation import NwsrfsRun

   run = NwsrfsRun.load_example("NRKW1")
   evaluation = run.evaluation(observations="daily_flow")
   scores = evaluation.evaluate(grouping="water_year")
   print(scores[["n", "pbias", "nse", "r2", "kge"]].tail())

Each row represents one water year, labeled by its ending year. Water year
2022 runs from October 1, 2021 through September 30, 2022. Check ``n``
before comparing years. It counts days with both a simulated mean and an
observation, so partial years and gaps can change the sample size.

Interpret the scores
~~~~~~~~~~~~~~~~~~~~

The default metrics describe different aspects of model performance.
All use the same complete pairs within a group. Undefined scores are NaN.

.. list-table::
   :header-rows: 1
   :widths: 33 67

   * - Metric
     - How to read it
   * - Percent bias (``pbias``)
     - For a positive observed total, positive values indicate
       overprediction and negative values indicate underprediction.
       Zero indicates equal totals.
   * - Nash–Sutcliffe efficiency (``nse``)
     - A perfect match scores 1. A score of 0 gives the same squared
       error as using the observed mean as the prediction.
   * - Squared correlation (``r2``)
     - The square of Pearson's correlation measures the strength of a
       linear relationship. A high value can coexist with substantial bias.
   * - Kling–Gupta efficiency (``kge``)
     - Combines correlation, bias, and variability. The ideal score is 1.

See :doc:`performance` for formulas and
:doc:`performance_references` for the underlying studies.

Choose the evaluation period
~~~~~~~~~~~~~~~~~~~~~~~~~~~~

By default, a run skips its first water year, even if that year is partial.
A run starting September 30 skips one day. A run starting October 1 skips
a full water year. The cutoff follows the simulation start, even if the
first observation comes later.

Set ``spinup_years`` on the run to control both evaluation and time-based
plots, or override it for a single evaluation.

.. code-block:: python

   full_run = NwsrfsRun.load_example("NRKW1", spinup_years=0)
   full_scores = full_run.evaluation().evaluate()  # One row for the full record
   later = full_run.evaluation(spinup_years=2)

An evaluation captures the aligned data and spin-up setting when you
create it. Create a new evaluation after changing model parameters, flow
inputs, or ``run.spinup_years``. Inspect the selected columns with
``evaluation.data``, which returns a copy.

.. _evaluation-observation-sources:

Choose an observation source
----------------------------

``run.evaluation()`` aligns observations to the simulation before applying
the spin-up cutoff. Timestamps must be unique, increasing, and in
compatible time zones. Unmatched observations remain NaN.

* **Daily means** (``observations="daily_flow"``, the default). The model
  matches complete simulated daily means to observations by date.
  On subdaily grids that include midnight, each midnight endpoint receives
  half weight and each interior sample receives full weight. Other subdaily
  grids use the arithmetic mean of the day's samples. At a 24-hour
  timestep, the model uses each value directly.
* **Instantaneous flows** (``"inst_flow"``). Each simulation timestamp
  uses the nearest observation within the tolerance, including the
  boundary. Ties favor the earlier sample. A zero is valid. If the
  nearest sample is missing, the match stays missing.
* **Adjusted observations** (``"adjustq"``). :doc:`AdjustQ <adjust_flow>`
  uses the simulation timestamps as its output grid and excludes simulated
  values. It treats zero instantaneous readings as unavailable. Use
  ``adjustq_options`` to select observations or change the adjustment.

.. code-block:: python

   instantaneous = run.evaluation(observations="inst_flow", tolerance="15min")
   adjusted = run.evaluation(
       observations="adjustq",
       adjustq_options={"interp_type": "difference", "tolerance": "20min"},
   )

In this NRKW1 example, AdjustQ warns about one missing timestep at the
start of the simulation. Adjustment runs before the spin-up cutoff, so
that gap falls outside the default evaluation period. Use
``adjusted.data.isna().sum()`` to check for missing values in the
retained period.

.. _evaluate-aligned-data:

Evaluate your own aligned data
------------------------------

Use ``Evaluation`` to group rows in a datetime-indexed DataFrame. It uses
all supplied rows without a spin-up cutoff. For one set of scores, pass
observations first and simulations second to ``Metric``. Align your data
beforehand because ``Metric`` pairs values by position, even for pandas
Series. Both classes reject infinite values.

.. code-block:: python

   import pandas as pd
   from nwsrfspy.performance import Evaluation, Metric

   data = pd.DataFrame(
       {"observed": [1, 2, 4, 8], "simulated": [1.1, 1.8, 4.5, 7]},
       index=pd.date_range("2025-10-01", periods=4),
   )
   paired = Evaluation(data, observed="observed", simulated="simulated")
   print(paired.evaluate(grouping="water_year"))
   print(Metric(data["observed"], data["simulated"]).nse())

Use :ref:`evaluation-scatter` to compare flows by timestamp or by rank.

Group records and select metrics
--------------------------------

``evaluate()`` returns a DataFrame with one row per group. Specify metric
names in the order you want the columns to appear. Use ``metric_options``
to change an individual calculation.

.. code-block:: python

   results = evaluation.evaluate(
       grouping="water_year",
       metrics=["nse", "kge"],
       metric_options={"kge": {"method": "2012"}},
   )
   print(results.loc[2011, "nse"])

.. list-table::
   :header-rows: 1
   :widths: 32 68

   * - ``grouping``
     - Records in each row
   * - ``"period_of_record"`` (default)
     - All selected pairs in one row labeled ``all``.
   * - ``"water_year"``
     - One October–September period, including partial years.
   * - ``"month"``
     - One calendar month pooled across years, starting with October.
   * - ``"month_day"``
     - One calendar date pooled across years, excluding February 29.
   * - ``"rolling"``
     - A :ref:`window ending on each day <evaluation-windows>`.
   * - ``"flow_quantile"``
     - An :ref:`observed flow range <evaluation-quantiles>`.

Each group reports ``n`` and the requested scores. The columns
``mean_observed`` and ``mean_simulated`` use the same valid pairs in the
original flow units. Flow-quantile groups report band thresholds in place
of means. Empty groups have ``n=0`` and NaN scores.

The persistence metric (``cp``) needs consecutive pairs. Use it for the
full record, water years, or chronological windows without a seasonal
date filter. It compares successive retained pairs without filling gaps.

Select a recurring season
~~~~~~~~~~~~~~~~~~~~~~~~~

Use ``date_slice`` with ``"period_of_record"`` to pool a season across
years or with ``"water_year"`` to score each year separately. The pooled
score uses all selected pairs, so it can differ from the average annual
score.

.. code-block:: python

   apr_sep = evaluation.evaluate(
       metrics=["nse", "kge"], date_slice=("04-01", "09-30"),
   )
   apr_sep_by_year = evaluation.evaluate(
       grouping="water_year", metrics=["nse", "kge"],
       date_slice=("04-01", "09-30"),
   )
   nov_mar_by_year = evaluation.evaluate(
       grouping="water_year", date_slice=("11-01", "03-31"),
   )

Both dates include the entire local day. Equal bounds select one date per
year. Seasons can cross December–January and include February 29 in leap
years. A season crossing October 1 is split between water years. Partial
seasons and years without matches keep their rows. To restrict the record
to specific years as well, filter the DataFrame before creating an
``Evaluation``.

.. _evaluation-windows:

Compare seasonal and chronological windows
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

Both modes calculate scores from the original valid pairs in a window
of 1–365 calendar days, including the last day. Choose the mode according
to the question you want to answer.

**How does performance vary through a typical year?** The default seasonal
mode pools dates across years. The 15-day window ending October 1 includes
September 17 through October 1 in every year. Windows wrap across the
water-year boundary and skip February 29.

.. code-block:: python

   seasonal = evaluation.evaluate(
       grouping="rolling", window_days=15, metrics=["nse", "kge"],
   )
   print(seasonal.loc["10-01"])

**How did performance change over a particular period?** Chronological
mode uses actual dates, including leap days. The results include each
local calendar day from the first through the last record. Windows near
the start can be shorter than requested. Select output rows after the
calculation so the first displayed window can include earlier records.

.. code-block:: python

   rolling = evaluation.evaluate(
       grouping="rolling", rolling_mode="chronological", window_days=180,
       metrics=["nse", "pbias"],
   )
   selected = rolling.loc["2000-10-01":"2001-09-30"]

Use :ref:`plot-rolling-performance` to display the paired means and scores.
For the underlying records in each group, use
:meth:`~nwsrfspy.performance.Groupings.groups`.

.. _evaluation-quantiles:

Compare low and high flows
~~~~~~~~~~~~~~~~~~~~~~~~~~

``flow_quantile`` groups records by observed non-exceedance percentiles.
The default boundaries are 0, 50, 80, 90, 95, and 100. To compare four
equal percentile ranges, supply quartile boundaries.

.. code-block:: python

   by_flow = evaluation.evaluate(grouping="flow_quantile", metrics=["nse", "kge"])
   quartiles = evaluation.evaluate(
       grouping="flow_quantile", metrics=["rmse"],
       quantiles=[0, 25, 50, 75, 100],
   )

``quantile_min`` and ``quantile_max`` give the band boundaries in flow
units. Linear interpolation uses all nonmissing observations, including
those without a simulated value. Only complete pairs contribute to scores.

Values on a shared boundary go into the lower band. Tied flows stay
together, so bands can differ in size or be empty. Empty bands retain
their thresholds unless all observations are missing.

.. _paired-flow-summaries:

Summarize flow and coverage
---------------------------

Choose the summary according to how much weight each month should carry.

* ``paired_summary("month")`` gives a separate row for each calendar month
  in the record. Use ``"water_year"`` for annual rows.
* ``monthly_climatology()`` gives equal weight to each eligible monthly
  mean. It returns 12 rows from October through September.
* ``evaluate(grouping="month")`` gives equal weight to each valid pair.
  A January with more matched days contributes more to the pooled mean.

.. code-block:: python

   from nwsrfspy.performance import Metric

   monthly = evaluation.paired_summary("month", min_coverage=0.9)
   annual = evaluation.paired_summary("water_year", min_coverage=0.9)
   typical_month = evaluation.monthly_climatology(min_coverage=0.9)
   annual_nse = Metric(annual["mean_observed"], annual["mean_simulated"]).nse()

Here, ``annual_nse`` scores the series of annual means. To score daily
flows separately within each water year, use
``evaluation.evaluate("water_year", metrics="nse")``.

For the paired summaries and climatology, ``coverage`` is the valid pair
count (``n``) divided by the expected sample count (``n_expected``) for the
full period. The denominator includes gaps, leap days, and dates outside
the record in partial months or years. By default, ``min_coverage=1.0``
requires complete periods. Below the threshold, means and bias are NaN
but the counts remain visible.

The climatology reports counts across all months in each group. Check
``n_used`` for pairs in eligible months, ``n_periods`` for eligible months,
and ``n_periods_expected`` for all months. PBIAS uses the reported means
and is undefined for a zero observed mean.

If gaps hide the original sampling interval, pass ``timestep="6h"`` or
``timestep="1D"`` as appropriate. Otherwise the summary uses the index
frequency or the smallest spacing. Daily grids follow local calendar
days. Subdaily intervals measure elapsed time within those days.

.. _flow-volumes:

Calculate volume and error
--------------------------

``cumulative_volume()`` integrates observed and simulated discharge over
the same complete days. A positive error means the simulated volume
exceeds the observed volume. A date slice starts a new accumulation.

.. code-block:: python

   volumes = evaluation.cumulative_volume(
       time_slice=slice("2010-10-01", "2011-09-30"), volume_unit="acre-ft",
   )
   daily = volumes[["observed_volume", "simulated_volume", "volume_error"]]
   totals = volumes[["cumulative_observed", "cumulative_simulated", "cumulative_error"]]

Each date labels the start of the day, and its total includes that entire
day. A missing day leaves a gap. The next complete day resumes from the
last valid total. For example, daily errors of +2, NaN, and +3 give
cumulative errors of +2, NaN, and +5. The missing day's volume remains
unknown.

For evaluations from a run, the model records the sampling convention
and flow units. For your own DataFrame, supply ``flow_semantics``
(``"daily_mean"`` or ``"instantaneous"``) and ``flow_unit``
(``"cfs"`` or ``"cms"``). Volume units are ``"cfs-days"`` by default.
You can also request ``"acre-ft"`` or ``"m3"``. Check ``volumes.attrs["units"]``
for each column's units.

Daily means use the elapsed length of each local day. Instantaneous
records require a time zone without clock changes. Subdaily samples use
the daily weighting described under :ref:`evaluation-observation-sources`.
For 24-hour instantaneous data, each day needs two consecutive midnight
values. The calculation forms daily windows before selecting dates, so
the next midnight can complete the last selected day.

See :ref:`evaluation-performance-plots` for plots of these summaries.
