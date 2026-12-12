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

Grouped evaluation
------------------

``Evaluation`` composes ``Groupings`` with ``Metric``. Supply a DataFrame with a
unique DatetimeIndex and select metric methods by their snake_case names:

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

``daily_flow`` uses ``utils._daily_mean(run.sim)`` and matches daily observations
by date. This preserves the existing endpoint-weighted convention and returns
only complete daily simulation windows. ``inst_flow`` matches the nearest raw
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

Rolling seasonal evaluation
~~~~~~~~~~~~~~~~~~~~~~~~~~~

``rolling`` pools raw records from the anchor date and preceding days across
all years; it does not average flows before calculating metrics. A 15-day window
ending October 1 covers September 17–October 1 inclusive. Daily seasonal
groups use a 365-day calendar that skips February 29, with windows wrapping
across year boundaries. Monthly, water-year and period-of-record groups retain
February 29. Empty seasonal groups have zero pairs and NaN scores.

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
