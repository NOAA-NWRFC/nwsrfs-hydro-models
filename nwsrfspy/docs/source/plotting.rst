.. _plotting-api-reference:

Plotting API
============

Use the ``.plot`` property of a run, an AdjustQ instance, or an evaluation.
Each supports :meth:`~nwsrfspy.plots.PlotAccessor.available` to list
sources and :meth:`~nwsrfspy.plots.PlotAccessor.timeseries` to draw them.
The other methods depend on the object.

.. list-table::
   :header-rows: 1
   :widths: 30 70

   * - Object
     - Additional methods
   * - :class:`~nwsrfspy.simulation.NwsrfsRun`
     - :meth:`~nwsrfspy.plots.PlotAccessor.unit_hydrograph`,
       :meth:`~nwsrfspy.plots.PlotAccessor.adc`,
       :meth:`~nwsrfspy.plots.PlotAccessor.lagk`,
       :meth:`~nwsrfspy.plots.PlotAccessor.forcing_adjustment`,
       :meth:`~nwsrfspy.plots.PlotAccessor.runoff_contribution`,
       :meth:`~nwsrfspy.plots.PlotAccessor.storage_percent_full`
   * - :class:`~nwsrfspy.adjustq.AdjustQ`
     - :meth:`~nwsrfspy.plots.PlotAccessor.hydrograph`
   * - :class:`~nwsrfspy.performance.Evaluation`
     - :meth:`~nwsrfspy.plots.PlotAccessor.scatter`,
       :meth:`~nwsrfspy.plots.PlotAccessor.monthly_performance`,
       :meth:`~nwsrfspy.plots.PlotAccessor.annual_performance`,
       :meth:`~nwsrfspy.plots.PlotAccessor.rolling_performance`,
       :meth:`~nwsrfspy.plots.PlotAccessor.cumulative`

See :doc:`plot_sources` for the source catalog, plotting conventions,
and examples with custom Matplotlib layouts.

.. autoclass:: nwsrfspy.plots.PlotAccessor
   :members: available, timeseries, scatter, monthly_performance, annual_performance, rolling_performance, cumulative, unit_hydrograph, adc, lagk, forcing_adjustment, runoff_contribution, storage_percent_full, hydrograph
