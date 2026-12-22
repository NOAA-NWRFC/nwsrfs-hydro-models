.. _plotting-api-reference:

Plotting API
============

Access plotting methods through ``.plot`` on
:class:`~nwsrfspy.simulation.NwsrfsRun`,
:class:`~nwsrfspy.performance.Evaluation`, or
:class:`~nwsrfspy.adjustq.AdjustQ`. Each class's API page lists its recipes.
See :doc:`plot_sources` for examples and plotting conventions.

.. autoclass:: nwsrfspy.plots.PlotAccessor
   :members: available, timeseries, scatter, monthly_performance, annual_performance, rolling_performance, cumulative, unit_hydrograph, adc, lagk, forcing_adjustment, runoff_contribution, storage_percent_full, hydrograph
