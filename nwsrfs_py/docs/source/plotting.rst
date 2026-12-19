.. _plotting-api-reference:

Plotting API
============

Access plotting methods through ``.plot`` on
:class:`~nwsrfs_py.simulation.NwsrfsRun`,
:class:`~nwsrfs_py.performance.Evaluation`, or
:class:`~nwsrfs_py.adjustq.AdjustQ`. Each class's API page lists its recipes.
See :doc:`plot_sources` for examples and plotting conventions.

.. autoclass:: nwsrfs_py.plots.PlotAccessor
   :members: available, timeseries, scatter, monthly_performance, annual_performance, rolling_performance, cumulative, unit_hydrograph, adc, lagk, forcing_adjustment, runoff_contribution, storage_percent_full, hydrograph
