.. _nwsrfs-library-api:

Python API reference
====================

Start with :class:`~nwsrfspy.simulation.NwsrfsRun` to run a basin from
input files. Use the :doc:`model wrappers <nwsrfs>` to work directly
with individual Fortran models and NumPy arrays.

.. list-table::
   :header-rows: 1
   :widths: 44 56

   * - Task
     - Where to start
   * - Load a basin or change parameters
     - :meth:`~nwsrfspy.simulation.NwsrfsRun.load_example` and
       :meth:`~nwsrfspy.simulation.NwsrfsRun.update_pars`
   * - Combine observed and simulated flows
     - :class:`~nwsrfspy.adjustq.AdjustQ` or
       :meth:`~nwsrfspy.simulation.NwsrfsRun.adjustq`
   * - Compare discharge with observations
     - :class:`~nwsrfspy.performance.Evaluation` for grouped results or
       :class:`~nwsrfspy.performance.Metric` for one set of pairs
   * - Plot time series or model diagnostics
     - :class:`~nwsrfspy.plots.PlotAccessor` through the object's ``.plot``
       property

.. toctree::
   :maxdepth: 1
   :caption: Reference by module

   simulation
   adjustq
   performance
   plotting
   nwsrfs
