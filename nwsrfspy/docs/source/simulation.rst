.. _simulation-module:

Simulation API
==============

Use :class:`~nwsrfspy.simulation.NwsrfsRun` to load a basin, run the
configured models, and inspect discharge, forcings, and model states.
See :doc:`configure_simulation` for input requirements and
:doc:`example_basins` for the bundled configurations.

From a run, call :meth:`~nwsrfspy.simulation.NwsrfsRun.adjustq` to
prepare upstream flow or :meth:`~nwsrfspy.simulation.NwsrfsRun.evaluation`
to compare discharge with observations.

Use ``run.plot`` to :ref:`inspect model curves <inspect-model-curves>`,
:ref:`compare forcing adjustments <compare-forcing-adjustments>`, or
:ref:`inspect runoff and storage by zone <inspect-runoff-and-storage-by-zone>`.
Call ``run.plot.available()`` to find
:ref:`plotting sources <plot-source-catalog>` for active models.

.. automodule:: nwsrfspy.simulation
   :members:
   :show-inheritance:
