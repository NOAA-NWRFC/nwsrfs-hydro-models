Simulation API
==============

See :doc:`configure_simulation` for task-oriented examples.

Plot with NwsrfsRun
-------------------

``NwsrfsRun.plot`` provides these recipes:

* ``timeseries()`` plots registered inputs and model outputs.
* ``unit_hydrograph()``, ``adc()``, and ``lagk()`` plot model lookup curves.
* ``forcing_adjustment()`` compares baseline and adjusted forcings.
* ``runoff_contribution()`` and ``storage_percent_full()`` show runoff components
  and storage occupancy by zone.

Use ``run.plot.available()`` to see which sources are available for the run.
See the :ref:`plotting-api-reference` for options and signatures.

.. automodule:: nwsrfs_py.simulation
   :members:
   :show-inheritance:
