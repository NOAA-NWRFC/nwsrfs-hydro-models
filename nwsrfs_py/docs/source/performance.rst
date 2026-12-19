Performance API
===============

See :doc:`evaluate_flow` for alignment, grouping, and evaluation workflows.
See :doc:`performance_references` for the publications behind the metrics.

Plot with Evaluation
--------------------

``Evaluation.plot`` provides these recipes:

* ``timeseries()`` plots aligned observed and simulated flows.
* ``scatter()`` compares paired flows or their ordered distributions.
* ``monthly_performance()`` and ``annual_performance()`` plot discharge and
  percent bias.
* ``rolling_performance()`` plots flow and scores over seasonal or chronological
  windows.
* ``cumulative()`` plots discharge volumes and signed volume error.

Use ``evaluation.plot.available()`` to list registered sources.
See the :ref:`plotting-api-reference` for options and signatures.

.. automodule:: nwsrfs_py.performance
   :members:
   :show-inheritance:
