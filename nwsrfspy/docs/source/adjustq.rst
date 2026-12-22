.. _adjustq-module:

AdjustQ API
===========

For a loaded basin, :meth:`~nwsrfspy.simulation.NwsrfsRun.adjustq`
returns adjusted discharge as a pandas Series. To work with your own
observations or inspect inputs alongside the result, create an
:class:`~nwsrfspy.adjustq.AdjustQ` instance. See :doc:`adjust_flow` for
examples of source selection and output grids. Use the
:ref:`AdjustQ hydrograph <check-an-adjustq-hydrograph>` to compare
adjusted discharge with the available observations and simulation.

.. automodule:: nwsrfspy.adjustq
   :members:
   :show-inheritance:
