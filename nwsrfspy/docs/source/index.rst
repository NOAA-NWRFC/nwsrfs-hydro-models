.. _welcome-to-nwsrfspy:

NWSRFSpy |release|
==================

**NWSRFSpy** runs National Weather Service River Forecast System (NWSRFS)
hydrologic models in Python. The package wraps the Fortran models with
F2PY and reads basin inputs in the Northwest River Forecast Center (NWRFC)
autocalibration format.

Installation
------------

NWSRFSpy requires Python 3.11 or newer. We recommend Python 3.14 for new
installations. The project builds wheels for Python 3.11–3.15 on Linux,
macOS, and Windows.

Install NWSRFSpy from `PyPI <https://pypi.org/project/nwsrfspy/>`_.

.. code-block:: bash

   pip install nwsrfspy

For plots, install Matplotlib 3.7 or newer with ``pip install matplotlib``.

.. note::

   **Upgrading from 1.0?** Use ``import nwsrfspy``. The old ``nwsrfs_py``
   import emits a ``DeprecationWarning`` and will be removed in 2.0.0.
   Review the :doc:`release_notes` for changes to streamflow timing and
   the evaluation period.

.. _usage-example:

Run your first basin
--------------------

Load the bundled Sauk River basin and compare simulated discharge with
daily gauge observations. The result includes one row per water year.

.. code-block:: python

   from nwsrfspy.simulation import NwsrfsRun

   run = NwsrfsRun.load_example("SAKW1")
   scores = run.evaluation().evaluate(grouping="water_year")
   print(scores.tail())

Follow the :doc:`tutorial` to interpret these scores and plot the results.
To try a different model configuration, choose one of the
:doc:`eight bundled basins <example_basins>`.

.. _key-features:

Model components
----------------

* SAC-SMA soil moisture accounting with optional SNOW-17 snow modeling
* UNIT-HG routing with gamma or supplied unit hydrograph ordinates
* LAG-K routing for upstream reaches
* CONS_USE irrigation diversions and return flows
* CHANLOSS channel losses
* RSNWELEV rain-snow elevation calculations
* NWRFC climatological forcing adjustments (FA)

For model background, see the `NWSRFS User Manual <https://www.weather.gov/owp/oh_hrl_nwsrfs_users_manual_htm_xrfsdocpdf>`_.

.. _documentation:

.. toctree::
   :maxdepth: 1
   :caption: Getting started

   tutorial

.. toctree::
   :maxdepth: 1
   :caption: How-to guides

   configure_simulation
   adjust_flow
   evaluate_flow
   plot_sources

.. toctree::
   :maxdepth: 2
   :caption: Reference

   example_basins
   modules
   performance_references
   release_notes
   authors
   license

.. _how-to-cite-us:

.. _how-to-cite:

How to cite NWSRFSpy
--------------------

Please cite the software and the paper describing the calibration framework.

Walters, G., Bracken, C., Gillies, B., et al. (2026). A comprehensive
calibration framework for the Northwest River Forecast Center.
*JAWRA Journal of the American Water Resources Association*, 62(2), e70112.
`doi:10.1111/1752-1688.70112 <https://doi.org/10.1111/1752-1688.70112>`_.

**BibTeX for the paper**

.. code-block:: bibtex

   @article{walters2026calibration,
     title={A comprehensive calibration framework for the Northwest River Forecast Center},
     author={Walters, Geoffrey and Bracken, Cameron and Gillies, Brad and Pope, Leah and Pai, Henry and Chokshi, Sonali and Stegemiller, Victor and King, Stephen and Bracken, Julie and Dixon, Taylor and Intermill, Joe},
     year={2026},
     journal={JAWRA Journal of the American Water Resources Association},
     volume={62},
     number={2},
     pages={e70112},
     doi={10.1111/1752-1688.70112},
     url={https://doi.org/10.1111/1752-1688.70112}
   }

**Software citation**

Walters, G., and C. Bracken. *NWSRFS Operational Hydrology Models (nwsrfs-hydro-models)* [Software]. Zenodo. `DOI for all versions <https://doi.org/10.5281/zenodo.18807584>`_.

For reproducibility, cite the DOI of your specific release when available.
The repository provides citation metadata in ``CITATION.cff``.

.. literalinclude:: ../../../CITATION.cff
   :language: yaml
