.. NWSRFSpy documentation master file, created by
   sphinx-quickstart on Mon Feb  9 06:23:28 2026.
   You can adapt this file completely to your liking, but it should at least
   contain the root `toctree` directive.

Welcome to NWSRFSpy
===================

**NWSRFSpy** is a Python library that provides a high-performance interface to the National Weather Service River Forecast System (NWSRFS) hydrologic models.

It utilizes **F2PY** to wrap the original Fortran source code for models like **SAC-SMA**, **SNOW-17**, **Lag-K**, and **UNIT-HG**, enabling vectorized execution directly within Python. This library is designed to support the **NWS-NWRFC** autocalibration workflow.

Key Features
------------

* **Vectorized Execution:** Run models across multiple zones and timesteps simultaneously using NumPy arrays.
* **Pandas Integration:** Inputs and outputs are handled via Pandas DataFrames for easy analysis.
* **Flow Adjustment:** :class:`~nwsrfspy.adjustq.AdjustQ` combines daily and
  instantaneous observations with optional simulated discharge. See
  :doc:`adjust_flow` for source selection and output-grid examples.
* **Performance Evaluation:** :class:`~nwsrfspy.performance.Evaluation`
  aligns observations and simulations and calculates grouped performance
  statistics using :class:`~nwsrfspy.performance.Metric`. See
  :doc:`evaluate_flow` for water-year, seasonal, and flow-quantile evaluation.
* **Plotting:** Draw time series, model diagnostics, and evaluation plots
  through the ``.plot`` accessor using the optional Matplotlib dependency.
  See :doc:`plot_sources` for installation and examples.
* **Core Models:**
    * **SacSnow:** Combined wrapper for SAC-SMA and SNOW-17.
    * **ORDINATE UNIT-HG:** Ordinated provided Unit Hydrograph routing.
    * **Gamma UNIT-HG:** Gamma Unit Hydrograph generation and routing.
    * **Lag-K:** Lag and K routing for upstream reaches.
    * **CONS_USE** Irrigation diversion adjustments.
    * **CHANLOSS** Channel loss, natural or anthropogenic, adjustments.
    * **FA** NWRFC Climatological Forcing Adjustment technique.   
    * **RSNWELEV** Rain-snow elevation determination.

Installation
------------

Requires Python 3.11 or newer. CI and wheel builds cover Python 3.11–3.15
on Linux, macOS, and Windows. We recommend Python 3.14 for new installations.

Install from `PyPI <https://pypi.org/project/nwsrfspy/>`_:

.. code-block:: bash

   pip install nwsrfspy

.. note::

   Starting in 1.1.0, use ``import nwsrfspy``. The old ``nwsrfs_py`` import
   emits a ``DeprecationWarning`` and remains available until 2.0.0.

Documentation
-------------

For model background, see the `NWSRFS User Manual <https://www.weather.gov/owp/oh_hrl_nwsrfs_users_manual_htm_xrfsdocpdf>`_.


.. _how-to-cite:

How to Cite Us
--------------

If you use this software or the underlying calibration framework in your research, we ask that you please cite our published paper:

   Walters, G., Bracken, C., Gillies, B., et al. (2026). A comprehensive calibration framework for the Northwest River Forecast Center. *JAWRA Journal of the American Water Resources Association*, 62(2), e70112. `https://doi.org/10.1111/1752-1688.70112 <https://doi.org/10.1111/1752-1688.70112>`_.

**BibTeX:**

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

**Citing the Software Directly:**

Walters, G., and C. Bracken. *NWSRFS Operational Hydrology Models (nwsrfs-hydro-models)* [Software]. Zenodo. `DOI for all versions <https://doi.org/10.5281/zenodo.18807584>`_.

For reproducibility, cite the DOI of the specific release you used when available.
The repository citation metadata appears below.

.. literalinclude:: ../../../CITATION.cff
   :language: yaml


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
