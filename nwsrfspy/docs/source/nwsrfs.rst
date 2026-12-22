.. _nwsrfs-wrapper-module:

.. _nwsrfs-wrapper-api:

NWSRFS model wrappers
=====================

Use the classes in ``nwsrfspy.nwsrfs`` to run individual Fortran models.
Each model has a companion class ending in ``Pars`` that holds the input
arrays and parameters. For example, pass a ``SacSnowPars`` instance to
``SacSnow`` to run SAC-SMA and SNOW-17 together.

For a complete basin simulation from calibration files, see :doc:`simulation`.

.. contents:: Models
   :local:
   :depth: 1

.. automodule:: nwsrfspy.nwsrfs
   :members:
   :show-inheritance:
   :exclude-members: ChanlossPars, ConsusePars, FAPars, GammaUhPars, LagkPars, SacSnowPars, GammaUh, SacSnow, Lagk, Chanloss, FA, Consuse, RSnwElev, SACSnowTCI

SAC-SMA and SNOW-17
-------------------

.. autoclass:: nwsrfspy.nwsrfs.SacSnowPars
   :members:
   :exclude-members: year, month, day, hour, alat, elev, sac_pars, snow_pars, init_swe, pxadj, peadj, forcings_map, forcings_mat, forcings_ptps, forcings_etd

.. autoclass:: nwsrfspy.nwsrfs.SacSnow
   :members:

UNIT-HG with supplied ordinates
-------------------------------

.. autoclass:: nwsrfspy.nwsrfs.OrdinatesUhPars
   :members:
   :exclude-members: dt_hours, area, ordinates

.. autoclass:: nwsrfspy.nwsrfs.OrdinatesUh
   :members:

UNIT-HG with a gamma distribution
---------------------------------

.. autoclass:: nwsrfspy.nwsrfs.GammaUhPars
   :members:
   :exclude-members: dt_hours, area, shape, scale, toc

.. autoclass:: nwsrfspy.nwsrfs.GammaUh
   :members:

LAG-K routing
-------------

.. autoclass:: nwsrfspy.nwsrfs.LagkPars
   :members:
   :exclude-members: year, month, day, hour, tbl_lageq_a, tbl_lageq_b, tbl_lageq_c, tbl_lageq_d, tbl_keq_a, tbl_keq_b, tbl_keq_c, tbl_keq_d, tbl_lagmax, tbl_lagmin, tbl_kmax, tbl_kmin, tbl_qmax, tbl_qmin, init_co, init_qin, init_qout, init_stor, qin

.. autoclass:: nwsrfspy.nwsrfs.Lagk
   :members:

CONS_USE diversions and return flows
------------------------------------

.. autoclass:: nwsrfspy.nwsrfs.ConsusePars
   :members:
   :exclude-members: area, day, irr_eff, min_flow, month, peadj_m, pet, pet_adj, qin, rf_accum_rate, rf_decay_rate, year

.. autoclass:: nwsrfspy.nwsrfs.Consuse
   :members:

CHANLOSS channel losses
-----------------------

.. autoclass:: nwsrfspy.nwsrfs.ChanlossPars
   :members:
   :exclude-members: cl_type, day, factors, hour, min_flow, month, periods, qin, year

.. autoclass:: nwsrfspy.nwsrfs.Chanloss
   :members:

NWRFC forcing adjustments
-------------------------

.. autoclass:: nwsrfspy.nwsrfs.FAPars
   :members:
   :exclude-members: year, month, day, hour, pars, area, alat, limits, forcings, peadj_m, climo

.. autoclass:: nwsrfspy.nwsrfs.FA
   :members:

Rain-snow elevation
-------------------

.. autoclass:: nwsrfspy.nwsrfs.RSnwElevPars
   :members:
   :exclude-members: year, month, day, hour, taelev, talr, pxtemp, aetbl_index, aetbl_values, forcings_mat

.. autoclass:: nwsrfspy.nwsrfs.RSnwElev
   :members:
