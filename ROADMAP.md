# nwsrfs-hydro-models Development Roadmap

## 1.1
- R and Python feature parity (multi-timestep `1`–`24` hr support, ordinate and shared unit hydrographs, `RSnwElev` precipitation typing, optional SNOW-17, AdjustQ refactor, evaluation metrics and plotting diagnostics, expanded bundled examples)
- Native R pipe (`|>`) workflows and Quarto vignette (`nwsrfsr`) plus Sphinx walkthrough (`nwsrfspy`)
- Package/directory standardization (`nwsrfsr/`, `nwsrfspy/`), macOS static gfortran wheels, `rv` migration, Zenodo release metadata, and CI/CRAN hardening

## 1.2
- Modularity of the R/Python interface and `Date`/`POSIXct` modernization in `nwsrfsr`
- Split Fortran subroutines
  - SAC-SMA only, SAC/SNOW-17 coupled
  - SNOW-17 called modularly to support other models
- BMI compliant config file
  - Only existing features: time_step, run_type, models, etc.

## 1.3
- Sub-hourly time steps (`15min`, `30min`) in addition to the `1`–`24` hr steps added in 1.1

## 1.4
- Hindcast support
  - Warm start

## 1.5
- Autocalb in nwsrfsr/py
  - Finessing
  - autocalb becomes template/workflow/example repo

## 2.0
- Reorganization/refactor/rethink
  - Requires touching autocalb as well
- Support compiled callable external subroutines
