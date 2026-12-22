# NWSRFSpy

`nwsrfspy` is a Python interface to NWSRFS hydrologic models using `f2py` wrappers around FORTRAN implementations.

It is designed to support [NWRFC autocalibration](https://github.com/NOAA-NWRFC/nwsrfs-hydro-autocalibration) workflows and provides classes for simulation and AdjustQ operations. Sample calibration data is archived on [Zenodo](https://doi.org/10.5281/zenodo.18829935).

## Install (PyPI)

Requires Python 3.11 or newer. CI and wheel builds cover Python 3.11–3.15
on Linux, macOS, and Windows. We recommend Python 3.14 for new installations.

```bash
pip install nwsrfspy
```

Starting with 1.1.0, replace `from nwsrfs_py import simulation` with
`from nwsrfspy import simulation`. The old import emits a `DeprecationWarning`
and will keep working through 1.x. It will be removed in 2.0.0.

## Quick Start

```python
from nwsrfspy import simulation

# Load packaged example data
model_run = simulation.NwsrfsRun.load_example("NRKW1")

# Simulated streamflow series
sim_flow = model_run.sim
print(sim_flow.head())
```

## Included Model Components

* SAC-SMA + SNOW-17 (`SacSnow`)
* UNIT-HG (`GammaUh`)
* LAG-K (`Lagk`)
* CHANLOSS (`Chanloss`)
* CONS_USE (`Consuse`)

## Documentation

Python docs: [https://NOAA-NWRFC.github.io/nwsrfs-hydro-models/python/](https://NOAA-NWRFC.github.io/nwsrfs-hydro-models/python/)

## Attribution

`nwsrfspy` packages and wraps legacy NWSRFS FORTRAN components together with newer support modules.

Detailed source provenance, contributor attribution, and third-party license
notices are documented in [COPYRIGHTS](COPYRIGHTS).

Current package maintainers are Geoffrey Walters and Cameron Bracken.

## Build From Source (Developers)

Source builds require a Fortran toolchain plus build tools.

Requirements:

* Python 3.11+
* `numpy`, `pandas`, `scipy`
* `gfortran`
* `meson`, `meson-python`, `ninja`

### Using pixi (recommended)

From repository root:

```bash
pixi run install-py
```

### Using conda

```bash
conda create -n nwsrfs_env python=3.14
conda activate nwsrfs_env
conda install -c conda-forge fortran-compiler meson meson-python ninja
```

Install from source:

```bash
git clone https://github.com/NOAA-NWRFC/nwsrfs-hydro-models.git
cd nwsrfs-hydro-models/nwsrfspy
pip install .
python -c "import nwsrfspy; print('Success!')"
```

Editable install:

```bash
pip install -e . --no-build-isolation -v
```

For runnable scripts in the source tree, see `examples/`.

## Citation

If you use this package, please cite the software and the accompanying paper.

Walters, G., and C. Bracken. *NWSRFS Operational Hydrology Models (nwsrfs-hydro-models)* [Software]. Zenodo. [DOI for all versions](https://doi.org/10.5281/zenodo.18807584).

For reproducibility, cite the DOI of the specific release you used when available.

Walters, G., Bracken, C., Gillies, B., et al. 2026. "A Comprehensive Calibration Framework for the Northwest River Forecast Center." *JAWRA Journal of the American Water Resources Association* 62(2): e70112. [https://doi.org/10.1111/1752-1688.70112](https://doi.org/10.1111/1752-1688.70112)
