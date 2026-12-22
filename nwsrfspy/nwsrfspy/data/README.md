# NWSRFS Example Data Directory

This directory contains bundled datasets for validating `nwsrfspy` behavior against known outputs. The layout follows NOAA-NWRFC autocalibration conventions.

The full set of sample calibration inputs for 5 basins is archived on Zenodo: [10.5281/zenodo.18829935](https://doi.org/10.5281/zenodo.18829935). See the [autocalibration repository](https://github.com/NOAA-NWRFC/nwsrfs-hydro-autocalibration) for the calibration framework.

## Available Locations

* **`DSBT2`** (Sabana River near De Leon, TX; USGS 08099300) — 1 zone, 3-hour timestep, `SacSnow` (SNOW-17 disabled), `OrdinatesUh`; `results_por_01`
* **`FSSO3`** (Nehalem River at Foss, OR; USGS 14301000) — 1 zone, 6-hour timestep, `RSnwElev`, `SacSnow`, `GammaUh`; `results_por_01`
* **`NRKW1`** (Nooksack River at North Cedarville, WA; USGS 12210700) — 2 zones, 6-hour timestep, `SacSnow`, `GammaUh`, `Lagk`; `results_por_02`
* **`SAKW1`** (Sauk River near Sauk, WA; USGS 12189500) — 2 zones, 6-hour timestep, `RSnwElev`, `SacSnow`, `GammaUh`, `Lagk`; `results_por_01`
* **`SFLN2`** (Salmon Falls Creek near San Jacinto, NV; USGS 13105000) — 2 runoff zones + 1 CU zone, 6-hour timestep, `SacSnow`, `GammaUh`, `Chanloss`, `Consuse`; `results_por_01`
* **`SNAI1`** (Snake River at Blackfoot, ID; USGS 13062500) — routing-only, 6-hour timestep, `Lagk`, `Chanloss`; `results_por_01`
* **`WCHW1`** (Sauk River above White Chuck River, WA; USGS 12186000) — 2 zones, 6-hour timestep, `SacSnow`, shared `GammaUh`; `results_por_01`
* **`WGCM8`** (Middle Fork Flathead River near West Glacier, MT; USGS 12358500) — 2 zones, 6-hour timestep, `SacSnow`, shared `OrdinatesUh`; `results_por_01`

## Station File Conventions

Required:

* `pars_optimal.csv` (inside `results_*`)
* `forcing_por_<zone>.csv` (required for local-runoff runs; omitted for routing-only runs)

Optional (workflow-dependent):

* `area_elev*.csv` (when SNOW-17 is enabled and `ptps` is omitted from forcing files)
* `upflow_<reach>.csv` (required when Lag-K reaches are configured)
* `flow_daily_*.csv`
* `flow_instantaneous_*.csv`

Notes:

* Supported model timesteps are `1`, `2`, `3`, `4`, `6`, `8`, `12`, and `24` hours (`1`–`12` hours for `FA`/local-runoff runs); validation is at a 6-hour timestep.
* `flow_daily_*.csv` and `flow_instantaneous_*.csv` are optional in `NwsrfsRun`; `AdjustQ` accepts any non-empty combination of daily observations, instantaneous observations, and simulation.

## How To Use

Use helper loaders rather than hard-coding paths:

```python
from nwsrfspy.simulation import NwsrfsRun
from nwsrfspy.adjustq import AdjustQ

sim = NwsrfsRun.load_example("NRKW1")
adj = AdjustQ.load_example(sim=True)
```

## Historical NWRFC streamflow

`NwsrfsRun.load_example()` computes a new simulation with `shift_sf=False` by
default. Two basins also include historical simulations that use the NWRFC
autocalibration timing convention. To compare against their `sim_flow_cfs`
columns, pass `shift_sf=True` to move local unit hydrograph output forward
one model timestep.

| Basin | Reference file relative to `nwsrfspy.data` |
|---|---|
| NRKW1 | `NRKW1/results_por_02/optimal_6hr_inst.csv` |
| SFLN2 | `SFLN2/results_por_01/optimal_6hr_inst.csv` |

```python
from importlib.resources import files

import pandas as pd
from nwsrfspy.simulation import NwsrfsRun

run = NwsrfsRun.load_example("NRKW1", shift_sf=True)
path = files("nwsrfspy.data") / "NRKW1" / "results_por_02" / "optimal_6hr_inst.csv"
with path.open("r") as stream:
    reference = pd.read_csv(stream)
```

For SFLN2, compare through the last midnight because the historical CONS_USE
calculation treated the final incomplete day differently.

## `Adjustq_check` Directory

Contains baseline time series used by pytest:

* `NRKW1_w_sim.csv`: historical shifted (`shift_sf=True`) baseline for `NRKW1` AdjustQ with simulation
* `NRKW1_wout_sim.csv`: baseline for `AdjustQ.load_example(sim=False)`
