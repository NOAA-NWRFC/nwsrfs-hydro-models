# NWSRFSpy Examples

Run commands from this directory:

```bash
cd nwsrfs-hydro-models/nwsrfs_py/examples
```

## `run_simulation.py`

Creates a `nwsrfs_py.simulation.NwsrfsRun` object and prints:

* model configuration
* unit hydrograph output
* climatological forcing adjustment factors
* simulation output preview

```bash
python run_simulation.py
```

## `run_adjustq.py`

Creates a `nwsrfs_py.adjustq.AdjustQ` object and prints:

* input time series summary
* AdjustQ output preview

```bash
python run_adjustq.py
```

## `run_nwsrfs_wrapper.py`

Creates low-level wrapper classes (`SacSnowPars`, `SacSnow`) and prints:

* total channel inflow (`tci`) preview

```bash
python run_nwsrfs_wrapper.py
```

## `run_evaluation.py`

Aligns simulated and observed daily discharge for NRKW1, prints water-year
scores and paired coverage summaries, and calculates cumulative discharge
volume and signed error. This example uses the base package.

```bash
python run_evaluation.py
```

## `run_plotting.py`

Run `pip install matplotlib` if Matplotlib is missing, then run
`python run_plotting.py`. The example lists available NRKW1 sources and draws
15-day backward seasonal SWE and precipitation for the first zone. It also
runs three canned recipes: unit hydrographs, monthly discharge and percent
bias, and side-by-side paired and ordered flow comparisons. The examples
show both default recipe layouts and caller-supplied axes.
