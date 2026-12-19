"""Draw seasonal time series, model curves, and flow diagnostics for NRKW1."""

import matplotlib.pyplot as plt

from nwsrfs_py.simulation import NwsrfsRun


if __name__ == "__main__":
    run = NwsrfsRun.load_example("NRKW1")
    catalog = run.plot.available()
    print(catalog.loc[catalog["available"], ["identifier", "units"]])

    fig, panels = plt.subplot_mosaic([["snow"], ["rain"]], sharex=True, layout="constrained")
    for panel, source, kind in (
        ("snow", "sacsnow_states.swe", "line"),
        ("rain", "forcings.map", "bar"),
    ):
        run.plot.timeseries(
            source, columns=[run.zone_names[0]], ax=panels[panel], kind=kind, cycle="day", window_days=15,
            unit_system="metric", min_coverage=1.0,
        )
    panels["snow"].set_ylabel("Mean SWE (mm)")
    panels["rain"].set_ylabel("Mean daily precipitation (mm)")

    # Draw the model's unit hydrograph curves on a caller-supplied axis.
    fig, ax = plt.subplots(layout="constrained")
    run.plot.unit_hydrograph(ax=ax, unit_system="metric")
    ax.set_title("NRKW1 unit hydrographs")

    evaluation = run.evaluation()
    # Let the recipe lay out paired monthly discharge and percent bias.
    evaluation.plot.monthly_performance(unit_system="metric")

    # Place paired and ordered flow comparisons side by side.
    fig, axes = plt.subplot_mosaic([["paired", "ordered"]], figsize=(9, 4), layout="constrained")
    evaluation.plot.scatter(mode="both", axes=axes, unit_system="metric")
    plt.show()
