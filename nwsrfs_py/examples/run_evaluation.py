"""Evaluate NRKW1 simulated discharge against daily observations."""

from nwsrfs_py.simulation import NwsrfsRun


if __name__ == "__main__":
    run = NwsrfsRun.load_example("NRKW1")
    evaluation = run.evaluation(observations="daily_flow")

    print("Aligned daily discharge (cfs)")
    print(evaluation.data.head().to_string())

    metrics = ("pbias", "nse", "r2", "kge")
    scores = evaluation.evaluate(grouping="water_year", metrics=metrics)
    print("\nWater-year scores calculated from the matched daily records")
    print(scores[["n", *metrics]].tail().to_string())

    # Require 90% paired coverage for the reported water-year means and bias.
    annual = evaluation.paired_summary("water_year", min_coverage=0.9)
    print("\nWater-year discharge means (cfs) and percent bias")
    print(annual[["coverage", "mean_observed", "mean_simulated", "pbias"]].tail().to_string())

    # Accumulate paired daily volumes over water year 2011.
    volumes = evaluation.cumulative_volume(
        time_slice=slice("2010-10-01", "2011-09-30"), volume_unit="acre-ft",
    )
    print("\nCumulative volume and simulation-minus-observation error (acre-ft)")
    print(volumes[["cumulative_observed", "cumulative_simulated", "cumulative_error"]]
          .tail().to_string())
