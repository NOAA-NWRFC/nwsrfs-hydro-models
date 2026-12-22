"""Generate live Python AdjustQ reference outputs for cross-package parity testing.

Used by `dev/test-cross-package.R` to verify exact timestamp index, missingness,
warning, and flow-value parity between `nwsrfspy` (`AdjustQ`) and `nwsrfsr`
(`adjustq`) across:
  1. Bundled NRKW1 example (with and without simulation)
  2. All 7 non-empty source combinations x all 8 supported timesteps (56 cases)
  3. Contract edge cases: partial simulation overlap, instantaneous extending
     past simulation, absent daily dates, off-grid instantaneous-only readings,
     phase-shifted 12h/6h/24h grids, sub-hour non-midnight phase (00:30),
     15-minute snapping boundary/tie/zero/NaN rules, small/large gap edge cases
     (zero sim, missing sim support, gap == blend, overlapping windows, blend=0),
     24h direct daily assignment vs max_iterations=0, all-NaN observations,
     zero daily means, and negative-flow clipping.
"""

from __future__ import annotations

import json
import math
import os
import shutil
import sys
import warnings

import numpy as np
import pandas as pd

from nwsrfspy import simulation
from nwsrfspy.adjustq import AdjustQ


def _fmt_dt(idx: pd.DatetimeIndex) -> list[str]:
    return [ts.strftime("%Y-%m-%d %H:%M:%S") for ts in idx]


def _save_df(df: pd.DataFrame | None, path: str, col_name: str = "datetime") -> str | None:
    if df is None:
        return None
    out = df.copy()
    out.insert(0, col_name, _fmt_dt(out.index))
    out.to_csv(path, index=False)
    return os.path.basename(path)


def _run_case(
    outdir: str,
    case_id: str,
    daily_df: pd.DataFrame | None = None,
    inst_df: pd.DataFrame | None = None,
    sim_df: pd.DataFrame | None = None,
    blend: int = 10,
    interp_type: str = "ratio",
    error_tol: float = 0.01,
    max_iterations: int = 15,
    dt_hours: int | None = None,
) -> dict:
    case_dir = os.path.join(outdir, case_id)
    os.makedirs(case_dir, exist_ok=True)

    daily_file = _save_df(daily_df, os.path.join(case_dir, "daily.csv"), col_name="date")
    inst_file = _save_df(inst_df, os.path.join(case_dir, "inst.csv"), col_name="datetime")
    sim_file = _save_df(sim_df, os.path.join(case_dir, "sim.csv"), col_name="datetime")

    with warnings.catch_warnings(record=True) as caught:
        warnings.simplefilter("always")
        model = AdjustQ(
            daily_flow=daily_df,
            inst_flow=inst_df,
            nwsrfs_sim=sim_df,
            blend=blend,
            interp_type=interp_type,
            error_tol=error_tol,
            max_iterations=max_iterations,
            dt_hours=dt_hours,
        )
        res = model.adjustq

    user_warns = [str(w.message) for w in caught if issubclass(w.category, UserWarning)]
    out_df = pd.DataFrame({"datetime": _fmt_dt(res.index), "flow_cfs": res.to_numpy(dtype=float)})
    out_df.to_csv(os.path.join(case_dir, "expected.csv"), index=False)

    return {
        "case_id": case_id,
        "daily_file": daily_file,
        "inst_file": inst_file,
        "sim_file": sim_file,
        "blend": blend,
        "interp_type": interp_type,
        "error_tol": error_tol,
        "max_iterations": max_iterations,
        "dt_hours": dt_hours,
        "expected_rows": int(len(res)),
        "expected_na": int(res.isna().sum()),
        "expected_warn": len(user_warns) > 0,
    }


def _make_df(timestamps: pd.DatetimeIndex, values) -> pd.DataFrame:
    return pd.DataFrame({"flow_cfs": np.asarray(values, dtype=float)}, index=timestamps)


def main() -> int:
    if len(sys.argv) != 2:
        print("Usage: python dev/python-adjustq-parity.py OUTDIR", file=sys.stderr)
        return 2

    outdir = sys.argv[1]
    if os.path.exists(outdir):
        shutil.rmtree(outdir)
    os.makedirs(outdir, exist_ok=True)

    # 1. Live NRKW1 examples (with and without simulation)
    # Keep shifted nrkw1_py_sim.csv + nrkw1_w_sim.csv for the identical-input
    # AdjustQ test, and export AdjustQ.load_example(sim=True) (unshifted
    # default in both Python and R) for the end-to-end load_example test.
    nrkw1_model_default = AdjustQ.load_example(sim=True)
    nrkw1_default_w_sim = nrkw1_model_default.adjustq
    pd.DataFrame(
        {"datetime": _fmt_dt(nrkw1_default_w_sim.index), "flow_cfs": nrkw1_default_w_sim.to_numpy(dtype=float)}
    ).to_csv(os.path.join(outdir, "nrkw1_default_w_sim.csv"), index=False)

    nrkw1_sim_shifted = simulation.NwsrfsRun.load_example("NRKW1", shift_sf=True).sim
    nrkw1_w_sim = AdjustQ(
        daily_flow=nrkw1_model_default.obs_daily,
        inst_flow=nrkw1_model_default.obs_inst,
        nwsrfs_sim=nrkw1_sim_shifted,
    ).adjustq
    pd.DataFrame(
        {"datetime": _fmt_dt(nrkw1_sim_shifted.index), "flow_cfs": nrkw1_sim_shifted.to_numpy(dtype=float)}
    ).to_csv(os.path.join(outdir, "nrkw1_py_sim.csv"), index=False)
    pd.DataFrame(
        {"datetime": _fmt_dt(nrkw1_w_sim.index), "flow_cfs": nrkw1_w_sim.to_numpy(dtype=float)}
    ).to_csv(os.path.join(outdir, "nrkw1_w_sim.csv"), index=False)

    nrkw1_wout_sim = AdjustQ.load_example(sim=False, dt_hours=6).adjustq
    pd.DataFrame(
        {"datetime": _fmt_dt(nrkw1_wout_sim.index), "flow_cfs": nrkw1_wout_sim.to_numpy(dtype=float)}
    ).to_csv(os.path.join(outdir, "nrkw1_wout_sim.csv"), index=False)

    manifest: list[dict] = []

    # 2. All 7 source combinations x all 8 supported timesteps (56 cases)
    daily_idx = pd.date_range("2020-01-01", "2020-01-06", freq="D")
    daily_base = _make_df(daily_idx, [100.0, 140.0, 120.0, 90.0, 160.0, 110.0])

    inst_full_idx = pd.date_range("2020-01-01 00:00:00", "2020-01-07 00:00:00", freq="1h")
    inst_full_vals = [95.0 + 30.0 * math.sin(i * 2.0 * math.pi / 24.0) for i in range(len(inst_full_idx))]
    inst_keep = [
        not (
            (pd.Timestamp("2020-01-02 06:00:00") <= t <= pd.Timestamp("2020-01-02 18:00:00"))
            or (pd.Timestamp("2020-01-04 00:00:00") <= t <= pd.Timestamp("2020-01-05 12:00:00"))
        )
        for t in inst_full_idx
    ]
    inst_base = _make_df(inst_full_idx[inst_keep], np.asarray(inst_full_vals)[inst_keep])

    combos = [
        ("daily", True, False, False),
        ("inst", False, True, False),
        ("sim", False, False, True),
        ("daily_inst", True, True, False),
        ("daily_sim", True, False, True),
        ("inst_sim", False, True, True),
        ("all", True, True, True),
    ]

    for dt_hr in (1, 2, 3, 4, 6, 8, 12, 24):
        sim_idx = pd.date_range(
            "2020-01-01 00:00:00",
            pd.Timestamp("2020-01-07 00:00:00") - pd.Timedelta(hours=dt_hr),
            freq=f"{dt_hr}h",
        )
        sim_vals = [85.0 + 20.0 * math.cos(i * 2.0 * math.pi / (24.0 / dt_hr)) for i in range(len(sim_idx))]
        sim_base = _make_df(sim_idx, sim_vals)
        blend = max(2, 24 // dt_hr)

        for cname, use_d, use_i, use_s in combos:
            manifest.append(
                _run_case(
                    outdir,
                    f"matrix_{cname}_dt{dt_hr:02d}",
                    daily_df=daily_base if use_d else None,
                    inst_df=inst_base if use_i else None,
                    sim_df=sim_base if use_s else None,
                    blend=blend,
                    dt_hours=None if use_s else dt_hr,
                )
            )

    # 3. Contract worked examples & edge cases

    # 3a. Partial sim overlap (daily Jan 1-3, sim Jan 2 only)
    manifest.append(
        _run_case(
            outdir,
            "edge_partial_sim_overlap",
            daily_df=_make_df(pd.date_range("2020-01-01", "2020-01-03", freq="D"), [100.0, 200.0, 300.0]),
            sim_df=_make_df(pd.date_range("2020-01-02 00:00:00", "2020-01-02 18:00:00", freq="6h"), [50.0, 60.0, 70.0, 80.0]),
        )
    )

    # 3b. Instantaneous extending before and after sim
    manifest.append(
        _run_case(
            outdir,
            "edge_inst_wider_than_sim",
            inst_df=_make_df(
                pd.DatetimeIndex(["2020-01-01 00:00:00", "2020-01-02 00:00:00", "2020-01-02 18:00:00", "2020-01-03 18:00:00"]),
                [40.0, 55.0, 75.0, 90.0],
            ),
            sim_df=_make_df(pd.date_range("2020-01-02 00:00:00", "2020-01-02 18:00:00", freq="6h"), [50.0, 60.0, 70.0, 80.0]),
            blend=10,
        )
    )

    # 3c. Absent daily date (Jan 1 and Jan 3, Jan 2 missing)
    manifest.append(
        _run_case(
            outdir,
            "edge_absent_daily_date",
            daily_df=_make_df(pd.DatetimeIndex(["2020-01-01", "2020-01-03"]), [100.0, 300.0]),
            dt_hours=6,
        )
    )

    # 3d. Off-grid instantaneous-only (03:00 and 09:00 at dt=6)
    manifest.append(
        _run_case(
            outdir,
            "edge_offgrid_inst_only",
            inst_df=_make_df(pd.DatetimeIndex(["2020-01-01 03:00:00", "2020-01-01 09:00:00"]), [50.0, 60.0]),
            dt_hours=6,
        )
    )

    # 3e. Phase-shifted 12h sim (06:00/18:00) with daily covering wider period
    manifest.append(
        _run_case(
            outdir,
            "edge_phase_shift_12h",
            daily_df=_make_df(pd.date_range("2020-01-01", "2020-01-04", freq="D"), [50.0, 200.0, 100.0, 150.0]),
            inst_df=_make_df(
                pd.DatetimeIndex(["2020-01-01 18:05:00", "2020-01-03 05:55:00", "2020-01-04 18:00:00"]),
                [55.0, 95.0, 160.0],
            ),
            sim_df=_make_df(pd.date_range("2020-01-02 06:00:00", "2020-01-03 18:00:00", freq="12h"), [80.0, 120.0, 60.0, 140.0]),
            blend=3,
        )
    )

    # 3f. Phase-shifted 6h sim (03:00) with incomplete boundary days
    manifest.append(
        _run_case(
            outdir,
            "edge_phase_shift_6h_incomplete_bounds",
            daily_df=_make_df(pd.date_range("2020-01-01", "2020-01-03", freq="D"), [80.0, 160.0, 120.0]),
            sim_df=_make_df(pd.date_range("2020-01-01 15:00:00", "2020-01-03 09:00:00", freq="6h"), [50.0, 70.0, 40.0, 60.0, 80.0, 100.0, 90.0, 110.0]),
        )
    )

    # 3g. Sub-hour non-midnight phase (00:30 start, dt=6) -> exact midnight detection
    manifest.append(
        _run_case(
            outdir,
            "edge_subhour_phase_0030",
            daily_df=_make_df(pd.date_range("2020-01-01", "2020-01-02", freq="D"), [50.0, 100.0]),
            sim_df=_make_df(pd.date_range("2020-01-01 00:30:00", "2020-01-02 18:30:00", freq="6h"), [10.0, 20.0, 30.0, 40.0, 50.0, 50.0, 50.0, 50.0]),
        )
    )

    # 3h. 15-minute snapping boundaries, ties, zero, and NaN
    manifest.append(
        _run_case(
            outdir,
            "edge_snapping_15min_rules",
            inst_df=_make_df(
                pd.DatetimeIndex(
                    [
                        "2020-01-01 05:44:59",
                        "2020-01-01 05:45:00",
                        "2020-01-01 11:50:00",
                        "2020-01-01 12:10:00",
                        "2020-01-01 17:55:00",
                        "2020-01-01 18:10:00",
                        "2020-01-01 23:55:00",
                        "2020-01-02 00:10:00",
                        "2020-01-02 06:15:00",
                        "2020-01-02 12:15:01",
                    ]
                ),
                [5.0, 10.0, 20.0, 999.0, 0.0, 50.0, np.nan, 60.0, 30.0, 70.0],
            ),
            dt_hours=6,
        )
    )

    # 3i. Gap edge cases: zero sim small gap, large gap == blend, overlapping windows, single-ended support, blend=0
    g_idx = pd.date_range("2020-01-01 00:00:00", periods=16, freq="6h")
    manifest.append(
        _run_case(
            outdir,
            "edge_gaps_zero_sim_and_blend_eq",
            inst_df=_make_df(g_idx[[0, 3, 7, 12, 15]], [10.0, 25.0, 90.0, 30.0, 5.0]),
            sim_df=_make_df(g_idx, [0.0, 5.0, 5.0, 0.0, 10.0, 10.0, 10.0, 10.0, 12.0, 12.0, 12.0, 12.0, 12.0, 20.0, 20.0, 20.0]),
            blend=4,
        )
    )
    manifest.append(
        _run_case(
            outdir,
            "edge_gaps_blend0",
            inst_df=_make_df(g_idx[[0, 3, 7, 15]], [10.0, 25.0, 90.0, 5.0]),
            sim_df=_make_df(g_idx, [10.0] * 16),
            blend=0,
        )
    )
    manifest.append(
        _run_case(
            outdir,
            "edge_gaps_difference_and_clip",
            inst_df=_make_df(g_idx[[0, 4, 10]], [2.0, 50.0, 1.0]),
            sim_df=_make_df(g_idx, [40.0, 5.0, 5.0, 5.0, 10.0, 5.0, 5.0, 5.0, 5.0, 5.0, 50.0, 10.0, 10.0, 10.0, 10.0, 10.0]),
            blend=5,
            interp_type="difference",
        )
    )
    manifest.append(
        _run_case(
            outdir,
            "edge_gaps_one_sided_sim_support",
            inst_df=_make_df(g_idx[[0, 8, 15]], [40.0, 80.0, 30.0]),
            sim_df=_make_df(g_idx[4:12], [10.0] * 8),
            blend=4,
        )
    )

    # 3j. 24-hour direct assignment vs max_iterations=0 and phase-shifted 24h
    d24 = pd.date_range("2020-01-01", "2020-01-04", freq="D")
    manifest.append(
        _run_case(
            outdir,
            "edge_24h_direct_assign",
            daily_df=_make_df(d24, [100.0, np.nan, 0.0, 75.0]),
            inst_df=_make_df(d24[:2], [120.0, 150.0]),
            sim_df=_make_df(d24, [90.0, 80.0, 0.0, 60.0]),
            max_iterations=15,
        )
    )
    manifest.append(
        _run_case(
            outdir,
            "edge_24h_maxiter0",
            daily_df=_make_df(d24, [100.0, np.nan, 0.0, 75.0]),
            inst_df=_make_df(d24[:2], [120.0, 150.0]),
            sim_df=_make_df(d24, [90.0, 80.0, 0.0, 60.0]),
            max_iterations=0,
        )
    )
    manifest.append(
        _run_case(
            outdir,
            "edge_24h_phase_shift_06",
            daily_df=_make_df(d24, [100.0, 110.0, np.nan, 130.0]),
            sim_df=_make_df(pd.date_range("2020-01-02 06:00:00", "2020-01-03 06:00:00", freq="24h"), [80.0, 90.0]),
        )
    )

    # 3k. Zero daily mean on subdaily grid & all-NaN observation tables
    manifest.append(
        _run_case(
            outdir,
            "edge_zero_daily_subdaily",
            daily_df=_make_df(pd.date_range("2020-01-01", "2020-01-03", freq="D"), [100.0, 0.0, 80.0]),
            sim_df=_make_df(pd.date_range("2020-01-01 00:00:00", "2020-01-04 00:00:00", freq="6h"), [50.0] * 13),
        )
    )
    manifest.append(
        _run_case(
            outdir,
            "edge_all_nan_obs",
            daily_df=_make_df(pd.date_range("2020-01-01", "2020-01-02", freq="D"), [np.nan, np.nan]),
            inst_df=_make_df(pd.date_range("2020-01-01 00:00:00", "2020-01-02 12:00:00", freq="6h"), [np.nan] * 7),
            dt_hours=6,
        )
    )

    with open(os.path.join(outdir, "manifest.json"), "w", encoding="utf-8") as fh:
        json.dump(manifest, fh, indent=2)

    print(f"Wrote {len(manifest)} AdjustQ parity cases + NRKW1 live baselines to {outdir}")
    return 0


if __name__ == "__main__":
    sys.exit(main())
