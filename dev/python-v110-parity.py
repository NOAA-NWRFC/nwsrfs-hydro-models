"""Generate synthetic autocalibration directories and Python 1.1.0 reference outputs.

Used by `dev/test-cross-package.R` to verify live cross-package parity between
`nwsrfspy` 1.1.0 and `nwsrfsr` 1.1.0 on:
  1. Lookup tables (`uh`, `peadj_table`, `adj_table`) on NRKW1 and SFLN2
  2. Ordinate UH (`uh_0, uh_1, ...`) + PCHIP timestep resampling (`3` and `12` hr)
  3. Shared basin UH (`shared_uh_logic = True`)
  4. `area_elev*.csv` + `RSnwElev` precipitation typing (`ptps_logic = False`),
     including `update_pars()` recalculation of `ptps`
  5. Multi-timestep (`12`-hour) simulation across FA, SAC-Snow, UH, Lag-K,
     Chanloss, and Consuse
"""

from __future__ import annotations

import os
import shutil
import sys

import pandas as pd

from nwsrfspy import simulation, _utils


def _copy_subset_autocalb(lid: str, run_subdir: str, dst: str, n_steps: int, step_stride: int = 1):
    os.makedirs(os.path.join(dst, run_subdir), exist_ok=True)
    with _utils._get_example_dir(lid) as src_dir:
        pars = pd.read_csv(os.path.join(src_dir, run_subdir, "pars_optimal.csv"))
        pars.to_csv(os.path.join(dst, run_subdir, "pars_optimal.csv"), index=False)

        for fname in sorted(os.listdir(src_dir)):
            fpath = os.path.join(src_dir, fname)
            if not os.path.isfile(fpath) or not fname.endswith(".csv"):
                continue
            if fname.startswith("forcing_por_"):
                df = pd.read_csv(fpath).iloc[:n_steps:step_stride].copy()
                if step_stride > 1 and "map_mm" in df.columns:
                    df["map_mm"] = df["map_mm"] * step_stride
                df.to_csv(os.path.join(dst, fname), index=False)
            elif fname.startswith("upflow_"):
                df = pd.read_csv(fpath).iloc[:n_steps:step_stride].copy()
                df.to_csv(os.path.join(dst, fname), index=False)
            elif fname.startswith("flow_daily_"):
                n_days = max(10, (n_steps // 4) + 5)
                df = pd.read_csv(fpath).iloc[:n_days].copy()
                df.to_csv(os.path.join(dst, fname), index=False)


def main() -> int:
    if len(sys.argv) != 2:
        print("Usage: python dev/python-v110-parity.py OUTDIR", file=sys.stderr)
        return 2

    outdir = sys.argv[1]
    if os.path.exists(outdir):
        shutil.rmtree(outdir)
    os.makedirs(outdir, exist_ok=True)

    # 1. Lookup tables on bundled NRKW1 and SFLN2 (default timing: shift_sf omitted -> False)
    r_nrkw1 = simulation.NwsrfsRun.load_example("NRKW1")
    r_sfln2 = simulation.NwsrfsRun.load_example("SFLN2")
    r_nrkw1.uh.reset_index(names="hours").to_csv(os.path.join(outdir, "uh_NRKW1.csv"), index=False)
    r_sfln2.uh.reset_index(names="hours").to_csv(os.path.join(outdir, "uh_SFLN2.csv"), index=False)
    r_nrkw1.peadj_table.reset_index().to_csv(os.path.join(outdir, "peadj_NRKW1.csv"), index=False)
    r_sfln2.peadj_table.reset_index().to_csv(os.path.join(outdir, "peadj_SFLN2.csv"), index=False)
    r_sfln2.adj_table.reset_index().to_csv(os.path.join(outdir, "chanloss_SFLN2.csv"), index=False)

    n_steps = 2924  # 2 full years of 6-hour steps

    # 2. SFLN2 with uneven-length ordinate UH + PCHIP resampling (3 hr & 12 hr)
    ord_dir = os.path.join(outdir, "case_ordinate_uh")
    _copy_subset_autocalb("SFLN2", "results_por_01", ord_dir, n_steps=n_steps)
    pars_ord = pd.read_csv(os.path.join(ord_dir, "results_por_01", "pars_optimal.csv"))
    uh_ref = r_sfln2.uh.copy()
    keep_mask = ~((pars_ord["type"] == "uh") & (pars_ord["name"] != "zone_area"))
    pars_base = pars_ord.loc[keep_mask].copy()
    ord_rows = []
    for idx_z, z in enumerate(uh_ref.columns):
        vals = uh_ref[z].dropna().to_numpy()
        # Trim last zero on zone 2 if > 3 ordinates so lengths differ across zones
        if idx_z == 1 and len(vals) > 3 and vals[-1] == 0:
            vals = vals[:-1]
        for k, val in enumerate(vals):
            ord_rows.append(
                {
                    "p_name": f"uh_{k}_{z}",
                    "name": f"uh_{k}",
                    "type": "uh",
                    "zone": z,
                    "value": float(val),
                }
            )
    pd.concat([pars_base, pd.DataFrame(ord_rows)], ignore_index=True).to_csv(
        os.path.join(ord_dir, "results_por_01", "pars_optimal.csv"), index=False
    )
    py_ord = simulation.NwsrfsRun(ord_dir, "results_por_01")
    py_ord.sim.rename("sim").to_csv(os.path.join(outdir, "sim_ordinate_uh.csv"), index=False)
    py_ord._uh.return_uh(3).set_axis(py_ord.uh_zone_names, axis=1).reset_index(
        names="hours"
    ).to_csv(os.path.join(outdir, "uh_ordinate_3hr.csv"), index=False)
    py_ord._uh.return_uh(12).set_axis(py_ord.uh_zone_names, axis=1).reset_index(
        names="hours"
    ).to_csv(os.path.join(outdir, "uh_ordinate_12hr.csv"), index=False)

    # 3. NRKW1 with shared gamma UH ("NRKW1-UH") + Lag-K
    sh_dir = os.path.join(outdir, "case_shared_uh")
    _copy_subset_autocalb("NRKW1", "results_por_02", sh_dir, n_steps=n_steps)
    pars_sh = pd.read_csv(os.path.join(sh_dir, "results_por_02", "pars_optimal.csv"))
    pars_sh = pars_sh.loc[~((pars_sh["type"] == "uh") & (pars_sh["name"] != "zone_area"))].copy()
    shared_rows = pd.DataFrame(
        [
            {"p_name": "unit_shape_NRKW1-UH", "name": "unit_shape", "type": "uh", "zone": "NRKW1-UH", "value": 2.3},
            {"p_name": "unit_toc_NRKW1-UH", "name": "unit_toc", "type": "uh", "zone": "NRKW1-UH", "value": 24.0},
            {"p_name": "unit_toc_adj_NRKW1-UH", "name": "unit_toc_adj", "type": "uh", "zone": "NRKW1-UH", "value": 1.0},
        ]
    )
    pd.concat([pars_sh, shared_rows], ignore_index=True).to_csv(
        os.path.join(sh_dir, "results_por_02", "pars_optimal.csv"), index=False
    )
    py_sh = simulation.NwsrfsRun(sh_dir, "results_por_02")
    py_sh.sim.rename("sim").to_csv(os.path.join(outdir, "sim_shared_uh.csv"), index=False)
    py_sh.uh.reset_index(names="hours").to_csv(os.path.join(outdir, "uh_shared.csv"), index=False)

    # 4. SFLN2 with area_elev + RSnwElev (no ptps in forcing CSVs, no ptps_lower/upper limits) + update_pars
    rs_dir = os.path.join(outdir, "case_rsnwelev")
    _copy_subset_autocalb("SFLN2", "results_por_01", rs_dir, n_steps=n_steps)
    for fname in sorted(os.listdir(rs_dir)):
        if fname.startswith("forcing_por_"):
            fpath = os.path.join(rs_dir, fname)
            df = pd.read_csv(fpath).drop(columns=["ptps"])
            df.to_csv(fpath, index=False)

    quantiles = [round(i * 0.05, 2) for i in range(21)]
    ae_df = pd.DataFrame(
        {
            "quantile": quantiles,
            "SFLN2-1": [1585 + i * 28 for i in range(21)],
            "SFLN2-2": [1830 + i * 32 for i in range(21)],
            "SFLN2-CU": [1585 + i * 28 for i in range(21)],
        }
    )
    ae_df.to_csv(os.path.join(rs_dir, "area_elev_SFLN2.csv"), index=False)

    pars_rs = pd.read_csv(os.path.join(rs_dir, "results_por_01", "pars_optimal.csv"))
    pars_rs = pars_rs.loc[~pars_rs["name"].str.match(r"^ptps_(lower|upper)_")].copy()
    rs_rows = []
    for z in ("SFLN2-1", "SFLN2-2", "SFLN2-CU"):
        rs_rows.append({"p_name": f"pxtemp_{z}", "name": "pxtemp", "type": "rsnwelev", "zone": z, "value": 0.5})
        rs_rows.append({"p_name": f"talr_{z}", "name": "talr", "type": "rsnwelev", "zone": z, "value": 0.55})
    pd.concat([pars_rs, pd.DataFrame(rs_rows)], ignore_index=True).to_csv(
        os.path.join(rs_dir, "results_por_01", "pars_optimal.csv"), index=False
    )

    py_rs = simulation.NwsrfsRun(rs_dir, "results_por_01")
    py_rs.sim.rename("sim").to_csv(os.path.join(outdir, "sim_rsnwelev_init.csv"), index=False)
    py_rs.update_pars(
        pd.DataFrame({"p_name": ["pxtemp_SFLN2-1", "talr_SFLN2-2"], "value": [2.5, 0.75]})
    )
    py_rs.sim.rename("sim").to_csv(os.path.join(outdir, "sim_rsnwelev_updated.csv"), index=False)

    # 5. Multi-timestep (12-hour) NRKW1 (with Lag-K) and SFLN2 (with Chanloss + Consuse)
    nrkw1_12_dir = os.path.join(outdir, "case_nrkw1_12hr")
    _copy_subset_autocalb("NRKW1", "results_por_02", nrkw1_12_dir, n_steps=n_steps, step_stride=2)
    py_nrkw1_12 = simulation.NwsrfsRun(nrkw1_12_dir, "results_por_02")
    py_nrkw1_12.sim.rename("sim").to_csv(os.path.join(outdir, "sim_nrkw1_12hr.csv"), index=False)

    sfln2_12_dir = os.path.join(outdir, "case_sfln2_12hr")
    _copy_subset_autocalb("SFLN2", "results_por_01", sfln2_12_dir, n_steps=n_steps, step_stride=2)
    py_sfln2_12 = simulation.NwsrfsRun(sfln2_12_dir, "results_por_01")
    py_sfln2_12.sim.rename("sim").to_csv(os.path.join(outdir, "sim_sfln2_12hr.csv"), index=False)

    # 6. Optional SNOW-17 (rain-only NRKW1 & SFLN2) (#25)
    for lid, run_sub, case_name in (
        ("NRKW1", "results_por_02", "case_nrkw1_nosnow"),
        ("SFLN2", "results_por_01", "case_sfln2_nosnow"),
    ):
        ns_dir = os.path.join(outdir, case_name)
        _copy_subset_autocalb(lid, run_sub, ns_dir, n_steps=n_steps)
        for fname in sorted(os.listdir(ns_dir)):
            if fname.startswith("forcing_por_"):
                fpath = os.path.join(ns_dir, fname)
                df = pd.read_csv(fpath).drop(columns=["ptps"])
                df.to_csv(fpath, index=False)
        pars_ns = pd.read_csv(os.path.join(ns_dir, run_sub, "pars_optimal.csv"))
        pars_ns = pars_ns.loc[
            ~((pars_ns["type"] == "snow") & (pars_ns["name"] != "alat"))
            & ~((pars_ns["type"] == "fa") & pars_ns["name"].str.startswith("ptps_"))
            & ~((pars_ns["type"] == "fa_limit") & pars_ns["name"].str.startswith("ptps_"))
        ].copy()
        pars_ns.to_csv(os.path.join(ns_dir, run_sub, "pars_optimal.csv"), index=False)
        py_ns = simulation.NwsrfsRun(ns_dir, run_sub)
        assert py_ns.snow17_logic is False
        py_ns.sim.rename("sim").to_csv(os.path.join(outdir, f"sim_{case_name}.csv"), index=False)

    # 7. Routing-only NRKW1 (no forcing files, plus optional daily flow)
    rt_dir = os.path.join(outdir, "case_nrkw1_routing_only")
    _copy_subset_autocalb("NRKW1", "results_por_02", rt_dir, n_steps=n_steps)
    for fname in sorted(os.listdir(rt_dir)):
        if fname.startswith("forcing_por_") or fname.startswith("flow_daily_"):
            os.remove(os.path.join(rt_dir, fname))
    pars_rt = pd.read_csv(os.path.join(rt_dir, "results_por_02", "pars_optimal.csv"))
    pars_rt = pars_rt.loc[pars_rt["type"] == "lagk"].copy()
    pars_rt.to_csv(os.path.join(rt_dir, "results_por_02", "pars_optimal.csv"), index=False)
    py_rt = simulation.NwsrfsRun(rt_dir, "results_por_02")
    assert py_rt.localflow_logic is False
    assert py_rt.upflow_logic is True
    assert py_rt.daily_flow is None
    py_rt.sim.rename("sim").to_csv(os.path.join(outdir, "sim_case_nrkw1_routing_only.csv"), index=False)

    # 8. Four additional bundled examples in nwsrfsr (DSBT2, FSSO3, WCHW1, WGCM8)
    #    plus daily pair & grouped evaluation metrics for all 6 R-bundled examples
    eval_metrics = ("nse", "kge", "r_pearson", "pbias", "rmse", "mae")
    eval_opts = {"kge": {"method": "2009"}}
    eval_groupings = ("period_of_record", "month", "water_year", "flow_quantile")

    def _export_eval(py_run, tag: str, spinup_years: int = 1):
        ev = py_run.evaluation(observations="daily_flow", spinup_years=spinup_years)
        pairs = ev.data.copy()
        pairs.insert(0, "date", pairs.index.strftime("%Y-%m-%d"))
        pairs.to_csv(os.path.join(outdir, f"eval_pairs_{tag}.csv"), index=False)
        for grp in eval_groupings:
            tbl = ev.evaluate(grouping=grp, metrics=eval_metrics, metric_options=eval_opts)
            tbl.rename_axis("group").reset_index().to_csv(
                os.path.join(outdir, f"eval_{tag}_{grp}.csv"), index=False
            )

    _export_eval(r_nrkw1, "NRKW1", spinup_years=1)
    _export_eval(r_sfln2, "SFLN2", spinup_years=1)

    for lid in ("DSBT2", "FSSO3", "WCHW1", "WGCM8"):
        py_ex = simulation.NwsrfsRun.load_example(lid)
        py_ex.sim.rename("sim").to_csv(os.path.join(outdir, f"sim_{lid}.csv"), index=False)
        py_ex.uh.reset_index(names="hours").to_csv(os.path.join(outdir, f"uh_{lid}.csv"), index=False)
        py_ex.peadj_table.reset_index().to_csv(os.path.join(outdir, f"peadj_{lid}.csv"), index=False)
        py_ex.pars.to_csv(os.path.join(outdir, f"pars_{lid}.csv"), index=False)
        if lid == "FSSO3":
            py_ex.forcings["ptps"].to_csv(os.path.join(outdir, "ptps_FSSO3.csv"), index=False)
        _export_eval(py_ex, lid, spinup_years=1)
        if lid == "DSBT2":
            _export_eval(py_ex, "DSBT2_su0", spinup_years=0)

    # 9. Python-only bundled examples (SAKW1, SNAI1; kept out of nwsrfsr/data for CRAN 5 MB limit)
    py_sak = simulation.NwsrfsRun.load_example("SAKW1")
    py_sak.sim.rename("sim").to_csv(os.path.join(outdir, "sim_SAKW1.csv"), index=False)
    py_sak.uh.reset_index(names="hours").to_csv(os.path.join(outdir, "uh_SAKW1.csv"), index=False)
    py_sak.peadj_table.reset_index().to_csv(os.path.join(outdir, "peadj_SAKW1.csv"), index=False)
    py_sak.forcings["ptps"].to_csv(os.path.join(outdir, "ptps_SAKW1.csv"), index=False)

    py_sna = simulation.NwsrfsRun.load_example("SNAI1")
    assert py_sna.localflow_logic is False
    assert py_sna.chanloss_logic is True
    py_sna.sim.rename("sim").to_csv(os.path.join(outdir, "sim_SNAI1.csv"), index=False)
    py_sna.adj_table.reset_index().to_csv(os.path.join(outdir, "chanloss_SNAI1.csv"), index=False)

    print(f"Wrote v1.1.0 parity cases to {outdir}")
    return 0


if __name__ == "__main__":
    sys.exit(main())
