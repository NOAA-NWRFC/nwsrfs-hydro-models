"""Plot source contracts, without importing or drawing with Matplotlib."""
import copy
import subprocess
import sys

import pandas as pd
import pytest

from nwsrfspy.adjustq import AdjustQ
from nwsrfspy.performance import Evaluation
from nwsrfspy.simulation import NwsrfsRun


def test_catalog_is_lazy(nrkw1_model, monkeypatch):
    def forbidden(*args, **kwargs):
        raise AssertionError("catalog evaluated a model output")

    for name in ("sim", "sacsnow_states", "forcings", "uh", "adc_table",
                 "lagk_table", "fa_factors", "forcings_climo"):
        monkeypatch.setattr(NwsrfsRun, name, property(forbidden))
    monkeypatch.setattr(NwsrfsRun, "sacsnow_sf", forbidden)
    catalog = nrkw1_model.plot.available().set_index("identifier")
    assert catalog.loc["sacsnow_states.swe", "units"] == "mm"
    assert catalog.loc["forcings.map", "reducer"] == "sum"
    assert catalog.loc["sacsnow_states.swe", "reducer"] == "mean"
    catalog.loc["sim", "style"]["color"] = "pink"
    assert "color" not in nrkw1_model.plot.available().set_index("identifier").loc["sim", "style"]


@pytest.mark.parametrize("source", [pd.Series([1]), pd.DataFrame({"x": [1]}),
                                   {"source": "sim"}, ["sim", {}], 42])
def test_reject_non_names(nrkw1_model, source):
    with pytest.raises(TypeError, match="registered name"):
        nrkw1_model.plot._resolve(source)


def test_unknown_validated_before_getter(nrkw1_model, monkeypatch):
    def forbidden(obj):
        raise AssertionError("must validate all names before resolving")
    monkeypatch.setattr(NwsrfsRun, "sim", property(forbidden))
    for name in ("missing", "sacsnow_states['swe']", "sim.__class__"):
        with pytest.raises(ValueError, match="Unknown plotting source"):
            nrkw1_model.plot._resolve(["sim", name])
    with pytest.raises(ValueError, match="empty"):
        nrkw1_model.plot._resolve([])


def test_run_sources_and_method_options(nrkw1_model):
    accessor = nrkw1_model.plot
    sources = accessor._resolve(("sim", "sacsnow_states.swe", "sacsnow_sf.mean"))
    pd.testing.assert_series_equal(sources[0][1], nrkw1_model.sim.loc["1980-10-01":])
    pd.testing.assert_frame_equal(sources[1][1], nrkw1_model.sacsnow_states["swe"].loc["1980-10-01":])
    pd.testing.assert_frame_equal(sources[2][1], nrkw1_model.sacsnow_sf(return_inst=False).loc["1980-10-01":])
    assert sources[2][0].temporal == "interval_mean"


def test_all_available_sources(nrkw1_model, sfln2_model, snai1_model, fsso3_model):
    for model in (nrkw1_model, sfln2_model, snai1_model, fsso3_model):
        for row in model.plot.available().itertuples():
            if row.available:
                source, data = model.plot._resolve(row.identifier)[0]
                assert isinstance(data, (pd.Series, pd.DataFrame, dict))
                if source.columns is not None and isinstance(data, pd.DataFrame):
                    assert tuple(data.columns) == source.columns


def test_inactive_sources(snai1_model, dsbt2_model):
    for model, name in ((snai1_model, "sacsnow_states.swe"),
                        (snai1_model, "uh"), (dsbt2_model, "adc_table"),
                        (dsbt2_model, "forcing_ptps")):
        row = model.plot.available().set_index("identifier").loc[name]
        assert not row.available
        with pytest.raises(ValueError, match="unavailable"):
            model.plot._resolve(name)


def test_adjustq_catalog_and_cache(monkeypatch):
    obj = AdjustQ(daily_flow=pd.Series([10., 12., 14.],
                  index=pd.date_range("2000-01-01", periods=3)), dt_hours=6)
    accessor = obj.plot
    original = AdjustQ.adjustq_calc
    calls = []
    def calculate(self):
        calls.append(1)
        return original(self)
    monkeypatch.setattr(AdjustQ, "adjustq_calc", calculate)
    assert not accessor.available().set_index("identifier").loc["sim", "available"]
    assert not calls
    first = accessor._resolve("adjustq")[0][1]
    pd.testing.assert_series_equal(first, accessor._resolve("adjustq")[0][1])
    assert len(calls) == 1


def test_metadata_and_evaluation_snapshot(nrkw1_model):
    run = copy.deepcopy(nrkw1_model)
    accessor = run.plot
    evaluation = run.evaluation()
    snapshot = evaluation.plot._resolve("data")[0][1]
    assert evaluation.plot._resolve("observed")[0][0].units == "cfs"
    assert evaluation.plot._resolve("simulated")[0][0].temporal == "daily_mean"
    independent = Evaluation(snapshot, "observed", "simulated")
    assert independent.plot._resolve("data")[0][0].units is None
    assert independent.plot._resolve("data")[0][0].reducer is None
    before = accessor._resolve("uh")[0][1].copy()
    update = run.pars.loc[(run.pars.type == "uh") & (run.pars.name == "unit_toc"),
                          ["p_name", "value"]].copy()
    update["value"] *= 1.5
    run.update_pars(update)
    after = accessor._resolve("uh")[0][1]
    assert not before.equals(after)
    pd.testing.assert_frame_equal(after, run.uh)
    pd.testing.assert_frame_equal(snapshot, evaluation.plot._resolve("data")[0][1])


def test_no_optional_imports():
    script = '''
import sys
class BlockPlotting:
    def find_spec(self, fullname, path=None, target=None):
        if fullname.split('.')[0] in ('matplotlib', 'pint'):
            raise AssertionError('optional import: ' + fullname)
sys.meta_path.insert(0, BlockPlotting())
from nwsrfspy.adjustq import AdjustQ
from nwsrfspy.simulation import NwsrfsRun
from nwsrfspy.performance import Evaluation
import pandas as pd
obj = Evaluation(pd.DataFrame({'a': [1.], 'b': [2.]},
    index=pd.date_range('2000-01-01', periods=1)), 'a', 'b')
obj.plot.available()
obj.plot._resolve('data')
'''
    subprocess.run([sys.executable, "-c", script], check=True)


def test_temporal_and_mixed_unit_metadata(sfln2_model, snai1_model):
    catalog = sfln2_model.plot.available().set_index("identifier")
    assert catalog.loc["sacsnow_sf.mean", "timestamp"] == "interval_start"
    assert catalog.loc["forcings.map", "timestamp"] == "interval_end"
    assert catalog.loc["consuse_states.rfstor", "timestamp"] == "day_start"
    assert catalog.loc["consuse_states.rfstor", "temporal"] == "state"
    assert catalog.loc["consuse_states.ce", "reducer"] == "sum"
    assert catalog.loc["consuse_qadj", "units"] == "cfs"
    assert catalog.loc["consuse_qadj", "temporal"] == "daily_mean"
    assert catalog.loc["fa_factors", "units"]["mat"] == "delta_degC"
    assert catalog.loc["forcings_climo", "units"]["map"] == "mm/month"
    assert catalog.loc["pars", "units"] is None
    catalog.loc["fa_factors", "units"]["mat"] = "bad"
    assert sfln2_model.plot.available().set_index("identifier").loc[
        "fa_factors", "units"]["mat"] == "delta_degC"
    row = snai1_model.plot.available().set_index("identifier").loc["adj_table"]
    assert row.units == ("1" if snai1_model.chanloss_pars.cl_type == 1 else "cfs")


def test_evaluation_catalog_does_not_read_data(monkeypatch):
    obj = Evaluation(pd.DataFrame({"a": [1.], "b": [2.]},
                     index=pd.date_range("2000-01-01", periods=1)), "a", "b")
    def forbidden(self):
        raise AssertionError("catalog read evaluation data")
    monkeypatch.setattr(Evaluation, "data", property(forbidden))
    catalog = obj.plot.available().set_index("identifier")
    assert catalog.loc["data", "columns"] == ("a", "b")
    assert catalog.loc["observed", "temporal"] == "unknown"
