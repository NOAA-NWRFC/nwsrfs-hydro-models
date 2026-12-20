import pytest

from nwsrfs_py import simulation


@pytest.fixture(scope="session")
def nrkw1_model():
    """Provides a pre-loaded NRKW1 model instance to any test."""
    return simulation.NwsrfsRun.load_example('NRKW1')


@pytest.fixture(scope="session")
def sfln2_model():
    """Provides a pre-loaded SFLN2 model instance."""
    return simulation.NwsrfsRun.load_example('SFLN2')


# Cache the three-hour, no-snow example for configuration and forcing tests.
@pytest.fixture(scope="session")
def dsbt2_model():
    return simulation.NwsrfsRun.load_example('DSBT2')


# Cache the area-elevation example for precipitation typing and parameter updates.
@pytest.fixture(scope="session")
def fsso3_model():
    return simulation.NwsrfsRun.load_example('FSSO3')


# Cache the shared gamma hydrograph example; mutation tests copy it before use.
@pytest.fixture(scope="session")
def wchw1_model():
    return simulation.NwsrfsRun.load_example('WCHW1')


# Cache the shared supplied-ordinate example; mutation tests copy it before use.
@pytest.fixture(scope="session")
def wgcm8_model():
    return simulation.NwsrfsRun.load_example('WGCM8')


# Cache the two-zone area-elevation example for configuration and precipitation tests.
@pytest.fixture(scope="session")
def sakw1_model():
    return simulation.NwsrfsRun.load_example('SAKW1')


# Cache the routing-only example with channel losses; mutation tests copy it first.
@pytest.fixture(scope="session")
def snai1_model():
    return simulation.NwsrfsRun.load_example('SNAI1')


@pytest.fixture(scope="session")
def nrkw1_evaluation(request, nrkw1_model):
    """Share aligned pairs across read-only evaluation and plotting tests."""
    source = request.param
    if source == "adjustq":
        with pytest.warns(UserWarning, match="contains 1 missing timestep"):
            return source, nrkw1_model.evaluation(observations=source)
    return source, nrkw1_model.evaluation(observations=source)
