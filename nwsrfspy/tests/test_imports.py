"""Check the 1.x compatibility imports in fresh interpreters."""

import subprocess
import sys

import pytest


@pytest.mark.parametrize("legacy_first", [True, False])
def test_legacy_imports(legacy_first):
    """Both spellings must share classes and the compiled extension."""
    script = """
import warnings

with warnings.catch_warnings(record=True) as caught:
    warnings.simplefilter("ignore")
    warnings.filterwarnings("always", ".*nwsrfs_py", DeprecationWarning)
    if not LEGACY_FIRST:
        from nwsrfspy import simulation
        assert not caught
    import nwsrfs_py
    from nwsrfs_py import nwsrfs
    from nwsrfs_py.simulation import NwsrfsRun
    from nwsrfs_py.adjustq import AdjustQ
    import nwsrfs_py.wrapper.nwsrfs_src as legacy_extension
    import nwsrfspy
    from nwsrfspy import simulation, adjustq
    import nwsrfspy.wrapper.nwsrfs_src as extension

assert len(caught) == 1, caught
warning = caught[0]
assert warning.category is DeprecationWarning
assert warning.filename == "<string>"
assert all(s in str(warning.message) for s in ("nwsrfs_py", "nwsrfspy", "2.0.0"))
assert nwsrfs_py is nwsrfspy
assert nwsrfs is nwsrfspy.nwsrfs
assert NwsrfsRun is simulation.NwsrfsRun
assert AdjustQ is adjustq.AdjustQ
assert legacy_extension is extension
"""
    code = f"LEGACY_FIRST = {legacy_first}\n" + script
    subprocess.run([sys.executable, "-c", code], check=True)
