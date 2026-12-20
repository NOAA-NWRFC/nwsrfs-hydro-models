"""Compatibility imports for the former package name through the 1.x series."""

import sys
import warnings
from importlib import import_module

import nwsrfspy

warnings.warn(
    "nwsrfs_py is deprecated as of 1.1.0 and will be removed in 2.0.0. "
    "Use nwsrfspy instead.",
    DeprecationWarning,
    stacklevel=2,
)

# Share module objects so mixed imports preserve class identity and load
# the compiled Fortran extension only once.
for name in (
    "simulation",
    "adjustq",
    "performance",
    "plots",
    "data",
    "_utils",
    "wrapper",
    "wrapper.nwsrfs_f2py_wrapper",
    "wrapper.nwsrfs_src",
):
    sys.modules[f"{__name__}.{name}"] = import_module(f"nwsrfspy.{name}")

sys.modules[__name__] = nwsrfspy
