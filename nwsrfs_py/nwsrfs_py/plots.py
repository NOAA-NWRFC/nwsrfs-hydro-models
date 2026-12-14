"""Thin plotting accessors; source discovery requires no plotting dependency.

Pure time-series preparation is internal; rendering is not implemented yet.
"""

import pandas as pd

from ._plot_sources import _adapters, _resolve


class PlotAccessor:
    """Source catalog bound to a model or evaluation, without caching its data.

    Obtain this accessor through the parent's ``.plot`` property.
    """

    def __init__(self, parent, kind):
        self._parent = parent
        self._kind = kind

    def available(self):
        """Return registered source metadata without calculating model outputs.

        Returns
        -------
        pandas.DataFrame
            One row per identifier, including availability, units, temporal
            semantics, default reducer/style, and known columns. Unknown columns
            are None. Lookup sources are reserved for recipes, not time series.
            Editing the returned catalog does not change adapter metadata.
        """
        return pd.DataFrame([source.metadata() for source in
                             _adapters(self._parent, self._kind).values()])

    def _resolve(self, sources):
        """Resolve names for internal plotting consumers; not a data-export API."""
        return _resolve(self._parent, self._kind, sources)
