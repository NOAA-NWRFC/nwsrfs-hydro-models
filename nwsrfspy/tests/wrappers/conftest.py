"""Shared valid and malformed zone and reach labels."""
import numpy as np
import pytest


@pytest.fixture(params=[
    np.array(['upper', 'lower']), ['upper', 'lower'], ('upper', 'lower'),
    np.array([10, 20]),
])
def names(request):
    return request.param


@pytest.fixture(params=[
    ('upper', 'one-dimensional'),
    (np.array('upper'), 'one-dimensional'),
    ([['upper'], ['lower']], 'one-dimensional'),
    ([], 'same length'),
    (['upper'], 'same length'),
    (['upper', 'middle', 'lower'], 'same length'),
])
def invalid_labels(request):
    return request.param
