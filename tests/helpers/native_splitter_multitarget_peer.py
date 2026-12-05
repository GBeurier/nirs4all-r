"""Independent Python n4m oracle for the two-target R SPXY-family fixture."""

import json

import numpy as np

from n4m.model_selection.splitters import SPXY, SPXYFold, SPXYGroupFold


samples = np.arange(1, 31)
X = np.column_stack((samples, samples * 7 % 13)).astype(float)
Y = np.column_stack((samples % 11, samples * 5 % 7)).astype(float)
groups = np.repeat(np.arange(1, 16), 2)

cases = {"spxy:1": SPXY(test_size=0.25).split(X, Y)}
for fold in range(3):
    cases[f"spxy_fold:{fold + 1}"] = SPXYFold(n_splits=3, y_metric=1).split_fold(
        X, Y, fold
    )
    cases[f"spxy_group_fold:{fold + 1}"] = SPXYGroupFold(
        n_splits=3, y_metric=1, aggregation=0
    ).split_fold(X, Y, groups, fold)
print(
    json.dumps(
        {
            key: {"train": train.tolist(), "test": test.tolist()}
            for key, (train, test) in cases.items()
        }
    )
)
