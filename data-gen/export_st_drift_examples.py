"""Export the example datasets of dalheimdall (the Python port) to CSV.

heimdall ships the same data as dalheimdall, so the examples of both packages give the
same outputs. Run from the heimdall repository root, with dalheimdall installed:

    python data-gen/export_st_drift_examples.py
    Rscript data-gen/data_gen_st_examples.R
"""
from pathlib import Path

import dalheimdall as ph

out = Path("data-gen") / "st_drift_examples"
out.mkdir(parents=True, exist_ok=True)
for name, df in ph.datasets.st_drift_examples(seed=1).items():
    df.to_csv(out / f"{name}.csv", index=False)
    print(f"{name}: {len(df)} rows -> {out / (name + '.csv')}")
