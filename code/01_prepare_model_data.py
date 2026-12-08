"""
Step 1. Prepare the modelling dataset.

Input : data/county_data_2022.csv   (raw county values, 3,144 counties)
Output: data/county_data_2022_model.csv

Transformations (computed over all 3,144 counties in the file; Alaska and
Hawaii are dropped later, inside each analysis script):
  * Health outcomes (*_CrudePrev, *_AdjPrev, in %):
        p = prevalence / 100  ->  log(p)  ->  z-score
  * Social vulnerability (EP_*) and YCOM indicators (in %):
        p = value / 100       ->  z-score
  * Climate risk perception index and extreme weather hours:
        z-score
z-scores use the population standard deviation (ddof = 0).

Run from the repository root:  python code/01_prepare_model_data.py
"""
from pathlib import Path

import numpy as np
import pandas as pd

ROOT = Path(__file__).resolve().parents[1]
IN_FILE = ROOT / "data" / "county_data_2022.csv"
OUT_FILE = ROOT / "data" / "county_data_2022_model.csv"

ID_COLS = ["FIPS", "county_name", "StateAbbr", "Year"]
EPS = 1e-6


def zscore(x: pd.Series) -> pd.Series:
    x = pd.to_numeric(x, errors="coerce")
    return (x - x.mean()) / x.std(ddof=0)


df = pd.read_csv(IN_FILE, dtype={"FIPS": str})

prev_cols = [c for c in df.columns if c.endswith(("_CrudePrev", "_AdjPrev"))]
pct_cols = [c for c in df.columns if c.startswith(("EP_", "Belief_", "RiskPerceptions_"))]
other_cols = [c for c in df.columns if c not in ID_COLS + prev_cols + pct_cols]

for c in prev_cols:
    p = (df[c] / 100.0).clip(lower=EPS, upper=1 - EPS)
    df[c] = zscore(np.log(p))

for c in pct_cols:
    df[c] = zscore((df[c] / 100.0).clip(0.0, 1.0))

for c in other_cols:
    df[c] = zscore(df[c])

df.to_csv(OUT_FILE, index=False)
print(f"Saved {OUT_FILE.relative_to(ROOT)}: {df.shape[0]} counties, {df.shape[1]} columns")
