"""
Step 0. Add the Yale Climate Opinion Maps (YCOM) estimates to the county data.

The YCOM county estimates cannot be redistributed under the YPCCC terms of use,
so they are not included in this repository. Download the YCOM county-level
data yourself (see README, "Data") and run this script to rebuild the full
county file used by every later step.

Input : data/county_data_2022_public.csv  (included: PLACES, SVI and NOAA Storm
                                            Events variables, 3,144 counties)
        data/YCOM_county.csv              (NOT included: YCOM download, see README)
Output: data/county_data_2022.csv         (input of step 01)

What the script does
  1. Keeps the county rows of the YCOM file (GeoType == "county") and builds a
     5-digit FIPS code from GEOID.
  2. Takes the five risk perception indicators used in the paper and renames
     them to the names used by the analysis scripts (YCOM_COLUMNS below).
  3. Climate risk perception index (`New_Risk perception index`) = unweighted
     mean of the five indicators, on their original percentage scale.
  4. Merges them with the public county file by FIPS code and writes
     data/county_data_2022.csv with the columns in the order listed in
     data/data_dictionary.csv.

Run from the repository root:  python code/00_add_ycom.py
"""
from pathlib import Path
import sys

import pandas as pd

ROOT = Path(__file__).resolve().parents[1]
PUBLIC_FILE = ROOT / "data" / "county_data_2022_public.csv"
YCOM_FILE = ROOT / "data" / "YCOM_county.csv"
DICT_FILE = ROOT / "data" / "data_dictionary.csv"
OUT_FILE = ROOT / "data" / "county_data_2022.csv"

# Analysis name  ->  YCOM variable name(s); the first name found in the file is used
YCOM_COLUMNS = {
    "Belief_exp": ["experience", "exp"],          # personally experienced the effects of global warming
    "RiskPerceptions_futuregen": ["futuregen"],   # harm future generations
    "RiskPerceptions_harmus": ["harmUS"],         # harm people in the U.S.
    "RiskPerceptions_personal": ["personal"],     # harm me personally
    "RiskPerceptions_timing": ["timing"],         # harming people in the U.S. now / within 10 years
}
INDEX_COL = "New_Risk perception index"


def pick(columns, candidates):
    lower = {c.lower(): c for c in columns}
    for name in candidates:
        if name.lower() in lower:
            return lower[name.lower()]
    return None


pub = pd.read_csv(PUBLIC_FILE, dtype={"FIPS": str})
if not YCOM_FILE.exists():
    sys.exit(f"{YCOM_FILE.relative_to(ROOT)} not found. Download the YCOM county data first (see README).")
ycom = pd.read_csv(YCOM_FILE, encoding="latin-1")

# 1. County rows and FIPS
if "GeoType" in ycom.columns:
    ycom = ycom[ycom["GeoType"].astype(str).str.strip().str.lower() == "county"].copy()
geoid = pick(ycom.columns, ["GEOID", "FIPS"])
if geoid is None:
    sys.exit("No GEOID column found in the YCOM file. Columns: " + ", ".join(ycom.columns))
ycom["FIPS"] = pd.to_numeric(ycom[geoid], errors="coerce").astype("Int64").astype(str).str.zfill(5)

# 2. The five indicators
selected = {}
for target, candidates in YCOM_COLUMNS.items():
    src = pick(ycom.columns, candidates)
    if src is None:
        sys.exit(f"None of {candidates} found for {target}. Edit YCOM_COLUMNS. "
                 "Columns in the YCOM file: " + ", ".join(ycom.columns))
    selected[target] = src
ycom = ycom[["FIPS"] + list(selected.values())].rename(columns={v: k for k, v in selected.items()})

# 3. Climate risk perception index
ycom[INDEX_COL] = ycom[list(YCOM_COLUMNS)].mean(axis=1)

# 4. Merge and write
df = pub.merge(ycom, on="FIPS", how="left", validate="one_to_one")
missing = df[list(YCOM_COLUMNS)].isna().any(axis=1)
if missing.any():
    print("Counties without YCOM estimates:", df.loc[missing, ["FIPS", "county_name", "StateAbbr"]].to_string(index=False))
    sys.exit("Some counties did not match. Check that the YCOM release uses the same county units "
             "(including Connecticut's planning regions, FIPS 09110-09190).")

order = pd.read_csv(DICT_FILE)["variable"].tolist()
df = df[[c for c in order if c in df.columns]]
df.to_csv(OUT_FILE, index=False)
print(f"Saved {OUT_FILE.relative_to(ROOT)}: {df.shape[0]} counties, {df.shape[1]} columns "
      f"(YCOM columns used: {selected})")
