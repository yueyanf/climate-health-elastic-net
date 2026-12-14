# Climate risk perception, social vulnerability and extreme weather exposure in county-level health

Code for:

> **Beyond extreme weather exposure: Climate risk perception and social vulnerability in physical and mental health.**
>
> Yueyang Feng<sup>1,4</sup>, Yu-Bo Wang<sup>2</sup>, Chien-fei Chen<sup>3,4,\*</sup>
>
> <sup>1</sup> Department of Psychology, Clemson University, Clemson, SC, USA
>
> <sup>2</sup> School of Mathematical and Statistical Sciences, Clemson University, Clemson, SC, USA
>
> <sup>3</sup> Department of Sociology, Anthropology and Criminal Justice, Clemson University, Clemson, SC, USA
>
> <sup>4</sup> Greater Resilience, Innovation & Transformation (GRIT) Lab, Department of Sociology, Anthropology, and Criminal Justice, Clemson University, Clemson, SC, USA
>
> The analysis models 12 physical and mental health outcomes in 3,109 contiguous U.S. counties (2022) with a constrained Elastic Net. Predictors are climate risk perception, 13 social vulnerability indicators and the duration of 8 types of extreme weather.

## Repository structure

```         
climate-health-elastic-net/
├── README.md
├── LICENSE                      MIT licence (code)
├── climate-health-elastic-net.Rproj
├── data/
│   ├── data_dictionary.csv          description of every column the scripts need
│   ├── county_data_2022.csv         NOT included (build it, see "Data")
│   ├── county_data_2022_model.csv   NOT included (created by step 01)
│   ├── Ruralurbancontinuumcodes2023.csv                  NOT included (download, see below; step 09b)
│   ├── NOAA_disaster_9types_county_by_year_2018_2022.csv NOT included (build it, see below; step 15)
│   └── shapefiles/                  county boundaries (download, see below)
├── code/                        scripts, numbered in the order they should be run
└── output/                      created by the scripts (not tracked)
```

## Data

The data are not redistributed in this repository. All inputs are publicly available from the original providers, and their use is subject to each provider's terms:

| Data | Variables used | Source |
|------------------------|------------------------|------------------------|
| CDC PLACES: Local Data for Better Health (2022 estimates) | Crude and age-adjusted prevalence of the 12 health outcomes | <https://www.cdc.gov/places/index.html> |
| Yale Climate Opinion Maps (YCOM), 2022 | Five county-level risk perception indicators | <https://climatecommunication.yale.edu/visualizations-data/ycom-us/> |
| CDC/ATSDR Social Vulnerability Index (SVI), 2022 | 13 social vulnerability indicators (EP\_ variables) | <https://www.atsdr.cdc.gov/place-health/php/svi/svi-data-documentation-download.html> |
| NOAA Storm Events Database, 2022 (main analysis) and 2018–2022 (sensitivity analysis, step 15) | Duration of 8 types of extreme weather | <https://www.ncei.noaa.gov/access/storm-events-database/> |
| USDA ERS Rural-Urban Continuum Codes, 2023 (sensitivity analysis, step 09b) | Metropolitan (codes 1–3) vs nonmetropolitan (codes 4–9) counties | <https://www.ers.usda.gov/data-products/rural-urban-continuum-codes> |

To run the code, build `data/county_data_2022.csv` with one row per county and the columns listed in `data/data_dictionary.csv` (values on their original scale):

1.  Merge the four sources by 5-digit county FIPS code, using the PLACES county list as the base.
2.  Climate risk perception index (`New_Risk perception index`): the unweighted mean of the five YCOM indicators (personal experience of global warming, perceived harm to future generations, perceived harm to people in the U.S., perceived personal harm and perceived timing of impacts), on their original percentage scale.
3.  Extreme weather duration, as described in the Methods of the paper: for each Storm Events record, duration is the difference between its begin and end times; durations are summed by county and hazard type. Events reported for National Weather Service forecast zones are assigned to the counties within the zone. Counties with no recorded events have zero hours.
4.  Keep all counties, including Alaska and Hawaii. Step 01 standardizes the variables over all counties in the file, and every analysis script then excludes Alaska and Hawaii, leaving the 3,109 contiguous U.S. counties used in the models.

Then run `python code/01_prepare_model_data.py` to create `data/county_data_2022_model.csv`.

### Data for the sensitivity analyses

**Urban–rural status (step 09b).** Download the 2023 Rural-Urban Continuum Codes (CSV) from the USDA ERS page above and save it as `data/Ruralurbancontinuumcodes2023.csv`. The script reads the `RUCC_2023` attribute from the long-format file. The 2023 codes use Connecticut's nine planning regions, as do the 2022 analysis data, so all 3,109 counties match.

**Multi-year exposure (step 15).** Step 15 needs `data/NOAA_disaster_9types_county_by_year_2018_2022.csv`, with one row per county and year and the columns `FIPS`, `Year` and the eight `*_Disaster_DURATION_HOURS` variables listed in `data/data_dictionary.csv` (hours). It was built from the NOAA Storm Events detail files for 2018–2022 (<https://www.ncei.noaa.gov/pub/data/swdi/stormevents/csvfiles/>) in a separate processing step:

1.  Keep land records in the contiguous United States and map NOAA event types to the eight hazard categories (Supplementary Table 2).
2.  Assign county-coded records (`CZ_TYPE = "C"`) to their county FIPS code. Assign forecast-zone records (`CZ_TYPE = "Z"`) to the counties they overlap in the National Weather Service public forecast zone boundaries, removing small boundary slivers; zones missing from the boundary file are matched to counties by name where possible.
3.  For each county, year and hazard category, sum event durations (end time minus begin time, in hours). Counties with no recorded events have zero hours.

Because this processing differs from that of the main 2022 data, its 2022 values do not reproduce the main 2022 durations exactly; step 15 therefore compares the 2020–2022 mean with 2022 exposure from the same file. Earlier years use Connecticut's former counties, so Connecticut is excluded in step 15 (3,100 counties).

### County boundaries (needed only for the maps)

Scripts `07` and `14` need the U.S. Census Bureau TIGER/Line 2023 county shapefile. Download `tl_2023_us_county.zip` from <https://www2.census.gov/geo/tiger/TIGER2023/COUNTY/>, unzip it and place the files in:

```         
data/shapefiles/tl_2023_us_county/tl_2023_us_county.shp
```

## Requirements

- **R** (the analyses were run with R 4.5.2), with the packages `glmnet`, `readr`, `dplyr`, `tidyr`, `tibble`, `purrr`, `stringr`, `openxlsx`, `car`, `ggplot2`, `patchwork`, `scales`, `readxl`, `sf`, `tidyverse` and (optional) `ragg`.

  ``` r
  install.packages(c("glmnet", "readr", "dplyr", "tidyr", "tibble", "purrr", "stringr",
                     "openxlsx", "car", "ggplot2", "patchwork", "scales", "readxl",
                     "sf", "tidyverse", "ragg"))
  ```

- **Python 3** with `pandas` and `numpy` (step 01 only).

Figures use the Arial font.

## How to run

Open `climate-health-elastic-net.Rproj` in RStudio, or set the working directory to the repository root. Every script reads from `data/` and writes to its own folder in `output/`. Run the scripts in numerical order (`09b` runs after `09`). Steps 07, 10 and 14 use outputs of earlier steps.

| Script | What it does | Paper |
|------------------------|------------------------|------------------------|
| `01_prepare_model_data.py` | Transforms the county data: outcomes → log(prevalence/100) → z-score; SVI and YCOM indicators → proportion → z-score; climate risk perception and weather hours → z-score. z-scores use all counties in the file and the population SD. Writes `county_data_2022_model.csv`. | Methods |
| `02_fig1_descriptives.R` | County-level distributions | Fig. 1 |
| `03_supp_fig2_correlations.R` | Pearson correlations, social vulnerability × health outcomes | Supplementary Fig. 2 |
| `04_supp_table3_vif.R` | Variance inflation factors | Supplementary Table 3 |
| `05_elastic_net_main.R` | **Main analysis.** Constrained Elastic Net (α = 0.5, λ by the 1-SE rule, 10-fold CV, seed 0) | Table 1, Table 2, Supplementary Figs. 3–4 |
| `06_alpha_search.R` | Grid search over α | Supplementary Fig. 5, Supplementary Tables 7–8 |
| `07_fig2_health_burden_maps.R` | Health burden score maps (uses output of 05) | Fig. 2 |
| `08_sens_unconstrained.R` | Sensitivity analysis without the nonnegativity constraint | Supplementary Table 9 |
| `09_sens_census_region.R` | Models refitted within each U.S. Census region (bootstrap intervals) | Supplementary Table 10 (regions) |
| `09b_sens_urban_rural.R` | Models refitted within metropolitan and nonmetropolitan counties (bootstrap intervals) | Supplementary Table 10 (metropolitan / nonmetropolitan) |
| `10_supp_fig6_region_plot.R` | Plot of the stratum-specific coefficients: a) regions, b) urban–rural status (uses outputs of 09 and 09b) | Supplementary Fig. 6 |
| `11_model_fit_domains.R` | Cross-validated R² and comparison of predictor domains | Table 1 (CV R²), Supplementary Table 11 |
| `12_sens_age_adjusted.R` | Sensitivity analysis with age-adjusted prevalence | Supplementary Tables 12–13 |
| `13_crp_index_check.R` | Construction and reliability of the climate risk perception index | Supplementary Table 5 |
| `14_observed_vs_predicted.R` | Agreement between health burden scores and observed prevalence (uses output of 07) | Supplementary Table 14, Supplementary Fig. 7 |
| `15_sens_multiyear_exposure.R` | Sensitivity analysis with 2020–2022 mean extreme weather exposure | Supplementary Table 15 |

Notes:

- Run R in a UTF-8 locale (the default on macOS and Windows). Some column names contain the characters Δ and ².
- `06_alpha_search.R` also refits the models with the α selected by the grid search. Those refits are a diagnostic only. The main results use α = 0.5 (`05_elastic_net_main.R`).

## Licence

Code: MIT licence (see `LICENSE`). No data are distributed; use of the original data is subject to the terms of each source.

## Contact

Yueyang Feng, Clemson University, yueyanf\@clemson.edu
