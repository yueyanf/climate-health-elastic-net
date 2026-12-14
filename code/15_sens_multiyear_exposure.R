# ============================================================
# Sensitivity analysis: 2020-2022 mean extreme weather exposure
# Produces Supplementary Table 15.
#
# Multi-year exposure input (see README, "Multi-year exposure data"):
#   data/NOAA_disaster_9types_county_by_year_2018_2022.csv
#   County-by-year durations of the same eight hazard types, built from the
#   NOAA Storm Events files for 2018-2022 in a separate processing step
#   (forecast-zone events assigned to counties by area overlay). Because the
#   processing differs from that of the main 2022 data, its 2022 values do
#   not reproduce the main 2022 durations exactly.
#
# Design, so that only the exposure WINDOW differs in the key comparison:
#   (1) Main 2022          - main-analysis durations (reference)
#   (2) Alternative 2022   - 2022 durations from the multi-year file
#   (3) 2020-2022 mean     - annual mean of 2020-2022 durations, same file
#   Key comparison (Supplementary Table 15): (2) vs (3).
#   (1) vs (2) shows the effect of the processing alone.
#
# - Connecticut is excluded from all three versions: the main data use the
#   2022 planning regions (09110-09190), whereas earlier years use the
#   former counties. This leaves 3,100 counties in every version.
# - Each weather variable is z-scored (population SD) across the 3,100
#   analysis counties. SV, CRP and outcomes are taken unchanged from
#   data/county_data_2022_model.csv.
# - Main-model settings: alpha = 0.5, lambda by the 1-SE rule, CRP
#   unpenalized, SV + weather coefficients >= 0. Same 10 CV folds for all
#   three versions.
#
# Run from the repository root.
# ============================================================

library(glmnet)
library(readr)
library(dplyr)
library(tidyr)
library(tibble)
library(openxlsx)

# ------------------------------------------------------------
# 1. CONFIG
# ------------------------------------------------------------

FILE_STD  <- "data/county_data_2022_model.csv"   # standardized analysis file (step 01)
FILE_RAW  <- "data/county_data_2022.csv"         # raw 2022 hours (main analysis)

NOAA_MULTIYEAR_FILE <- "data/NOAA_disaster_9types_county_by_year_2018_2022.csv"   # see README
YEARS <- 2020:2022                     # 3-year window

YEAR_KEEP    <- 2022
DROP_STATES  <- c("AK", "HI")
ALPHA_EN     <- 0.5
CV_FOLDS     <- 10
N_LAMBDAS    <- 200
MAX_ITER     <- 300000
RANDOM_STATE <- 0
MIN_COEF_THRESHOLD <- 1e-8

VERSIONS <- c("Main 2022", "Alternative 2022", "2020-2022 mean")

OUTPUT_DIR <- "output/sens_multiyear_exposure"
dir.create(OUTPUT_DIR, showWarnings = FALSE, recursive = TRUE)
EXPORT_XLSX <- file.path(OUTPUT_DIR, "Multiyear_exposure_results.xlsx")

options(stringsAsFactors = FALSE, width = 200)

# ------------------------------------------------------------
# 2. VARIABLES / LABELS
# ------------------------------------------------------------
Y_LABELS <- c(
  "CHD_CrudePrev" = "CHD", "STROKE_CrudePrev" = "Stroke",
  "DIABETES_CrudePrev" = "Diabetes", "OBESITY_CrudePrev" = "Obesity",
  "CASTHMA_CrudePrev" = "Asthma", "COPD_CrudePrev" = "COPD",
  "ARTHRITIS_CrudePrev" = "Arthritis", "CANCER_CrudePrev" = "Cancer",
  "DEPRESSION_CrudePrev" = "Depression", "MHLTH_CrudePrev" = "Mental distress",
  "COGNITION_CrudePrev" = "Cognitive disability", "SLEEP_CrudePrev" = "Short sleep"
)
Y_CANDIDATES <- names(Y_LABELS)

BASE_X <- "New_Risk perception index"
DISASTER_VARS <- c(
  "Extreme_Cold_Disaster_DURATION_HOURS", "Extreme_Heat_Disaster_DURATION_HOURS",
  "Floods_Disaster_DURATION_HOURS", "Precipitation_Extremes_Disaster_DURATION_HOURS",
  "Tropical_cyclones_Disaster_DURATION_HOURS", "Wildfires_Disaster_DURATION_HOURS",
  "Winter_Storms_Disaster_DURATION_HOURS", "Severe_convective_storms_Disaster_DURATION_HOURS"
)
SOCIOECON_VARS <- c(
  "EP_POV150", "EP_UNEMP", "EP_HBURD", "EP_NOHSDP", "EP_UNINSUR", "EP_AGE65",
  "EP_DISABL", "EP_SNGPNT", "EP_MINRTY", "EP_MUNIT", "EP_MOBILE", "EP_CROWD", "EP_NOVEH"
)
X_POOL <- c(BASE_X, DISASTER_VARS, SOCIOECON_VARS)

X_LABELS <- c(
  "New_Risk perception index" = "Climate risk perception",
  "Extreme_Cold_Disaster_DURATION_HOURS" = "Extreme cold",
  "Extreme_Heat_Disaster_DURATION_HOURS" = "Extreme heat",
  "Floods_Disaster_DURATION_HOURS" = "Floods",
  "Precipitation_Extremes_Disaster_DURATION_HOURS" = "Precipitation",
  "Tropical_cyclones_Disaster_DURATION_HOURS" = "Tropical cyclones",
  "Wildfires_Disaster_DURATION_HOURS" = "Wildfires",
  "Winter_Storms_Disaster_DURATION_HOURS" = "Winter storms",
  "Severe_convective_storms_Disaster_DURATION_HOURS" = "Severe convective storms",
  "EP_POV150" = "Poverty", "EP_UNEMP" = "Unemployment", "EP_HBURD" = "Housing burden",
  "EP_NOHSDP" = "Low education", "EP_UNINSUR" = "Uninsured", "EP_AGE65" = "Older adults (≥65)",
  "EP_DISABL" = "Disability", "EP_SNGPNT" = "Single-parent household",
  "EP_MINRTY" = "Minority status", "EP_MUNIT" = "Multi-unit housing",
  "EP_MOBILE" = "Mobile homes", "EP_CROWD" = "Crowded housing", "EP_NOVEH" = "No vehicle"
)
lab <- function(v) unname(X_LABELS[v])

# ------------------------------------------------------------
# 3. HELPERS
# ------------------------------------------------------------
z_pop <- function(x) (x - mean(x)) / sqrt(mean((x - mean(x))^2))

choose_lambda_1se <- function(cvfit) {
  idx_min   <- which.min(cvfit$cvm)
  threshold <- cvfit$cvm[idx_min] + cvfit$cvsd[idx_min]
  idx_1se   <- which(cvfit$cvm <= threshold)[1]
  list(lambda = cvfit$lambda[idx_1se], cvm = cvfit$cvm[idx_1se])
}

pf <- setNames(rep(1, length(X_POOL)), X_POOL); pf[BASE_X] <- 0
ll <- setNames(rep(-Inf, length(X_POOL)), X_POOL); ll[c(DISASTER_VARS, SOCIOECON_VARS)] <- 0

fit_main <- function(X, y, foldid) {
  cvf <- cv.glmnet(X, y, family = "gaussian", alpha = ALPHA_EN, foldid = foldid,
                   nlambda = N_LAMBDAS, standardize = FALSE, intercept = TRUE,
                   maxit = MAX_ITER, penalty.factor = pf, lower.limits = ll)
  rule <- choose_lambda_1se(cvf)
  b <- as.matrix(coef(cvf$glmnet.fit, s = rule$lambda))[, 1]
  list(rule = rule, coef = b[X_POOL])
}

# ------------------------------------------------------------
# 4. DATA
# ------------------------------------------------------------
# Main standardized file: SV, CRP and outcomes are used as they are
std <- read_csv(FILE_STD, show_col_types = FALSE) %>%
  filter(Year == YEAR_KEEP, !StateAbbr %in% DROP_STATES, StateAbbr != "CT") %>%
  mutate(FIPS = as.integer(FIPS))

# Main raw 2022 durations (re-standardized below on the same counties)
raw_main <- read_csv(FILE_RAW, show_col_types = FALSE) %>%
  filter(Year == YEAR_KEEP) %>%
  mutate(FIPS = as.integer(FIPS)) %>%
  select(FIPS, all_of(DISASTER_VARS))

# Multi-year file: county x year; missing county-years = 0 hours
noaa <- read_csv(NOAA_MULTIYEAR_FILE, show_col_types = FALSE) %>%
  mutate(FIPS = as.integer(FIPS)) %>%
  filter(Year %in% YEARS) %>%
  select(FIPS, Year, all_of(DISASTER_VARS))
cat("Years found in NOAA file:", paste(sort(unique(noaa$Year)), collapse = ", "), "\n")

grid <- expand_grid(FIPS = std$FIPS, Year = YEARS) %>%
  left_join(noaa, by = c("FIPS", "Year")) %>%
  mutate(across(all_of(DISASTER_VARS), ~ replace_na(.x, 0)))

alt22  <- grid %>% filter(Year == 2022) %>% select(FIPS, all_of(DISASTER_VARS))
mean3y <- grid %>% group_by(FIPS) %>%
  summarise(across(all_of(DISASTER_VARS), mean), .groups = "drop")

missing_in_noaa <- setdiff(std$FIPS, unique(noaa$FIPS))
cat("Analysis counties:", nrow(std), "| not found in NOAA file (set to 0):",
    length(missing_in_noaa), "\n")

# Raw exposure, one data frame per version, same county order as std
raw_versions <- list(
  "Main 2022"        = raw_main,
  "Alternative 2022" = alt22,
  "2020-2022 mean"   = mean3y
)
raw_versions <- lapply(raw_versions, function(d) d[match(std$FIPS, d$FIPS), ])
stopifnot(all(sapply(raw_versions, function(d) all(d$FIPS == std$FIPS))))

# Analysis data per version: weather replaced by its z-score on these counties
data_versions <- lapply(raw_versions, function(d) {
  w <- d %>% select(all_of(DISASTER_VARS)) %>% mutate(across(everything(), z_pop))
  bind_cols(std %>% select(-all_of(DISASTER_VARS)), w)
})

# ------------------------------------------------------------
# 5. HOW SIMILAR ARE THE EXPOSURE VERSIONS? (raw hours, Spearman)
# ------------------------------------------------------------
rv <- raw_versions
similarity <- tibble(
  Hazard = lab(DISASTER_VARS),
  `Spearman: alt 2022 vs 3-yr mean` = sapply(DISASTER_VARS, function(v)
    cor(rv[["Alternative 2022"]][[v]], rv[["2020-2022 mean"]][[v]], method = "spearman")),
  `Spearman: main 2022 vs alt 2022` = sapply(DISASTER_VARS, function(v)
    cor(rv[["Main 2022"]][[v]], rv[["Alternative 2022"]][[v]], method = "spearman")),
  `% zero: main 2022` = sapply(DISASTER_VARS, function(v) 100 * mean(rv[["Main 2022"]][[v]] == 0)),
  `% zero: alt 2022`  = sapply(DISASTER_VARS, function(v) 100 * mean(rv[["Alternative 2022"]][[v]] == 0)),
  `% zero: 3-yr mean` = sapply(DISASTER_VARS, function(v) 100 * mean(rv[["2020-2022 mean"]][[v]] == 0))
) %>% mutate(across(where(is.numeric), ~ round(.x, 3)))

# ------------------------------------------------------------
# 6. FIT: three exposure versions, identical folds
# ------------------------------------------------------------
rows <- list(); coef_rows <- list()
for (y in Y_CANDIDATES) {
  y_lab <- unname(Y_LABELS[y])
  set.seed(RANDOM_STATE)
  foldid <- sample(rep(seq_len(CV_FOLDS), length.out = nrow(std)))   # same folds for all versions
  for (version in VERSIONS) {
    d  <- data_versions[[version]]
    keep <- complete.cases(d[, c(y, X_POOL)])
    stopifnot(all(keep))                                            # all variables complete
    X  <- as.matrix(d[, X_POOL]); storage.mode(X) <- "double"
    yv <- as.numeric(d[[y]])
    f  <- fit_main(X, yv, foldid)
    b  <- f$coef
    wx <- DISASTER_VARS[b[DISASTER_VARS] > MIN_COEF_THRESHOLD]
    pos <- b[setdiff(X_POOL, BASE_X)]
    rows[[length(rows) + 1]] <- tibble(
      Outcome = y_lab, Exposure = version, N = nrow(X),
      CV_R2 = 1 - f$rule$cvm / mean((yv - mean(yv))^2),
      CRP = unname(b[BASE_X]),
      n_SV = sum(b[SOCIOECON_VARS] > MIN_COEF_THRESHOLD),
      n_weather = length(wx),
      Weather_retained = if (length(wx)) paste0(lab(wx), " (", sprintf("%.3f", b[wx]), ")", collapse = ", ") else "None",
      Largest = lab(names(pos)[which.max(pos)])
    )
    coef_rows[[paste(y, version)]] <- tibble(Outcome = y_lab, Exposure = version,
                                             Predictor = lab(X_POOL), coef = round(unname(b), 3))
  }
  cat("Done:", y_lab, "\n")
}
res <- bind_rows(rows) %>%
  mutate(Outcome = factor(Outcome, levels = unname(Y_LABELS)),
         Exposure = factor(Exposure, levels = VERSIONS))

# ------------------------------------------------------------
# 7. TABLES
# ------------------------------------------------------------
supp_table <- res %>%
  select(Outcome, Exposure, CRP, CV_R2, n_weather, Weather_retained, Largest) %>%
  mutate(across(c(CRP, CV_R2), ~ round(.x, 3))) %>%
  pivot_wider(names_from = Exposure,
              values_from = c(CRP, CV_R2, n_weather, Weather_retained, Largest),
              names_glue = "{.value} ({Exposure})") %>%
  arrange(Outcome)

coefs_wide <- bind_rows(coef_rows) %>%
  mutate(coef = ifelse(abs(coef) < MIN_COEF_THRESHOLD, NA, coef)) %>%
  pivot_wider(names_from = c(Outcome, Exposure), values_from = coef, names_sep = " | ")

by_v <- split(res, res$Exposure)
pair <- function(f) paste(sapply(VERSIONS, function(v) f(by_v[[v]])), collapse = " / ")
text_numbers <- tibble(
  Item = c("Versions (in order)", "Years averaged", "N counties (CT excluded)",
           "Models with >=1 weather predictor",
           "Total weather predictors retained",
           "Largest coefficient is an SV indicator",
           "CRP negative",
           "CV R2 range",
           "Max |CV R2 difference|, 3-yr mean - alt 2022",
           "Max |CV R2 difference|, alt 2022 - main 2022"),
  Value = c(paste(VERSIONS, collapse = " / "),
            paste(range(YEARS), collapse = "-"),
            as.character(nrow(std)),
            pair(function(d) sum(d$n_weather > 0)),
            pair(function(d) sum(d$n_weather)),
            pair(function(d) sum(d$Largest %in% lab(SOCIOECON_VARS))),
            pair(function(d) sum(d$CRP < -MIN_COEF_THRESHOLD)),
            pair(function(d) paste0(sprintf("%.3f", min(d$CV_R2)), "-", sprintf("%.3f", max(d$CV_R2)))),
            sprintf("%.3f", max(abs(by_v[["2020-2022 mean"]]$CV_R2 - by_v[["Alternative 2022"]]$CV_R2))),
            sprintf("%.3f", max(abs(by_v[["Alternative 2022"]]$CV_R2 - by_v[["Main 2022"]]$CV_R2))))
)

print(similarity, width = Inf)
print(supp_table, n = Inf, width = Inf)
print(text_numbers, n = Inf, width = Inf)

# ------------------------------------------------------------
# 8. EXPORT
# ------------------------------------------------------------
wb <- createWorkbook()
addWorksheet(wb, "Supp_Table_multiyear");   writeData(wb, "Supp_Table_multiyear", supp_table)
addWorksheet(wb, "Numbers_for_text");       writeData(wb, "Numbers_for_text", text_numbers)
addWorksheet(wb, "Exposure_similarity");    writeData(wb, "Exposure_similarity", similarity)
addWorksheet(wb, "Full_coefficients");      writeData(wb, "Full_coefficients", coefs_wide)
addWorksheet(wb, "Details");                writeData(wb, "Details", res)
saveWorkbook(wb, EXPORT_XLSX, overwrite = TRUE)
cat("Saved:", EXPORT_XLSX, "\n")
