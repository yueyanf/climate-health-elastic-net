# ============================================================
# Sensitivity analysis: models refitted within metropolitan and
# nonmetropolitan counties
# Produces the metropolitan / nonmetropolitan columns of Supplementary
# Table 10 (plotted by 10_supp_fig6_region_plot.R, panel b).
#
# - Same design as 09_sens_census_region.R. Main model settings are
#   unchanged: alpha = 0.5, lambda by the 1-SE rule, CRP unpenalized,
#   SV + weather coefficients constrained to be >= 0.
# - The model is refitted (a) on all counties and (b) within metropolitan
#   and nonmetropolitan counties, classified by the 2023 USDA ERS
#   Rural-Urban Continuum Codes (RUCC 1-3 = metropolitan, 4-9 =
#   nonmetropolitan).
# - Predictors and outcomes keep their NATIONAL standardization, so CRP
#   coefficients are comparable to Table 2 and to the region models.
# - 95% intervals: bootstrap percentile intervals (200 resamples, lambda
#   fixed at the stratum's lambda_1se).
# - Input: data/Ruralurbancontinuumcodes2023.csv (download, see README).
#   The 2023 codes use Connecticut's planning regions (09110-09190), as do
#   the 2022 analysis data, so all 3,109 counties match
#   (1,180 metropolitan, 1,929 nonmetropolitan).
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

FILE_NAME <- "data/county_data_2022_model.csv"
RUCC_FILE <- "data/Ruralurbancontinuumcodes2023.csv"   # download, see README

YEAR_KEEP    <- 2022
DROP_STATES  <- c("AK", "HI")
ALPHA_EN     <- 0.5
CV_FOLDS     <- 10
N_LAMBDAS    <- 200
MAX_ITER     <- 300000
RANDOM_STATE <- 0
MIN_COEF_THRESHOLD <- 1e-8

RUN_BOOT <- TRUE
N_BOOT   <- 200

OUTPUT_DIR <- "output/sens_urban_rural"
dir.create(OUTPUT_DIR, showWarnings = FALSE, recursive = TRUE)
EXPORT_XLSX <- file.path(OUTPUT_DIR, "Urban_rural_stratified_results.xlsx")
options(stringsAsFactors = FALSE, width = 200)

# ------------------------------------------------------------
# 2. VARIABLES / LABELS (identical to the region script)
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

STRATA <- c("All counties", "Metropolitan", "Nonmetropolitan")

# ------------------------------------------------------------
# 3. HELPERS (identical to the region script)
# ------------------------------------------------------------
choose_lambda_1se <- function(cvfit) {
  idx_min   <- which.min(cvfit$cvm)
  threshold <- cvfit$cvm[idx_min] + cvfit$cvsd[idx_min]
  idx_1se   <- which(cvfit$cvm <= threshold)[1]
  list(lambda_1se = cvfit$lambda[idx_1se], cvm_1se = cvfit$cvm[idx_1se])
}

pf <- setNames(rep(1, length(X_POOL)), X_POOL); pf[BASE_X] <- 0
ll <- setNames(rep(-Inf, length(X_POOL)), X_POOL); ll[c(DISASTER_VARS, SOCIOECON_VARS)] <- 0

fit_main_settings <- function(X, y, seed) {
  set.seed(seed)
  foldid <- sample(rep(seq_len(CV_FOLDS), length.out = nrow(X)))
  cvf <- cv.glmnet(X, y, family = "gaussian", alpha = ALPHA_EN, foldid = foldid,
                   nlambda = N_LAMBDAS, standardize = FALSE, intercept = TRUE,
                   maxit = MAX_ITER, penalty.factor = pf, lower.limits = ll)
  rule <- choose_lambda_1se(cvf)
  b <- as.matrix(coef(cvf$glmnet.fit, s = rule$lambda_1se))[, 1]
  list(cvf = cvf, rule = rule, coef = b)
}

boot_crp <- function(X, y, fit, n_boot, seed) {
  set.seed(seed)
  vapply(seq_len(n_boot), function(b) {
    idx <- sample.int(nrow(X), nrow(X), replace = TRUE)
    fb <- glmnet(X[idx, ], y[idx], family = "gaussian", alpha = ALPHA_EN,
                 lambda = fit$cvf$lambda, standardize = FALSE, intercept = TRUE,
                 maxit = MAX_ITER, penalty.factor = pf, lower.limits = ll)
    as.matrix(coef(fb, s = fit$rule$lambda_1se))[BASE_X, 1]
  }, numeric(1))
}

# ------------------------------------------------------------
# 4. RUCC 2023 (handles both long and wide layouts of the ERS file)
# ------------------------------------------------------------
# The 2023 ERS file is in long format: FIPS, State, County_Name, Attribute, Value
# (Attribute = Population_2020 / RUCC_2023 / Description). Read all as text so
# FIPS keeps its leading zeros and the mixed Value column is not mis-parsed.
rucc_raw <- read_csv(RUCC_FILE, col_types = cols(.default = col_character()),
                     locale = locale(encoding = "latin1"))
if ("RUCC_2023" %in% names(rucc_raw)) {
  rucc <- rucc_raw %>% transmute(FIPS = as.integer(FIPS), RUCC = as.integer(RUCC_2023))
} else if (all(c("Attribute", "Value") %in% names(rucc_raw))) {
  rucc <- rucc_raw %>% filter(Attribute == "RUCC_2023") %>%
    transmute(FIPS = as.integer(FIPS), RUCC = as.integer(Value))
} else {
  stop("Cannot find RUCC_2023 in the file. Columns: ", paste(names(rucc_raw), collapse = ", "))
}

# ------------------------------------------------------------
# 5. DATA (same filters as the main analysis)
# ------------------------------------------------------------
df <- read_csv(FILE_NAME, show_col_types = FALSE)
if ("Year" %in% names(df)) df <- df %>% filter(Year == YEAR_KEEP)
df <- df %>% filter(!StateAbbr %in% DROP_STATES) %>%
  mutate(FIPS = as.integer(FIPS)) %>%
  left_join(rucc, by = "FIPS") %>%
  mutate(UrbanRural = ifelse(RUCC <= 3, "Metropolitan", "Nonmetropolitan"))

if (any(is.na(df$RUCC))) {
  print(df %>% filter(is.na(RUCC)) %>% select(FIPS, StateAbbr, county_name))
  stop("Some counties did not match a 2023 RUCC code (listed above).")
}
cat("Counties analysed:", nrow(df), "\n")   # should be 3,109
print(table(df$UrbanRural))

# ------------------------------------------------------------
# 6. FIT BY STRATUM
# ------------------------------------------------------------
rows <- list()
for (s in STRATA) {
  d_s <- if (s == "All counties") df else df %>% filter(UrbanRural == s)
  for (y in Y_CANDIDATES) {
    d <- d_s %>% select(all_of(c(y, X_POOL))) %>% drop_na()
    y_vec <- as.numeric(d[[y]])
    X_mat <- as.matrix(d[, X_POOL]); storage.mode(X_mat) <- "double"

    fit <- fit_main_settings(X_mat, y_vec, RANDOM_STATE)
    b_crp <- unname(fit$coef[BASE_X])

    ci <- c(NA_real_, NA_real_)
    if (RUN_BOOT) {
      draws <- boot_crp(X_mat, y_vec, fit, N_BOOT, RANDOM_STATE + 1)
      ci <- unname(quantile(draws, c(0.025, 0.975)))
    }

    rows[[length(rows) + 1]] <- tibble(
      Stratum = s, Outcome = unname(Y_LABELS[y]), N = nrow(X_mat),
      CRP_coef = b_crp, CI_low = ci[1], CI_high = ci[2],
      lambda_1se = fit$rule$lambda_1se, cvm_1se = fit$rule$cvm_1se,
      n_selected = sum(abs(fit$coef[X_POOL]) > MIN_COEF_THRESHOLD)   # includes CRP
    )
    cat("Done:", s, "-", Y_LABELS[y], "\n")
  }
}
res <- bind_rows(rows) %>%
  mutate(Stratum = factor(Stratum, levels = STRATA),
         Outcome = factor(Outcome, levels = unname(Y_LABELS)))

# ------------------------------------------------------------
# 7. TABLE (Panel B of Supplementary Table 10) + NUMBERS FOR THE TEXT
# ------------------------------------------------------------
fmt <- function(b, lo, hi) {
  ifelse(is.na(lo), sprintf("%.3f", b), sprintf("%.3f [%.3f, %.3f]", b, lo, hi))
}
n_by_stratum <- res %>% group_by(Stratum) %>% summarise(N = max(N), .groups = "drop")
supp_table <- res %>%
  mutate(cell = fmt(CRP_coef, CI_low, CI_high)) %>%
  select(Outcome, Stratum, cell) %>%
  pivot_wider(names_from = Stratum, values_from = cell) %>%
  arrange(Outcome)
names(supp_table)[-1] <- paste0(names(supp_table)[-1], " (n = ",
  n_by_stratum$N[match(names(supp_table)[-1], n_by_stratum$Stratum)], ")")

summ <- res %>% filter(Stratum != "All counties") %>%
  group_by(Stratum) %>%
  summarise(
    N = max(N),
    n_negative = sum(CRP_coef < -MIN_COEF_THRESHOLD),
    n_interval_below_0 = sum(CI_high < 0, na.rm = TRUE),
    n_positive = sum(CRP_coef > MIN_COEF_THRESHOLD),
    median_coef = median(CRP_coef),
    outcomes_interval_includes_0 = paste(Outcome[CI_high >= 0 | is.na(CI_high)], collapse = ", "),
    .groups = "drop"
  )

# Per-outcome difference (metro - nonmetro), to say where the association is weaker
diff_tab <- res %>% filter(Stratum != "All counties") %>%
  select(Outcome, Stratum, CRP_coef) %>%
  pivot_wider(names_from = Stratum, values_from = CRP_coef) %>%
  mutate(Weaker_in = ifelse(abs(Metropolitan) < abs(Nonmetropolitan),
                            "Metropolitan", "Nonmetropolitan"))

print(supp_table, n = Inf, width = Inf)
print(summ, width = Inf)
print(diff_tab, n = Inf)

# ------------------------------------------------------------
# 8. EXPORT
# ------------------------------------------------------------
wb <- createWorkbook()
addWorksheet(wb, "Supp_Table_CRP_by_urbanrural"); writeData(wb, "Supp_Table_CRP_by_urbanrural", supp_table)
addWorksheet(wb, "Summary_for_text");             writeData(wb, "Summary_for_text", summ)
addWorksheet(wb, "Metro_vs_nonmetro");            writeData(wb, "Metro_vs_nonmetro", diff_tab)
addWorksheet(wb, "Details");                      writeData(wb, "Details", res)
saveWorkbook(wb, EXPORT_XLSX, overwrite = TRUE)
cat("Saved:", EXPORT_XLSX, "\n")
