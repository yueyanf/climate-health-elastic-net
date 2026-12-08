# ============================================================
# Model fit (cross-validated R²) and comparison of predictor domains
# Produces the CV R² column of Table 1 and Supplementary Table 11.
#
# For each outcome, four models are fitted on the SAME 10 CV folds:
#   M1  SV only            13 social vulnerability indicators
#   M2  Weather only        8 severe weather durations
#   M3  SV + weather       21 predictors
#   M4  Full (main model)  CRP + SV + weather = the model in Tables 1-2
# Settings as in the main analysis: alpha = 0.5, SV and weather coefficients
# constrained to be >= 0, CRP unpenalized (M4 only).
# M1-M3: lambda chosen by the 1-SE rule.
# M4: lambda FIXED at the value reported in Table 1, so the fit statistic
#     describes exactly the main model (coefficients are not changed).
#
# CV R² = 1 - CV MSE / variance of the outcome (outcome is z-scored, so
# variance is ~1). CV RMSE is also exported (outcome SD units).
# Outputs go to a NEW folder. Main-analysis files are untouched.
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
YEAR_KEEP    <- 2022
DROP_STATES  <- c("AK", "HI")
ALPHA_EN     <- 0.5
CV_FOLDS     <- 10
N_LAMBDAS    <- 200
MAX_ITER     <- 300000
RANDOM_STATE <- 0
MIN_COEF_THRESHOLD <- 1e-8

OUTPUT_DIR <- "output/model_fit"
dir.create(OUTPUT_DIR, showWarnings = FALSE, recursive = TRUE)
EXPORT_XLSX <- file.path(OUTPUT_DIR, "Model_fit_results.xlsx")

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

MODELS <- list(
  "SV only"      = SOCIOECON_VARS,
  "Weather only" = DISASTER_VARS,
  "SV + weather" = c(DISASTER_VARS, SOCIOECON_VARS),
  "Full model"   = X_POOL
)

# lambda of the main model, from Table 1.
# If the exact (unrounded) values are available in the original main-analysis
# output (column lambda_1se), paste them here instead.
TABLE1_LAMBDA <- c(
  "CHD" = 0.029, "Stroke" = 0.047, "Diabetes" = 0.072, "Obesity" = 0.092,
  "Asthma" = 0.103, "COPD" = 0.062, "Arthritis" = 0.058, "Cancer" = 0.102,
  "Depression" = 0.097, "Mental distress" = 0.081,
  "Cognitive disability" = 0.065, "Short sleep" = 0.078
)
# CRP coefficients from Table 2 (used only as a check on M4)
CRP_MAIN_TABLE2 <- c(
  "CHD" = -0.299, "Stroke" = -0.206, "Diabetes" = -0.325, "Obesity" = -0.532,
  "Asthma" = -0.114, "COPD" = -0.403, "Arthritis" = -0.346, "Cancer" = -0.277,
  "Depression" = -0.283, "Mental distress" = -0.253,
  "Cognitive disability" = -0.217, "Short sleep" = -0.338
)

# ------------------------------------------------------------
# 3. HELPERS
# ------------------------------------------------------------
choose_lambda_1se <- function(cvfit) {
  idx_min   <- which.min(cvfit$cvm)
  threshold <- cvfit$cvm[idx_min] + cvfit$cvsd[idx_min]
  idx_1se   <- which(cvfit$cvm <= threshold)[1]
  list(lambda = cvfit$lambda[idx_1se], cvm = cvfit$cvm[idx_1se])
}

opts_for <- function(x_names) {
  pf <- setNames(rep(1, length(x_names)), x_names)
  pf[x_names == BASE_X] <- 0
  ll <- setNames(rep(-Inf, length(x_names)), x_names)
  ll[x_names %in% c(DISASTER_VARS, SOCIOECON_VARS)] <- 0
  list(pf = pf, ll = ll)
}

# fixed_lambda = NULL -> 1-SE rule; otherwise CV error is read at that lambda
fit_cv <- function(X, y, foldid, fixed_lambda = NULL) {
  o <- opts_for(colnames(X))
  args <- list(x = X, y = y, family = "gaussian", alpha = ALPHA_EN,
               standardize = FALSE, intercept = TRUE, maxit = MAX_ITER,
               penalty.factor = o$pf, lower.limits = o$ll)

  if (is.null(fixed_lambda)) {
    cvf  <- do.call(cv.glmnet, c(args, list(foldid = foldid, nlambda = N_LAMBDAS)))
    rule <- choose_lambda_1se(cvf)
    lam  <- rule$lambda; cvm <- rule$cvm
  } else {
    path <- do.call(glmnet, c(args, list(nlambda = N_LAMBDAS)))$lambda
    grid <- sort(unique(c(path, fixed_lambda)), decreasing = TRUE)
    cvf  <- do.call(cv.glmnet, c(args, list(foldid = foldid, lambda = grid)))
    i    <- which.min(abs(cvf$lambda - fixed_lambda))
    lam  <- cvf$lambda[i]; cvm <- cvf$cvm[i]
  }
  b <- as.matrix(coef(cvf$glmnet.fit, s = lam))[, 1]
  list(lambda = lam, cvm = cvm, coef = b)
}

# ------------------------------------------------------------
# 4. DATA (same filters as the main analysis)
# ------------------------------------------------------------
df <- read_csv(FILE_NAME, show_col_types = FALSE)
if ("Year" %in% names(df)) df <- df %>% filter(Year == YEAR_KEEP)
if ("StateAbbr" %in% names(df)) df <- df %>% filter(!StateAbbr %in% DROP_STATES)

# ------------------------------------------------------------
# 5. FIT
# ------------------------------------------------------------
rows <- list()
for (y in Y_CANDIDATES) {
  y_lab <- unname(Y_LABELS[y])
  d <- df %>% select(all_of(c(y, X_POOL))) %>% drop_na()
  y_vec <- as.numeric(d[[y]])
  var_y <- mean((y_vec - mean(y_vec))^2)

  set.seed(RANDOM_STATE)
  foldid <- sample(rep(seq_len(CV_FOLDS), length.out = nrow(d)))   # shared by all 4 models

  for (m in names(MODELS)) {
    X_mat <- as.matrix(d[, MODELS[[m]]]); storage.mode(X_mat) <- "double"
    fit <- fit_cv(X_mat, y_vec, foldid,
                  fixed_lambda = if (m == "Full model") unname(TABLE1_LAMBDA[y_lab]) else NULL)
    b <- fit$coef[names(fit$coef) != "(Intercept)"]

    rows[[length(rows) + 1]] <- tibble(
      Outcome = y_lab, Model = m, N = nrow(d),
      lambda = fit$lambda,
      CV_MSE = fit$cvm,
      CV_RMSE = sqrt(fit$cvm),
      CV_R2 = 1 - fit$cvm / var_y,
      n_selected = sum(abs(b) > MIN_COEF_THRESHOLD),
      CRP_check = if (BASE_X %in% names(b)) unname(b[BASE_X]) else NA_real_
    )
  }
  cat("Done:", y_lab, "\n")
}
res <- bind_rows(rows) %>%
  mutate(Outcome = factor(Outcome, levels = unname(Y_LABELS)),
         Model = factor(Model, levels = names(MODELS)))

# ------------------------------------------------------------
# 6. TABLES
# ------------------------------------------------------------
# (a) New column for Table 1: CV R² of the main model
table1_col <- res %>%
  filter(Model == "Full model") %>%
  transmute(Outcome, `CV R²` = sprintf("%.2f", CV_R2),
            CRP_at_Table1_lambda = round(CRP_check, 3),
            CRP_Table2 = CRP_MAIN_TABLE2[as.character(Outcome)])     # check: should match

# (b) Supplementary table: CV R² by predictor domain
wide <- res %>%
  select(Outcome, Model, CV_R2) %>%
  pivot_wider(names_from = Model, values_from = CV_R2) %>%
  arrange(Outcome) %>%
  mutate(
    `ΔR² weather (added to SV)` = `SV + weather` - `SV only`,
    `ΔR² SV (added to weather)` = `SV + weather` - `Weather only`,
    `ΔR² CRP (added to SV + weather)` = `Full model` - `SV + weather`
  )
supp_table <- wide %>% mutate(across(-Outcome, ~ sprintf("%.2f", .x)))

# (c) Numbers for the text
rng <- function(x) paste0(sprintf("%.2f", min(x)), "–", sprintf("%.2f", max(x)))
text_numbers <- tibble(
  Item = c("Main model CV R² (range)",
           "SV only CV R² (range)",
           "Weather only CV R² (range)",
           "SV + weather CV R² (range)",
           "ΔR² from adding weather to SV (range)",
           "ΔR² from adding SV to weather (range)",
           "ΔR² from adding CRP to SV + weather (range)",
           "Outcomes where SV only > Weather only"),
  Value = c(rng(wide$`Full model`), rng(wide$`SV only`), rng(wide$`Weather only`),
            rng(wide$`SV + weather`),
            rng(wide$`ΔR² weather (added to SV)`), rng(wide$`ΔR² SV (added to weather)`),
            rng(wide$`ΔR² CRP (added to SV + weather)`),
            paste0(sum(wide$`SV only` > wide$`Weather only`), " of ", nrow(wide)))
)

print(table1_col, n = Inf, width = Inf)
print(supp_table, n = Inf, width = Inf)
print(text_numbers, n = Inf, width = Inf)

# ------------------------------------------------------------
# 7. EXPORT
# ------------------------------------------------------------
wb <- createWorkbook()
addWorksheet(wb, "Table1_CV_R2");          writeData(wb, "Table1_CV_R2", table1_col)
addWorksheet(wb, "Supp_Table_domains");    writeData(wb, "Supp_Table_domains", supp_table)
addWorksheet(wb, "Numbers_for_text");      writeData(wb, "Numbers_for_text", text_numbers)
addWorksheet(wb, "Details");               writeData(wb, "Details", res)
saveWorkbook(wb, EXPORT_XLSX, overwrite = TRUE)
cat("Saved:", EXPORT_XLSX, "\n")
