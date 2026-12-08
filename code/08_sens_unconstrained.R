# ============================================================
# Sensitivity analysis: Elastic Net without the nonnegativity constraint
# Produces Supplementary Table 9.
#
# - The MAIN (constrained) model is NOT changed and NOT re-exported here.
#   Its climate risk perception (CRP) coefficients are taken from Table 2.
# - This script refits each outcome twice on the SAME 10 CV folds:
#     Constrained   : CRP unpenalized; SV + weather coefficients >= 0
#                     (same settings as the main model; used only so that
#                      CV error can be compared on identical folds)
#     Unconstrained : identical, except all coefficients may take either sign
# - alpha fixed at 0.5 (no alpha search), lambda by the 1-SE rule.
# - Output goes to a NEW folder, so the main-analysis files are untouched.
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
YEAR_KEEP   <- 2022
DROP_STATES <- c("AK", "HI")
ALPHA_EN    <- 0.5          # same as the main analysis
CV_FOLDS    <- 10
N_LAMBDAS   <- 200
MAX_ITER    <- 300000
RANDOM_STATE <- 0
MIN_COEF_THRESHOLD <- 1e-8

OUTPUT_DIR <- "output/sens_unconstrained"
dir.create(OUTPUT_DIR, showWarnings = FALSE, recursive = TRUE)
EXPORT_XLSX <- file.path(OUTPUT_DIR, "Sensitivity_no_constraint_results.xlsx")

options(stringsAsFactors = FALSE, width = 200)

# ------------------------------------------------------------
# 2. VARIABLES / LABELS
# ------------------------------------------------------------
Y_LABELS <- c(
  "CHD_CrudePrev" = "CHD",
  "STROKE_CrudePrev" = "Stroke",
  "DIABETES_CrudePrev" = "Diabetes",
  "OBESITY_CrudePrev" = "Obesity",
  "CASTHMA_CrudePrev" = "Asthma",
  "COPD_CrudePrev" = "COPD",
  "ARTHRITIS_CrudePrev" = "Arthritis",
  "CANCER_CrudePrev" = "Cancer",
  "DEPRESSION_CrudePrev" = "Depression",
  "MHLTH_CrudePrev" = "Mental distress",
  "COGNITION_CrudePrev" = "Cognitive disability",
  "SLEEP_CrudePrev" = "Short sleep"
)
Y_CANDIDATES <- names(Y_LABELS)

BASE_X <- "New_Risk perception index"

DISASTER_VARS <- c(
  "Extreme_Cold_Disaster_DURATION_HOURS",
  "Extreme_Heat_Disaster_DURATION_HOURS",
  "Floods_Disaster_DURATION_HOURS",
  "Precipitation_Extremes_Disaster_DURATION_HOURS",
  "Tropical_cyclones_Disaster_DURATION_HOURS",
  "Wildfires_Disaster_DURATION_HOURS",
  "Winter_Storms_Disaster_DURATION_HOURS",
  "Severe_convective_storms_Disaster_DURATION_HOURS"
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
  "EP_POV150" = "Poverty",
  "EP_UNEMP" = "Unemployment",
  "EP_HBURD" = "Housing burden",
  "EP_NOHSDP" = "Low education",
  "EP_UNINSUR" = "Uninsured",
  "EP_AGE65" = "Older adults (≥65)",
  "EP_DISABL" = "Disability",
  "EP_SNGPNT" = "Single-parent household",
  "EP_MINRTY" = "Minority status",
  "EP_MUNIT" = "Multi-unit housing",
  "EP_MOBILE" = "Mobile homes",
  "EP_CROWD" = "Crowded housing",
  "EP_NOVEH" = "No vehicle"
)

# CRP coefficients of the MAIN constrained model, copied from manuscript Table 2
CRP_MAIN_TABLE2 <- c(
  "CHD" = -0.299, "Stroke" = -0.206, "Diabetes" = -0.325, "Obesity" = -0.532,
  "Asthma" = -0.114, "COPD" = -0.403, "Arthritis" = -0.346, "Cancer" = -0.277,
  "Depression" = -0.283, "Mental distress" = -0.253,
  "Cognitive disability" = -0.217, "Short sleep" = -0.338
)

# ------------------------------------------------------------
# 3. HELPERS
# ------------------------------------------------------------
# 1-SE rule: largest lambda whose CV error is within 1 SE of the minimum
choose_lambda_1se <- function(cvfit) {
  idx_min   <- which.min(cvfit$cvm)
  threshold <- cvfit$cvm[idx_min] + cvfit$cvsd[idx_min]
  idx_1se   <- which(cvfit$cvm <= threshold)[1]
  list(lambda_min = cvfit$lambda[idx_min],
       lambda_1se = cvfit$lambda[idx_1se],
       cvm_1se    = cvfit$cvm[idx_1se])
}

# constrained = TRUE  -> SV + weather lower limit 0 (main-model setting)
# constrained = FALSE -> no sign limits
fit_en <- function(X, y, foldid, constrained) {
  x_names <- colnames(X)
  pf <- setNames(rep(1, length(x_names)), x_names)
  pf[x_names == BASE_X] <- 0                       # CRP unpenalized in both
  ll <- setNames(rep(-Inf, length(x_names)), x_names)
  if (constrained) ll[x_names %in% c(DISASTER_VARS, SOCIOECON_VARS)] <- 0

  cvf <- cv.glmnet(X, y, family = "gaussian", alpha = ALPHA_EN,
                   foldid = foldid, nlambda = N_LAMBDAS,
                   standardize = FALSE, intercept = TRUE, maxit = MAX_ITER,
                   penalty.factor = pf, lower.limits = ll)
  rule <- choose_lambda_1se(cvf)
  b <- as.matrix(coef(cvf$glmnet.fit, s = rule$lambda_1se))[, 1]
  list(rule = rule, coef = b)
}

lab <- function(v) unname(X_LABELS[v])

# ------------------------------------------------------------
# 4. DATA (same filters as the main analysis)
# ------------------------------------------------------------
df <- read_csv(FILE_NAME, show_col_types = FALSE)
if ("Year" %in% names(df)) df <- df %>% filter(Year == YEAR_KEEP)
if ("StateAbbr" %in% names(df)) df <- df %>% filter(!StateAbbr %in% DROP_STATES)

missing_cols <- setdiff(c(X_POOL, Y_CANDIDATES), names(df))
if (length(missing_cols) > 0) stop("Missing columns: ", paste(missing_cols, collapse = ", "))

# ------------------------------------------------------------
# 5. FIT: constrained vs unconstrained on identical folds
# ------------------------------------------------------------
table_rows <- list()
coef_rows  <- list()

for (y in Y_CANDIDATES) {
  y_lab <- unname(Y_LABELS[y])
  d <- df %>% select(all_of(c(y, X_POOL))) %>% drop_na()
  y_vec <- as.numeric(d[[y]])
  X_mat <- as.matrix(d[, X_POOL]); storage.mode(X_mat) <- "double"

  set.seed(RANDOM_STATE)
  foldid <- sample(rep(seq_len(CV_FOLDS), length.out = nrow(X_mat)))

  con <- fit_en(X_mat, y_vec, foldid, constrained = TRUE)
  unc <- fit_en(X_mat, y_vec, foldid, constrained = FALSE)

  b_con <- con$coef[X_POOL]
  b_unc <- unc$coef[X_POOL]

  neg_unc <- setdiff(names(b_unc)[b_unc < -MIN_COEF_THRESHOLD], BASE_X)

  table_rows[[length(table_rows) + 1]] <- tibble(
    Outcome                     = y_lab,
    N                           = nrow(X_mat),
    CRP_constrained_main_Table2 = CRP_MAIN_TABLE2[y_lab],
    CRP_unconstrained           = unname(b_unc[BASE_X]),
    CRP_attenuation_pct         = 100 * (1 - unname(b_unc[BASE_X]) / CRP_MAIN_TABLE2[y_lab]),  # >0 = weaker than main
    CVMSE_constrained           = con$rule$cvm_1se,
    CVMSE_unconstrained         = unc$rule$cvm_1se,
    CVMSE_change_pct            = 100 * (unc$rule$cvm_1se - con$rule$cvm_1se) / con$rule$cvm_1se,
    lambda1se_unconstrained     = unc$rule$lambda_1se,
    n_selected_unconstrained    = sum(abs(b_unc) > MIN_COEF_THRESHOLD),   # includes CRP
    Negative_predictors_unconstrained = if (length(neg_unc)) paste(lab(neg_unc), collapse = ", ") else "None",
    CRP_constrained_samefolds_check   = unname(b_con[BASE_X])             # should be close to Table 2
  )

  coef_rows[[length(coef_rows) + 1]] <- tibble(
    Outcome = y_lab, Predictor = lab(X_POOL),
    Constrained = unname(b_con), Unconstrained = unname(b_unc)
  )
  cat("Done:", y_lab, "\n")
}

res      <- bind_rows(table_rows)
coefs    <- bind_rows(coef_rows)

# ------------------------------------------------------------
# 6. TABLES
# ------------------------------------------------------------
# Supplementary Table 9 (paste into the Supplement)
supp_table9 <- res %>%
  transmute(
    Outcome,
    `CRP, constrained (main)` = sprintf("%.3f", CRP_constrained_main_Table2),
    `CRP, unconstrained`      = sprintf("%.3f", CRP_unconstrained),
    `CV MSE, constrained`     = sprintf("%.3f", CVMSE_constrained),
    `CV MSE, unconstrained`   = sprintf("%.3f", CVMSE_unconstrained),
    `Predictors with negative coefficients (unconstrained)` = Negative_predictors_unconstrained
  )

# Full coefficients, wide (for checking)
coefs_wide <- coefs %>%
  mutate(across(c(Constrained, Unconstrained), ~ ifelse(abs(.x) < MIN_COEF_THRESHOLD, NA, round(.x, 3)))) %>%
  pivot_wider(names_from = Outcome, values_from = c(Constrained, Unconstrained),
              names_glue = "{Outcome} | {.value}")

# Numbers used in the text and response letter
neg_all  <- unlist(strsplit(res$Negative_predictors_unconstrained, ", "))
neg_freq <- sort(table(neg_all[neg_all != "None"]), decreasing = TRUE)

still_neg  <- res %>% filter(CRP_unconstrained < -MIN_COEF_THRESHOLD)
clear_neg  <- res %>% filter(CRP_unconstrained <= -0.10)
text_numbers <- tibble(
  Item = c(
    "N counties",
    "Outcomes with CRP still negative (unconstrained)",
    "Outcomes with CRP clearly negative (b <= -0.10)",
    "Attenuation range among clearly negative outcomes (% weaker than Table 2)",
    "Outcomes where CRP is near zero (|b| < 0.10) or positive",
    "CV MSE change range (unconstrained vs constrained, %)",
    "Most frequent negative predictors (n outcomes)"
  ),
  Value = c(
    paste(unique(res$N), collapse = ", "),
    paste0(nrow(still_neg), " of ", nrow(res)),
    paste0(nrow(clear_neg), " of ", nrow(res)),
    paste0(round(min(clear_neg$CRP_attenuation_pct)), "% to ", round(max(clear_neg$CRP_attenuation_pct)), "%"),
    paste(res$Outcome[res$CRP_unconstrained > -0.10], collapse = ", "),
    paste0(round(min(res$CVMSE_change_pct)), "% to ", round(max(res$CVMSE_change_pct)), "%"),
    paste0(names(neg_freq)[1:4], " (", as.integer(neg_freq[1:4]), ")", collapse = "; ")
  )
)

print(supp_table9, n = Inf, width = Inf)
print(text_numbers, n = Inf, width = Inf)
cat("\nCheck: same-fold constrained CRP vs Table 2 (max abs diff) =",
    round(max(abs(res$CRP_constrained_samefolds_check - res$CRP_constrained_main_Table2)), 3), "\n")

# ------------------------------------------------------------
# 7. EXPORT
# ------------------------------------------------------------
wb <- createWorkbook()
addWorksheet(wb, "Supp_Table_9");      writeData(wb, "Supp_Table_9", supp_table9)
addWorksheet(wb, "Numbers_for_text");  writeData(wb, "Numbers_for_text", text_numbers)
addWorksheet(wb, "Full_coefficients"); writeData(wb, "Full_coefficients", coefs_wide)
addWorksheet(wb, "Details_and_check"); writeData(wb, "Details_and_check", res)
saveWorkbook(wb, EXPORT_XLSX, overwrite = TRUE)
cat("Saved:", EXPORT_XLSX, "\n")
