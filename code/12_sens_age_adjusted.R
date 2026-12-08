# ============================================================
# Sensitivity analysis: age-adjusted prevalence as the outcome
# Produces Supplementary Tables 12-13.
#
# - The main model (crude prevalence) is NOT changed. Crude results are taken
#   from Tables 1-2.
# - The same model is refitted with CDC PLACES AGE-ADJUSTED prevalence as the
#   outcome (same PLACES release as the crude outcomes): same 22 predictors,
#   alpha = 0.5, lambda by the 1-SE rule, CRP unpenalized,
#   SV + weather coefficients >= 0, fixed 10 CV folds.
# - Outcome: the *_AdjPrev columns of the main merged file, which were log-
#   transformed and z-scored in the same way as the crude *_CrudePrev outcomes.
# - Outputs go to a NEW folder. Main-analysis files are untouched.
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
BASE_DIR  <- "."
# Same merged file as the main analysis. It already contains *_AdjPrev columns,
# transformed exactly like *_CrudePrev (natural log of the proportion, then
# z-scored over all 3,144 counties), so no extra transformation is needed.
FILE_NAME <- "data/county_data_2022_model.csv"

YEAR_KEEP    <- 2022
DROP_STATES  <- c("AK", "HI")
ALPHA_EN     <- 0.5
CV_FOLDS     <- 10
N_LAMBDAS    <- 200
MAX_ITER     <- 300000
RANDOM_STATE <- 0
MIN_COEF_THRESHOLD <- 1e-8

OUTPUT_DIR <- "output/sens_age_adjusted"
dir.create(OUTPUT_DIR, showWarnings = FALSE, recursive = TRUE)
EXPORT_XLSX <- file.path(OUTPUT_DIR, "Age_adjusted_results.xlsx")

options(stringsAsFactors = FALSE, width = 200)

# ------------------------------------------------------------
# 2. VARIABLES / LABELS
# ------------------------------------------------------------
Y_BASE <- c(
  "CHD" = "CHD", "STROKE" = "Stroke", "DIABETES" = "Diabetes", "OBESITY" = "Obesity",
  "CASTHMA" = "Asthma", "COPD" = "COPD", "ARTHRITIS" = "Arthritis", "CANCER" = "Cancer",
  "DEPRESSION" = "Depression", "MHLTH" = "Mental distress",
  "COGNITION" = "Cognitive disability", "SLEEP" = "Short sleep"
)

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

# Main-model (crude) results, copied from Tables 1-2
CRUDE <- tibble(
  Outcome = unname(Y_BASE),
  CRP_crude = c(-0.299, -0.206, -0.325, -0.532, -0.114, -0.403,
                -0.346, -0.277, -0.283, -0.253, -0.217, -0.338),
  Age65_crude = c(0.596, 0.473, 0.314, NA, NA, 0.238, 0.473, 0.681, NA, NA, NA, NA),
  CVR2_crude = c(0.826, 0.822, 0.759, 0.492, 0.332, 0.754,
                 0.673, 0.755, 0.198, 0.515, 0.726, 0.508),
  Top_crude = c("Older adults (≥65)", "Older adults (≥65)", "Minority status", "Poverty",
                "Poverty", "Poverty", "Older adults (≥65)", "Older adults (≥65)",
                "Disability", "Poverty", "Poverty", "Minority status")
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

pf <- setNames(rep(1, length(X_POOL)), X_POOL); pf[BASE_X] <- 0
ll <- setNames(rep(-Inf, length(X_POOL)), X_POOL); ll[c(DISASTER_VARS, SOCIOECON_VARS)] <- 0

# ------------------------------------------------------------
# 4. DATA (same filters as the main analysis)
# ------------------------------------------------------------
dat <- read_csv(FILE_NAME, show_col_types = FALSE)
if ("Year" %in% names(dat)) dat <- dat %>% filter(Year == YEAR_KEEP)
dat <- dat %>% filter(!StateAbbr %in% DROP_STATES)

need_cols <- c(X_POOL, paste0(names(Y_BASE), "_AdjPrev"))
miss <- setdiff(need_cols, names(dat))
if (length(miss) > 0) stop("Missing columns: ", paste(miss, collapse = ", "))
cat("Counties in analysis sample:", nrow(dat), "\n")

# ------------------------------------------------------------
# 5. FIT: age-adjusted outcomes, main-model settings
# ------------------------------------------------------------
rows <- list(); coef_rows <- list()
for (b in names(Y_BASE)) {
  y_lab <- unname(Y_BASE[b])
  d <- dat %>%
    select(y_adj = all_of(paste0(b, "_AdjPrev")), all_of(X_POOL)) %>%
    drop_na()
  y_vec <- as.numeric(d$y_adj)                               # already log + z-scored, like the crude outcome
  X_mat <- as.matrix(d[, X_POOL]); storage.mode(X_mat) <- "double"
  var_y <- mean((y_vec - mean(y_vec))^2)

  set.seed(RANDOM_STATE)
  foldid <- sample(rep(seq_len(CV_FOLDS), length.out = nrow(d)))
  cvf <- cv.glmnet(X_mat, y_vec, family = "gaussian", alpha = ALPHA_EN, foldid = foldid,
                   nlambda = N_LAMBDAS, standardize = FALSE, intercept = TRUE,
                   maxit = MAX_ITER, penalty.factor = pf, lower.limits = ll)
  rule <- choose_lambda_1se(cvf)
  b_all <- as.matrix(coef(cvf$glmnet.fit, s = rule$lambda))[, 1]
  bx <- b_all[X_POOL]

  pos <- bx[setdiff(X_POOL, BASE_X)]
  top <- names(pos)[which.max(pos)]
  wx  <- DISASTER_VARS[abs(bx[DISASTER_VARS]) > MIN_COEF_THRESHOLD]

  rows[[b]] <- tibble(
    Outcome = y_lab, N = nrow(d),
    lambda_adj = rule$lambda,
    n_selected_adj = sum(abs(bx) > MIN_COEF_THRESHOLD),          # includes CRP
    CRP_adj = unname(bx[BASE_X]),
    Age65_adj = unname(bx["EP_AGE65"]),
    CVR2_adj = 1 - rule$cvm / var_y,
    Top_adj = if (max(pos) > MIN_COEF_THRESHOLD) unname(X_LABELS[top]) else "None",
    Weather_retained_adj = if (length(wx)) paste(unname(X_LABELS[wx]), collapse = ", ") else "None"
  )
  coef_rows[[b]] <- tibble(Outcome = y_lab, Predictor = unname(X_LABELS[X_POOL]),
                           coef_adj = round(unname(bx), 3))
  cat("Done:", y_lab, "\n")
}
adj <- bind_rows(rows)

# ------------------------------------------------------------
# 6. TABLES
# ------------------------------------------------------------
f3 <- function(x) ifelse(is.na(x) | abs(x) < MIN_COEF_THRESHOLD, "–", sprintf("%.3f", x))

comp <- CRUDE %>% left_join(adj, by = "Outcome")

supp_table <- comp %>%
  transmute(
    Outcome,
    `CRP, crude`               = f3(CRP_crude),
    `CRP, age-adjusted`        = f3(CRP_adj),
    `Older adults, crude`      = f3(Age65_crude),
    `Older adults, age-adjusted` = f3(Age65_adj),
    `CV R², crude`             = sprintf("%.3f", CVR2_crude),
    `CV R², age-adjusted`      = sprintf("%.3f", CVR2_adj),
    `Largest coefficient, crude` = Top_crude,
    `Largest coefficient, age-adjusted` = Top_adj
  )

coefs_wide <- bind_rows(coef_rows) %>%
  mutate(coef_adj = ifelse(abs(coef_adj) < MIN_COEF_THRESHOLD, NA, coef_adj)) %>%
  pivot_wider(names_from = Outcome, values_from = coef_adj)

text_numbers <- tibble(
  Item = c("N counties",
           "CRP negative in age-adjusted models",
           "CRP range, age-adjusted",
           "Older adults retained, age-adjusted (outcomes)",
           "CV R² range, age-adjusted",
           "Outcomes whose largest coefficient is a SV indicator (age-adjusted)",
           "Outcomes with >= 1 weather predictor (age-adjusted)"),
  Value = c(paste(unique(adj$N), collapse = ", "),
            paste0(sum(adj$CRP_adj < -MIN_COEF_THRESHOLD), " of ", nrow(adj)),
            paste0(sprintf("%.3f", min(adj$CRP_adj)), " to ", sprintf("%.3f", max(adj$CRP_adj))),
            paste(adj$Outcome[abs(adj$Age65_adj) > MIN_COEF_THRESHOLD], collapse = ", "),
            paste0(sprintf("%.3f", min(adj$CVR2_adj)), "–", sprintf("%.3f", max(adj$CVR2_adj))),
            paste0(sum(adj$Top_adj %in% unname(X_LABELS[SOCIOECON_VARS])), " of ", nrow(adj)),
            paste0(sum(adj$Weather_retained_adj != "None"), " of ", nrow(adj)))
)

print(supp_table, n = Inf, width = Inf)
print(text_numbers, n = Inf, width = Inf)

# ------------------------------------------------------------
# 7. EXPORT
# ------------------------------------------------------------
wb <- createWorkbook()
addWorksheet(wb, "Supp_Table_age_adjusted"); writeData(wb, "Supp_Table_age_adjusted", supp_table)
addWorksheet(wb, "Numbers_for_text");        writeData(wb, "Numbers_for_text", text_numbers)
addWorksheet(wb, "Coefficients_age_adjusted"); writeData(wb, "Coefficients_age_adjusted", coefs_wide)
addWorksheet(wb, "Details");                 writeData(wb, "Details", comp)
saveWorkbook(wb, EXPORT_XLSX, overwrite = TRUE)
cat("Saved:", EXPORT_XLSX, "\n")
