# ============================================================
# Sensitivity analysis: models refitted within each U.S. Census region
# Produces Supplementary Table 10 (plotted by 10_supp_fig6_region_plot.R).
#
# - Main model settings are unchanged: alpha = 0.5, lambda by the 1-SE rule,
#   CRP unpenalized, SV + weather coefficients constrained to be >= 0.
# - The same model is refitted (a) on all counties and (b) within each of the
#   four U.S. Census regions (same grouping as Fig. 1d).
# - Predictors and outcomes keep their NATIONAL standardization, so CRP
#   coefficients are on the same scale across regions and comparable to Table 2.
# - 95% intervals: bootstrap percentile intervals (counties resampled within
#   each stratum, lambda fixed at that stratum's lambda_1se). They describe
#   sampling variability of the penalized estimate; they are approximate.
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
FILE_NAME <- "data/county_data_2022_model.csv"
YEAR_KEEP    <- 2022
DROP_STATES  <- c("AK", "HI")
ALPHA_EN     <- 0.5
CV_FOLDS     <- 10
N_LAMBDAS    <- 200
MAX_ITER     <- 300000
RANDOM_STATE <- 0
MIN_COEF_THRESHOLD <- 1e-8

RUN_BOOT <- TRUE     # set FALSE for a quick run (point estimates only)
N_BOOT   <- 200      # 200 is enough for percentile intervals; 500 if time allows

OUTPUT_DIR <- "output/sens_census_region"
dir.create(OUTPUT_DIR, showWarnings = FALSE, recursive = TRUE)
EXPORT_XLSX <- file.path(OUTPUT_DIR, "Region_stratified_results.xlsx")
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

# U.S. Census Bureau regions (DC in South)
CENSUS_REGION <- c(
  setNames(rep("Northeast", 9), c("CT","ME","MA","NH","RI","VT","NJ","NY","PA")),
  setNames(rep("Midwest", 12),  c("IL","IN","MI","OH","WI","IA","KS","MN","MO","NE","ND","SD")),
  setNames(rep("South", 17),    c("DE","DC","FL","GA","MD","NC","SC","VA","WV",
                                  "AL","KY","MS","TN","AR","LA","OK","TX")),
  setNames(rep("West", 13),     c("AZ","CO","ID","MT","NV","NM","UT","WY",
                                  "AK","CA","HI","OR","WA"))
)
STRATA <- c("All counties", "Northeast", "Midwest", "South", "West")

# ------------------------------------------------------------
# 3. HELPERS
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
# 4. DATA (same filters as the main analysis)
# ------------------------------------------------------------
df <- read_csv(FILE_NAME, show_col_types = FALSE)
if ("Year" %in% names(df)) df <- df %>% filter(Year == YEAR_KEEP)
df <- df %>% filter(!StateAbbr %in% DROP_STATES) %>%
  mutate(Region = unname(CENSUS_REGION[StateAbbr]))

if (any(is.na(df$Region))) stop("Unmatched StateAbbr: ",
  paste(unique(df$StateAbbr[is.na(df$Region)]), collapse = ", "))
print(table(df$Region))

# ------------------------------------------------------------
# 5. FIT BY STRATUM
# ------------------------------------------------------------
rows <- list()
for (s in STRATA) {
  d_s <- if (s == "All counties") df else df %>% filter(Region == s)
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
# 6. SUPPLEMENTARY TABLE: CRP coefficient [95% bootstrap interval] by region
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

# Numbers for the text
summ <- res %>% filter(Stratum != "All counties") %>%
  group_by(Stratum) %>%
  summarise(
    n_negative = sum(CRP_coef < -MIN_COEF_THRESHOLD),
    n_interval_below_0 = sum(CI_high < 0, na.rm = TRUE),
    n_positive = sum(CRP_coef > MIN_COEF_THRESHOLD),
    median_coef = median(CRP_coef),
    .groups = "drop"
  )
print(supp_table, n = Inf, width = Inf)
print(summ)

# ------------------------------------------------------------
# 7. EXPORT
# ------------------------------------------------------------
wb <- createWorkbook()
addWorksheet(wb, "Supp_Table_CRP_by_region"); writeData(wb, "Supp_Table_CRP_by_region", supp_table)
addWorksheet(wb, "Summary_for_text");         writeData(wb, "Summary_for_text", summ)
addWorksheet(wb, "Details");                  writeData(wb, "Details", res)
saveWorkbook(wb, EXPORT_XLSX, overwrite = TRUE)
cat("Saved:", EXPORT_XLSX, "\n")
