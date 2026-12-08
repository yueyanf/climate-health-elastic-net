# ============================================================
# MAIN ANALYSIS: constrained Elastic Net for the 12 health outcomes
# Produces Table 1, Table 2 and Supplementary Figs. 3-4
# (cross-validation curves and coefficient paths). alpha = 0.5.
#
# GLMNET ELASTIC NET (1-SE RULE) + FORCE BASE_X RETENTION
# Scheme B:
#   1) BASE_X are unpenalized via penalty.factor = 0
#   2) disaster and socioeconomic variables are constrained with lower.limits = 0
#   3) No OLS refit
#   4) Final retained variables are the non-zero coefficients from glmnet
#   5) Save CV curve and coefficient path plots for each outcome
# ============================================================


# ============================================================
# 0. LIBRARIES
# ============================================================
library(glmnet)
library(readr)
library(dplyr)
library(tidyr)
library(tibble)
library(purrr)
library(stringr)
library(openxlsx)

# ============================================================
# 1. CONFIG
# ============================================================
FILE_NAME <- "data/county_data_2022_model.csv"
YEAR_KEEP <- 2022
DROP_STATES <- c("AK", "HI")
CV_FOLDS <- 10
RANDOM_STATE <- 0
MAX_ITER <- 300000
N_ALPHAS <- 200
ALPHA_EN <- 0.5   # 0 < alpha < 1 => elastic net; 1 would be LASSO
MIN_COEF_THRESHOLD <- 1e-8

# Output folder
OUTPUT_DIR <- "output/main_model"
dir.create(OUTPUT_DIR, showWarnings = FALSE, recursive = TRUE)

PLOT_DIR <- file.path(OUTPUT_DIR, "plots")
dir.create(PLOT_DIR, showWarnings = FALSE, recursive = TRUE)

EXPORT_SUMMARY_CSV <- file.path(OUTPUT_DIR, "GLMNET_EN1SE_forceBASE_summary.csv")
EXPORT_COEFS_LONG_CSV <- file.path(OUTPUT_DIR, "GLMNET_EN1SE_forceBASE_coefs_long.csv")
EXPORT_FINAL_RETAINED_CSV <- file.path(OUTPUT_DIR, "GLMNET_EN1SE_forceBASE_final_retained.csv")
EXPORT_PLOT_LIST_CSV <- file.path(OUTPUT_DIR, "GLMNET_EN1SE_forceBASE_plot_files.csv")
EXPORT_XLSX <- file.path(OUTPUT_DIR, "GLMNET_EN1SE_forceBASE_results.xlsx")

set.seed(RANDOM_STATE)
options(stringsAsFactors = FALSE)
options(width = 200)

# ============================================================
# 2. LABELS / VARIABLES
# ============================================================
Y_GROUPS <- list(
  "Cardiometabolic conditions" = c(
    "CHD_CrudePrev",
    "STROKE_CrudePrev",
    "DIABETES_CrudePrev",
    "OBESITY_CrudePrev"
  ),
  "Respiratory conditions" = c(
    "CASTHMA_CrudePrev",
    "COPD_CrudePrev"
  ),
  "Other chronic conditions" = c(
    "ARTHRITIS_CrudePrev",
    "CANCER_CrudePrev"
  ),
  "Mental health outcomes" = c(
    "DEPRESSION_CrudePrev",
    "MHLTH_CrudePrev",
    "COGNITION_CrudePrev",
    "SLEEP_CrudePrev"
  )
)

BASE_X <- c("New_Risk perception index")

EP_VARS <- c(
  "Extreme_Cold_Disaster_DURATION_HOURS",
  "Extreme_Heat_Disaster_DURATION_HOURS",
  "Floods_Disaster_DURATION_HOURS",
  "Precipitation_Extremes_Disaster_DURATION_HOURS",
  "Tropical_cyclones_Disaster_DURATION_HOURS",
  "Wildfires_Disaster_DURATION_HOURS",
  "Winter_Storms_Disaster_DURATION_HOURS",
  "Severe_convective_storms_Disaster_DURATION_HOURS",
  "EP_POV150",
  "EP_UNEMP",
  "EP_HBURD",
  "EP_NOHSDP",
  "EP_UNINSUR",
  "EP_AGE65",
  "EP_DISABL",
  "EP_SNGPNT",
  "EP_MINRTY",
  "EP_MUNIT",
  "EP_MOBILE",
  "EP_CROWD",
  "EP_NOVEH"
)

X_POOL <- c(BASE_X, EP_VARS)

X_LABELS <- c(
  "New_Risk perception index" = "Climate risk perception",
  "Extreme_Cold_Disaster_DURATION_HOURS" = "Extreme cold duration",
  "Extreme_Heat_Disaster_DURATION_HOURS" = "Extreme heat duration",
  "Floods_Disaster_DURATION_HOURS" = "Floods duration",
  "Precipitation_Extremes_Disaster_DURATION_HOURS" = "Precipitation duration",
  "Tropical_cyclones_Disaster_DURATION_HOURS" = "Tropical cyclones duration",
  "Wildfires_Disaster_DURATION_HOURS" = "Wildfires duration",
  "Winter_Storms_Disaster_DURATION_HOURS" = "Winter storms duration",
  "Severe_convective_storms_Disaster_DURATION_HOURS" = "Severe convective storms duration",
  "EP_POV150" = "Poverty",
  "EP_UNEMP" = "Unemployment",
  "EP_HBURD" = "Housing burden",
  "EP_NOHSDP" = "Low education",
  "EP_UNINSUR" = "Uninsured",
  "EP_AGE65" = "Older adults (≥65)",
  "EP_DISABL" = "Disability",
  "EP_SNGPNT" = "Single-parent household",
  "EP_MINRTY" = "Minority",
  "EP_MUNIT" = "Multi-unit housing",
  "EP_MOBILE" = "Mobile homes",
  "EP_CROWD" = "Crowded housing",
  "EP_NOVEH" = "No vehicle"
)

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

Y_CANDIDATES <- unlist(Y_GROUPS, use.names = FALSE)

# Disaster variables for coefficient sign constraint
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
  "EP_POV150",
  "EP_UNEMP",
  "EP_HBURD",
  "EP_NOHSDP",
  "EP_UNINSUR",
  "EP_AGE65",
  "EP_DISABL",
  "EP_SNGPNT",
  "EP_MINRTY",
  "EP_MUNIT",
  "EP_MOBILE",
  "EP_CROWD",
  "EP_NOVEH"
)

# ============================================================
# 3. HELPERS
# ============================================================
style_table_like_fig2 <- function(df, title = NULL) {
  if (!is.null(title)) {
    cat("\n###", title, "\n\n")
  }
  print(df)
}

safe_filename <- function(s) {
  gsub("[^A-Za-z0-9._-]+", "_", s)
}

# 1-SE rule for cv.glmnet
choose_lambda_1se <- function(cvfit) {
  idx_min <- which.min(cvfit$cvm)
  lambda_min <- cvfit$lambda[idx_min]
  cvm_min <- cvfit$cvm[idx_min]
  se_min <- cvfit$cvsd[idx_min]
  threshold <- cvm_min + se_min
  
  eligible <- which(cvfit$cvm <= threshold)
  idx_1se <- eligible[1]
  lambda_1se <- cvfit$lambda[idx_1se]
  cvm_1se <- cvfit$cvm[idx_1se]
  
  list(
    idx_min = idx_min,
    lambda_min = lambda_min,
    lambda_1se = lambda_1se,
    cvm_min = cvm_min,
    cvm_1se = cvm_1se,
    threshold = threshold
  )
}

# Build penalty.factor and lower.limits aligned with X_POOL
build_penalty_and_limits <- function(x_names, base_x, disaster_vars, socioeconomic_vars) {
  pf <- rep(1, length(x_names))
  names(pf) <- x_names
  pf[x_names %in% base_x] <- 0
  
  ll <- rep(-Inf, length(x_names))
  names(ll) <- x_names
  ll[x_names %in% c(disaster_vars, socioeconomic_vars)] <- 0
  
  list(penalty.factor = pf, lower.limits = ll)
}

fit_glmnet_1se <- function(X, y, base_x, disaster_vars, cv_folds = 10, n_alphas = 200) {
  x_names <- colnames(X)
  opts <- build_penalty_and_limits(x_names, base_x, disaster_vars, SOCIOECON_VARS)
  
  cvfit <- cv.glmnet(
    x = X,
    y = y,
    family = "gaussian",
    alpha = ALPHA_EN,
    nfolds = cv_folds,
    nlambda = n_alphas,
    standardize = FALSE,
    intercept = TRUE,
    maxit = MAX_ITER,
    penalty.factor = opts[["penalty.factor"]],
    lower.limits = opts[["lower.limits"]]
  )
  
  rule <- choose_lambda_1se(cvfit)
  
  fit_1se <- glmnet(
    x = X,
    y = y,
    family = "gaussian",
    alpha = ALPHA_EN,
    lambda = rule$lambda_1se,
    standardize = FALSE,
    intercept = TRUE,
    maxit = MAX_ITER,
    penalty.factor = opts[["penalty.factor"]],
    lower.limits = opts[["lower.limits"]]
  )
  
  list(cvfit = cvfit, rule = rule, fit_1se = fit_1se)
}

save_glmnet_plots <- function(cvfit, rule, outcome, outcome_label, plot_dir) {
  plot_files <- c()
  
  # 1) CV curve
  cv_png <- file.path(plot_dir, paste0("EN_CV_", safe_filename(outcome), ".png"))
  png(filename = cv_png, width = 1800, height = 1400, res = 300)
  
  par(
    cex.lab = 1.5,
    cex.axis = 1.5,
    cex.main = 1.5
  )
  
  plot(cvfit)
  title(
    main = paste0(
      "", # Elastic Net CV Curve: 
      outcome_label
    ),
    line = 3
  )
  abline(v = log(rule$lambda_min), lty = 2, lwd = 2, col = "gray50")
  abline(v = log(rule$lambda_1se), lty = 2, lwd = 2, col = "black")
  dev.off()
  plot_files <- c(plot_files, cv_png)
  
  # 2) Coefficient path
  path_png <- file.path(plot_dir, paste0("EN_PATH_", safe_filename(outcome), ".png"))
  png(filename = path_png, width = 1800, height = 1400, res = 300)
  
  par(
    cex.lab = 1.5,  
    cex.axis = 1.5,  
    cex.main = 1.5  
  )

  plot(cvfit$glmnet.fit, xvar = "lambda", label = FALSE)
  abline(v = log(rule$lambda_min), lty = 2, lwd = 2, col = "gray50")
  abline(v = log(rule$lambda_1se), lty = 2, lwd = 2, col = "black")
  title(
    main = paste0(
      "", #Elastic Net Coefficient Paths: 
      outcome_label
    ),
    line = 3
  )
  dev.off()
  plot_files <- c(plot_files, path_png)
  
  plot_files
}

coef_to_long <- function(coef_mat, outcome, outcome_label, base_x) {
  tbl <- as.data.frame(as.matrix(coef_mat))
  tbl$Variable <- rownames(coef_mat)
  rownames(tbl) <- NULL
  names(tbl)[1] <- "EN_coef"
  tbl <- tbl %>%
    mutate(
      Outcome = outcome,
      Outcome_Label = outcome_label,
      Variable_Label = ifelse(Variable == "(Intercept)", "Intercept", ifelse(Variable %in% names(X_LABELS), unname(X_LABELS[Variable]), Variable)),
      EN_Selected_1SE = abs(EN_coef) > MIN_COEF_THRESHOLD,
      Forced_BASE_X = Variable %in% base_x,
      Final_Retained = abs(EN_coef) > MIN_COEF_THRESHOLD | Variable == "(Intercept)"
    ) %>%
    select(Outcome, Outcome_Label, Variable, Variable_Label, EN_coef, EN_Selected_1SE, Forced_BASE_X, Final_Retained)
  tbl
}

# ============================================================
# 4. LOAD DATA
# ============================================================
df <- read_csv(FILE_NAME, show_col_types = FALSE)
df_filtered <- df

if ("Year" %in% names(df_filtered)) {
  df_filtered <- df_filtered %>% filter(Year == YEAR_KEEP)
}
if (length(DROP_STATES) > 0 && "StateAbbr" %in% names(df_filtered)) {
  df_filtered <- df_filtered %>% filter(!StateAbbr %in% DROP_STATES)
}

overview <- tibble(
  Item = c("Input file", "Year kept", "Dropped states", "Rows after filtering", "Unique FIPS", "States kept"),
  Value = c(
    FILE_NAME,
    YEAR_KEEP,
    paste(DROP_STATES, collapse = ", "),
    nrow(df_filtered),
    if ("FIPS" %in% names(df_filtered)) n_distinct(df_filtered$FIPS) else NA_integer_,
    if ("StateAbbr" %in% names(df_filtered)) n_distinct(df_filtered$StateAbbr) else NA_integer_
  )
)
style_table_like_fig2(overview, "Data overview")

# ============================================================
# 5. CHECK VARIABLES
# ============================================================
need_cols <- unique(c(X_POOL, Y_CANDIDATES))
missing <- setdiff(need_cols, names(df_filtered))

if (length(missing) > 0) {
  missing_df <- tibble(Missing_columns = missing)
  style_table_like_fig2(missing_df, "Missing columns")
  stop("Some required columns are missing. Please check your data.")
}

# ============================================================
# 6. MAIN LOOP: GLMNET SCHEME B
# ============================================================
summary_rows <- list()
coefs_rows_long <- list()
final_retained_rows <- list()
plot_file_rows <- list()

for (y in Y_CANDIDATES) {
  y_label <- ifelse(y %in% names(Y_LABELS), unname(Y_LABELS[y]), y)
  
  cat("\n------------------------------------------------------------\n")
  cat("Outcome:", y, "(", y_label, ")\n")
  
  d <- df_filtered %>%
    select(all_of(c(y, X_POOL))) %>%
    drop_na()
  
  if (nrow(d) == 0) {
    cat("Skipped: no complete-case data for", y, "\n")
    next
  }
  
  y_vec <- as.numeric(d[[y]])
  X_mat <- as.matrix(d[, X_POOL])
  storage.mode(X_mat) <- "double"
  
  fit_obj <- fit_glmnet_1se(
    X = X_mat,
    y = y_vec,
    base_x = BASE_X,
    disaster_vars = DISASTER_VARS,
    cv_folds = CV_FOLDS,
    n_alphas = N_ALPHAS
  )
  
  cvfit <- fit_obj$cvfit
  rule <- fit_obj$rule
  fit_1se <- fit_obj$fit_1se
  
  # Save plots
  plot_files <- save_glmnet_plots(
    cvfit = cvfit,
    rule = rule,
    outcome = y,
    outcome_label = y_label,
    plot_dir = PLOT_DIR
  )
  plot_file_rows[[length(plot_file_rows) + 1]] <- tibble(
    Outcome = y,
    Outcome_Label = y_label,
    Plot_Type = c("CV curve", "Coefficient path"),
    File_Path = plot_files
  )
  
  # Coefficients at lambda.1se
  coef_mat <- as.matrix(coef(fit_1se, s = rule$lambda_1se))
  intercept <- unname(coef_mat["(Intercept)", 1])
  non_intercept <- coef_mat[rownames(coef_mat) != "(Intercept)", 1]
  
  selected_by_en <- names(non_intercept)[abs(non_intercept) > MIN_COEF_THRESHOLD]
  final_retained <- unique(c(BASE_X, selected_by_en))
  
  selected_vars_str <- if (length(selected_by_en) > 0) paste(selected_by_en, collapse = ", ") else "(none)"
  selected_vars_label_str <- if (length(selected_by_en) > 0) {
    paste(ifelse(selected_by_en %in% names(X_LABELS), unname(X_LABELS[selected_by_en]), selected_by_en), collapse = ", ")
  } else {
    "(none)"
  }
  
  final_retained_str <- if (length(final_retained) > 0) paste(final_retained, collapse = ", ") else "(none)"
  final_retained_label_str <- if (length(final_retained) > 0) {
    paste(ifelse(final_retained %in% names(X_LABELS), unname(X_LABELS[final_retained]), final_retained), collapse = ", ")
  } else {
    "(none)"
  }
  
  row <- tibble(
    Outcome = y,
    Outcome_Label = y_label,
    N_completecase = nrow(d),
    lambda_min = rule$lambda_min,
    lambda_1se = rule$lambda_1se,
    cvm_min = rule$cvm_min,
    cvm_1se = rule$cvm_1se,
    Intercept = intercept,
    n_selected_by_EN1SE = length(selected_by_en),
    selected_vars_en = selected_vars_str,
    selected_vars_en_labels = selected_vars_label_str,
    n_final_retained = length(final_retained),
    final_retained_vars = final_retained_str,
    final_retained_vars_labels = final_retained_label_str
  )
  summary_rows[[length(summary_rows) + 1]] <- row
  
  coef_tbl <- tibble(
    Outcome = y,
    Outcome_Label = y_label,
    Variable = X_POOL,
    Variable_Label = ifelse(X_POOL %in% names(X_LABELS), unname(X_LABELS[X_POOL]), X_POOL),
    EN_coef = as.numeric(non_intercept[X_POOL]),
    EN_Selected_1SE = abs(EN_coef) > MIN_COEF_THRESHOLD,
    Forced_BASE_X = X_POOL %in% BASE_X,
    Final_Retained = X_POOL %in% final_retained
  )
  
  intercept_row <- tibble(
    Outcome = y,
    Outcome_Label = y_label,
    Variable = "(Intercept)",
    Variable_Label = "Intercept",
    EN_coef = intercept,
    EN_Selected_1SE = TRUE,
    Forced_BASE_X = FALSE,
    Final_Retained = TRUE
  )
  
  coef_tbl_export <- bind_rows(intercept_row, coef_tbl)
  coefs_rows_long[[length(coefs_rows_long) + 1]] <- coef_tbl_export
  
  final_tbl <- coef_tbl %>%
    filter(Final_Retained) %>%
    mutate(
      Retained_Reason = case_when(
        Forced_BASE_X & !EN_Selected_1SE ~ "Forced BASE_X",
        Forced_BASE_X & EN_Selected_1SE ~ "BASE_X + EN selected",
        !Forced_BASE_X & EN_Selected_1SE ~ "EN selected",
        TRUE ~ "EN selected"
      )
    )
  final_retained_rows[[length(final_retained_rows) + 1]] <- final_tbl
  
  style_table_like_fig2(row, paste0("GLMNET EN 1-SE summary: ", y_label))
  
  selected_show <- coef_tbl_export %>%
    filter(Variable == "(Intercept)" | Final_Retained) %>%
    arrange(desc(Variable == "(Intercept)"), Variable)
  style_table_like_fig2(selected_show, paste0("Final retained terms (EN): ", y_label))
}

# Note: This script assumes X has already been standardized upstream.
# Therefore glmnet standardize = FALSE is used to avoid re-standardizing variables.

# ============================================================
# 7. COMBINE AND EXPORT
# ============================================================
summary_df <- bind_rows(summary_rows)
coefs_long_df <- bind_rows(coefs_rows_long)
final_retained_df <- bind_rows(final_retained_rows)
plot_files_df <- bind_rows(plot_file_rows)

write_csv(summary_df, EXPORT_SUMMARY_CSV)
write_csv(coefs_long_df, EXPORT_COEFS_LONG_CSV)
write_csv(final_retained_df, EXPORT_FINAL_RETAINED_CSV)
write_csv(plot_files_df, EXPORT_PLOT_LIST_CSV)

wb <- createWorkbook()
addWorksheet(wb, "GLMNET_EN1SE_summary")
addWorksheet(wb, "GLMNET_EN1SE_coefs_long")
addWorksheet(wb, "Final_retained")
addWorksheet(wb, "Plot_files")
writeData(wb, "GLMNET_EN1SE_summary", summary_df)
writeData(wb, "GLMNET_EN1SE_coefs_long", coefs_long_df)
writeData(wb, "Final_retained", final_retained_df)
writeData(wb, "Plot_files", plot_files_df)
saveWorkbook(wb, EXPORT_XLSX, overwrite = TRUE)

# ============================================================
# 8. FINAL OUTPUT
# ============================================================
cat("\n============================================================\n")
cat("Exported files:\n")
cat(EXPORT_SUMMARY_CSV, "\n")
cat(EXPORT_COEFS_LONG_CSV, "\n")
cat(EXPORT_FINAL_RETAINED_CSV, "\n")
cat(EXPORT_PLOT_LIST_CSV, "\n")
cat(EXPORT_XLSX, "\n")
cat("Plot folder:\n")
cat(PLOT_DIR, "\n")
