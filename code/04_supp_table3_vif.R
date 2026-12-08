# Supplementary Table 3: variance inflation factors (VIFs) of the 22 candidate
# predictors (3,109 contiguous U.S. counties).
# ============================================================
# VIF Calculation for candidate predictors
# ============================================================

library(car)
library(dplyr)
library(tibble)
library(readr)
library(tidyr)

# ============================================================
# CONFIG
# ============================================================
FILE_NAME <- "data/county_data_2022_model.csv"
YEAR_KEEP   <- 2022
DROP_STATES <- c("AK", "HI")
OUTPUT_DIR  <- "output/supp_table3_vif"
dir.create(OUTPUT_DIR, showWarnings = FALSE, recursive = TRUE)

# ============================================================
# VARIABLES
# ============================================================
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

X_POOL <- c(BASE_X, EP_VARS)   # 22个候选预测变量

X_LABELS <- c(
  "New_Risk perception index"                        = "Climate risk perception",
  "Extreme_Cold_Disaster_DURATION_HOURS"             = "Extreme cold duration",
  "Extreme_Heat_Disaster_DURATION_HOURS"             = "Extreme heat duration",
  "Floods_Disaster_DURATION_HOURS"                   = "Floods duration",
  "Precipitation_Extremes_Disaster_DURATION_HOURS"   = "Precipitation duration",
  "Tropical_cyclones_Disaster_DURATION_HOURS"        = "Tropical cyclones duration",
  "Wildfires_Disaster_DURATION_HOURS"                = "Wildfires duration",
  "Winter_Storms_Disaster_DURATION_HOURS"            = "Winter storms duration",
  "Severe_convective_storms_Disaster_DURATION_HOURS" = "Severe convective storms duration",
  "EP_POV150"   = "Poverty",
  "EP_UNEMP"    = "Unemployment",
  "EP_HBURD"    = "Housing burden",
  "EP_NOHSDP"   = "Low education",
  "EP_UNINSUR"  = "Uninsured",
  "EP_AGE65"    = "Older adults (≥65)",
  "EP_DISABL"   = "Disability",
  "EP_SNGPNT"   = "Single-parent household",
  "EP_MINRTY"   = "Minority",
  "EP_MUNIT"    = "Multi-unit housing",
  "EP_MOBILE"   = "Mobile homes",
  "EP_CROWD"    = "Crowded housing",
  "EP_NOVEH"    = "No vehicle"
)

Y_CANDIDATES <- c(
  "CHD_CrudePrev",
  "STROKE_CrudePrev",
  "DIABETES_CrudePrev",
  "OBESITY_CrudePrev",
  "CASTHMA_CrudePrev",
  "COPD_CrudePrev",
  "ARTHRITIS_CrudePrev",
  "CANCER_CrudePrev",
  "DEPRESSION_CrudePrev",
  "MHLTH_CrudePrev",
  "COGNITION_CrudePrev",
  "SLEEP_CrudePrev"
)

# ============================================================
# 1. 加载并过滤数据
# ============================================================
df <- read_csv(FILE_NAME, show_col_types = FALSE)

df_filtered <- df
if ("Year" %in% names(df_filtered)) {
  df_filtered <- df_filtered %>% filter(Year == YEAR_KEEP)
}
if (length(DROP_STATES) > 0 && "StateAbbr" %in% names(df_filtered)) {
  df_filtered <- df_filtered %>% filter(!StateAbbr %in% DROP_STATES)
}

# ============================================================
# 2. 完整案例筛选（与主分析口径一致）
# ============================================================
d_vif <- df_filtered %>%
  select(all_of(c(Y_CANDIDATES[1], X_POOL))) %>%
  drop_na()

cat("N for VIF calculation:", nrow(d_vif), "\n")

# ============================================================
# 3. 拟合OLS并计算VIF
# 因变量用第一个健康结局占位（VIF只取决于X之间关系，与Y无关）
# ============================================================
formula_vif <- as.formula(
  paste(Y_CANDIDATES[1], "~", paste(paste0("`", X_POOL, "`"), collapse = " + "))
)

lm_vif    <- lm(formula_vif, data = d_vif)
vif_values <- vif(lm_vif)

# ============================================================
# 4. 整理结果表
# ============================================================
vif_df <- tibble(
  Variable       = names(vif_values),
  Variable_Label = ifelse(
    names(vif_values) %in% names(X_LABELS),
    unname(X_LABELS[names(vif_values)]),
    names(vif_values)
  ),
  VIF  = round(unname(vif_values), 2),
  Flag = case_when(
    unname(vif_values) >= 10 ~ "High (>=10)",
    unname(vif_values) >= 5  ~ "Moderate (5-10)",
    TRUE                     ~ "Acceptable (<5)"
  )
) %>%
  arrange(desc(VIF))

# ============================================================
# 5. 打印结果
# ============================================================
cat("\n========== VIF Results (sorted by VIF descending) ==========\n")
print(vif_df, n = Inf)
cat("\nMax VIF :", max(vif_df$VIF), "\n")
cat("Mean VIF:", round(mean(vif_df$VIF), 2), "\n")
cat("N variables with VIF >= 10:", sum(vif_df$VIF >= 10), "\n")
cat("N variables with VIF  5-10:", sum(vif_df$VIF >= 5 & vif_df$VIF < 10), "\n")
cat("N variables with VIF  < 5 :", sum(vif_df$VIF < 5), "\n")

# ============================================================
# 6. 导出CSV
# ============================================================
write_csv(vif_df, file.path(OUTPUT_DIR, "VIF_results.csv"))
cat("\nSaved to:", file.path(OUTPUT_DIR, "VIF_results.csv"), "\n")
