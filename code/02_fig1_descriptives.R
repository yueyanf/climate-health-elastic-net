# Fig. 1: county-level distributions (descriptive statistics are also
# exported to an .xlsx file). Uses all counties in data/county_data_2022.csv.
# ============================================================
# Descriptive figure: violin + inner box + mean/95% CI
# 2 x 2 panels:
#   (a) Health outcomes
#   (b) Social vulnerability indicators
#   (c) Severe weather exposure (raw hours; visually limited)
#   (d) Climate risk perception by U.S. Census region
# ============================================================

# ---- 0. Libraries ----
library(readr)
library(dplyr)
library(tidyr)
library(ggplot2)
library(patchwork)   # install.packages("patchwork") if needed
library(openxlsx)    # install.packages("openxlsx") if needed

# ---- 1. Config ----
PROJECT_DIR <- "."
YEAR_KEEP <- 2022

# Input file (raw county values).
FILE_CANDIDATES <- c("data/county_data_2022.csv")
existing_files <- FILE_CANDIDATES[file.exists(FILE_CANDIDATES)]
if (length(existing_files) == 0L) {
  stop("Input CSV was not found. Edit PROJECT_DIR or FILE_CANDIDATES.\nChecked:\n",
       paste(FILE_CANDIDATES, collapse = "\n"))
}
FILE_NAME <- existing_files[[1]]

OUT_DIR <- "output/fig1_descriptives"
dir.create(OUT_DIR, recursive = TRUE, showWarnings = FALSE)

WEATHER_X_MAX <- 3000
WEATHER_X_BREAK_BY <- if (WEATHER_X_MAX <= 4000) 1000 else 2000
WEATHER_X_BREAKS <- sort(unique(c(seq(0, WEATHER_X_MAX, by = WEATHER_X_BREAK_BY), WEATHER_X_MAX)))
stopifnot(is.numeric(WEATHER_X_MAX), length(WEATHER_X_MAX) == 1L, WEATHER_X_MAX > 0)

AXIS_TAG <- paste0("xmax", WEATHER_X_MAX)
OUT_PNG <- file.path(OUT_DIR, paste0("Fig_descriptive_violinbox_2x2_", AXIS_TAG, ".png"))
OUT_TIFF <- file.path(OUT_DIR, paste0("Fig_descriptive_violinbox_2x2_", AXIS_TAG, ".tiff"))
OUT_XLSX <- file.path(OUT_DIR, paste0("Descriptive_stats_violinbox_2x2_", AXIS_TAG, ".xlsx"))

# One color per subfigure, in panel order a-d.
VIOLIN_COLOR_HEALTH <- "#6baed6"
VIOLIN_COLOR_SVI <- "#fc9272"
VIOLIN_COLOR_WEATHER <- "#2C9681"
VIOLIN_COLOR_RISK <- "#999999"
MEAN_COLOR <- "#C41F1A"

# Use one identical border definition for every panel.
PANEL_BORDER <- element_rect(color = "black", fill = NA, linewidth = 0.6)

# Apply exactly the same panel theme to all four subfigures. Do not set a fixed
# aspect.ratio here: fixed-aspect panels conflict with strict row/column sizing
# in patchwork when external axis text and annotations use different space.
COMMON_PANEL_THEME <- theme(
  panel.grid = element_blank(),
  panel.border = PANEL_BORDER,
  axis.line = element_blank(),
  plot.title = element_text(face = "bold", size = 14, hjust = 0),
  axis.text.y = element_text(size = 14, color = "black"),
  axis.text.x = element_text(size = 14, color = "black"),
  axis.title.x = element_text(size = 14, color = "black"),
  axis.title.y = element_text(color = "black"),
  plot.margin = margin(5.5, 5.5, 5.5, 5.5, unit = "pt")
)

# ---- 2. Load data ----
df <- read_csv(FILE_NAME, show_col_types = FALSE)
if (!"Year" %in% names(df)) stop("The input CSV does not contain a Year column.")

d <- df %>% filter(as.integer(Year) == YEAR_KEEP)
if (nrow(d) == 0L) stop("No rows were found for YEAR_KEEP = ", YEAR_KEEP, ".")

# ---- 3. Variable groups ----
X_LABELS <- c(
  "Extreme_Cold_Disaster_DURATION_HOURS" = "Extreme\ncold",
  "Extreme_Heat_Disaster_DURATION_HOURS" = "Extreme\nheat",
  "Floods_Disaster_DURATION_HOURS" = "Floods",
  "Precipitation_Extremes_Disaster_DURATION_HOURS" = "Precipitation",
  "Tropical_cyclones_Disaster_DURATION_HOURS" = "Tropical\ncyclones",
  "Wildfires_Disaster_DURATION_HOURS" = "Wildfires",
  "Winter_Storms_Disaster_DURATION_HOURS" = "Winter\nstorms",
  "Severe_convective_storms_Disaster_DURATION_HOURS" = "Severe\nconvective\nstorms",
  "EP_POV150" = "Poverty",
  "EP_UNEMP" = "Unemployment",
  "EP_HBURD" = "Housing burden",
  "EP_NOHSDP" = "Low education",
  "EP_UNINSUR" = "Uninsured",
  "EP_AGE65" = "Older adults\n(≥ 65)",
  "EP_DISABL" = "Disability",
  "EP_SNGPNT" = "Single-parent\nhousehold",
  "EP_MINRTY" = "Minority status",
  "EP_MUNIT" = "Multi-unit\nhousing",
  "EP_MOBILE" = "Mobile homes",
  "EP_CROWD" = "Crowded housing",
  "EP_NOVEH" = "No vehicle"
)

Y_LABELS <- c(
  "CHD_CrudePrev" = "CHD", "STROKE_CrudePrev" = "Stroke",
  "DIABETES_CrudePrev" = "Diabetes", "OBESITY_CrudePrev" = "Obesity",
  "CASTHMA_CrudePrev" = "Asthma", "COPD_CrudePrev" = "COPD",
  "ARTHRITIS_CrudePrev" = "Arthritis", "CANCER_CrudePrev" = "Cancer",
  "DEPRESSION_CrudePrev" = "Depression", "MHLTH_CrudePrev" = "Mental\ndistress",
  "COGNITION_CrudePrev" = "Cognitive\ndisability", "SLEEP_CrudePrev" = "Short sleep"
)

health_cols <- c("CHD_CrudePrev", "STROKE_CrudePrev", "DIABETES_CrudePrev", "OBESITY_CrudePrev",
                 "CASTHMA_CrudePrev", "COPD_CrudePrev", "ARTHRITIS_CrudePrev", "CANCER_CrudePrev",
                 "DEPRESSION_CrudePrev", "MHLTH_CrudePrev", "COGNITION_CrudePrev", "SLEEP_CrudePrev")
svi_cols <- c("EP_POV150", "EP_UNEMP", "EP_HBURD", "EP_NOHSDP", "EP_UNINSUR", "EP_AGE65",
              "EP_DISABL", "EP_SNGPNT", "EP_MINRTY", "EP_MUNIT", "EP_MOBILE", "EP_CROWD", "EP_NOVEH")
weather_cols <- c("Extreme_Cold_Disaster_DURATION_HOURS", "Extreme_Heat_Disaster_DURATION_HOURS",
                  "Floods_Disaster_DURATION_HOURS", "Precipitation_Extremes_Disaster_DURATION_HOURS",
                  "Tropical_cyclones_Disaster_DURATION_HOURS", "Wildfires_Disaster_DURATION_HOURS",
                  "Winter_Storms_Disaster_DURATION_HOURS", "Severe_convective_storms_Disaster_DURATION_HOURS")

health_labels <- unname(Y_LABELS[health_cols])
svi_labels <- unname(X_LABELS[svi_cols])
weather_labels <- unname(X_LABELS[weather_cols])

required_cols <- unique(c("Year", "StateAbbr", "New_Risk perception index",
                          health_cols, svi_cols, weather_cols))
missing_cols <- setdiff(required_cols, names(d))
if (length(missing_cols) > 0L) {
  stop("These required columns are missing from the input CSV:\n", paste(missing_cols, collapse = "\n"))
}

plot_value_cols <- unique(c("New_Risk perception index", health_cols, svi_cols, weather_cols))
non_numeric_cols <- plot_value_cols[!vapply(d[plot_value_cols], is.numeric, logical(1))]
if (length(non_numeric_cols) > 0L) {
  stop("These plotting columns are not numeric. Check the CSV parsing:\n",
       paste(non_numeric_cols, collapse = "\n"))
}

# ---- 4. Shared helpers ----
build_long <- function(data, cols, labels,
                       id_cols = c("FIPS", "county_name", "StateAbbr", "Year")) {
  id_cols_use <- intersect(id_cols, names(data))
  label_map <- setNames(labels, cols)
  data %>%
    select(all_of(id_cols_use), all_of(cols)) %>%
    pivot_longer(cols = all_of(cols), names_to = "Variable_key", values_to = "Value") %>%
    filter(!is.na(Value)) %>%
    mutate(Variable_label = unname(label_map[Variable_key]),
           Variable = factor(Variable_label, levels = rev(labels)))
}

summary_stats <- function(long_df, group_col = "Variable", display_order = NULL) {
  out <- long_df %>%
    group_by(.data[[group_col]]) %>%
    summarise(n = n(), mean = mean(Value), sd = sd(Value), se = sd / sqrt(n),
              ci_lo = mean - 1.96 * se, ci_hi = mean + 1.96 * se,
              min = min(Value), q1 = quantile(Value, 0.25, type = 7),
              median = median(Value), q3 = quantile(Value, 0.75, type = 7),
              max = max(Value), .groups = "drop") %>%
    rename(Variable = all_of(group_col))
  if (!is.null(display_order)) out <- out %>% arrange(match(as.character(Variable), display_order))
  out
}

make_panel <- function(long_df, fill_color, ylab, title_letter, labels,
                       value_limits = NULL, value_breaks = waiver()) {
  stats_df <- summary_stats(long_df, display_order = labels)
  p <- ggplot(long_df, aes(x = Variable, y = Value)) +
    geom_violin(fill = fill_color, color = NA, alpha = 0.8, width = 0.85,
                trim = TRUE, scale = "width") +
    geom_boxplot(width = 0.16, fill = "white", color = "black",
                 outlier.shape = NA, linewidth = 0.45) +
    geom_errorbar(data = stats_df, aes(x = Variable, ymin = ci_lo, ymax = ci_hi),
                  inherit.aes = FALSE, color = MEAN_COLOR, width = 0.12,
                  linewidth = 0.5, position = position_nudge(x = 0.30)) +
    geom_point(data = stats_df, aes(x = Variable, y = mean), inherit.aes = FALSE,
               color = MEAN_COLOR, shape = 18, size = 2.6,
               position = position_nudge(x = 0.30)) +
    labs(x = NULL, y = ylab, title = title_letter) +
    theme_bw(base_size = 13) +
    COMMON_PANEL_THEME
  if (is.null(value_limits)) {
    p + scale_y_continuous(breaks = value_breaks) + coord_flip(clip = "on")
  } else {
    p + scale_y_continuous(breaks = value_breaks, expand = expansion(mult = c(0, 0))) +
      coord_flip(ylim = value_limits, clip = "on")
  }
}

# ---- 5. Build panels a-c ----
health_long <- build_long(d, health_cols, health_labels)
svi_long <- build_long(d, svi_cols, svi_labels)
weather_long <- build_long(d, weather_cols, weather_labels)

p_a <- make_panel(health_long, VIOLIN_COLOR_HEALTH, "Percentage (%)",
                  "a. Health outcomes", health_labels)
p_b <- make_panel(svi_long, VIOLIN_COLOR_SVI, "Percentage (%)",
                  "b. Social vulnerability indicators", svi_labels)
p_c <- make_panel(weather_long, VIOLIN_COLOR_WEATHER, "Duration (hours)",
                  "c. Severe weather exposure", weather_labels,
                  value_limits = c(0, WEATHER_X_MAX), value_breaks = WEATHER_X_BREAKS)

# ---- 6. Build panel d: risk perception by Census region ----
northeast <- c("CT", "ME", "MA", "NH", "RI", "VT", "NJ", "NY", "PA")
midwest <- c("IL", "IN", "MI", "OH", "WI", "IA", "KS", "MN", "MO", "NE", "ND", "SD")
south <- c("DE", "DC", "FL", "GA", "MD", "NC", "SC", "VA", "WV", "AL", "KY", "MS", "TN", "AR", "LA", "OK", "TX")
west <- c("AZ", "CO", "ID", "MT", "NV", "NM", "UT", "WY", "AK", "CA", "HI", "OR", "WA")
region_map <- c(setNames(rep("Northeast\nregion", length(northeast)), northeast),
                setNames(rep("Midwest\nregion", length(midwest)), midwest),
                setNames(rep("South\nregion", length(south)), south),
                setNames(rep("West\nregion", length(west)), west))
REGION_ORDER <- c("Northeast\nregion", "Midwest\nregion", "South\nregion", "West\nregion")

risk_long <- d %>%
  transmute(Region = unname(region_map[StateAbbr]),
            Value = `New_Risk perception index`) %>%
  filter(!is.na(Region), !is.na(Value)) %>%
  mutate(Region = factor(Region, levels = rev(REGION_ORDER)))
risk_stats <- summary_stats(risk_long, group_col = "Region", display_order = REGION_ORDER)

# Panel d has 4 rows in a cell sized for panel c's 8, so each of its rows is
# twice as tall. Every width and offset below is expressed in x-axis units
# (i.e. row units), so all of them are scaled by D_SCALE to make the violins,
# boxes and mean markers the same physical thickness as in panels a-c.
# The nudge values must be scaled too, otherwise the mean marker drifts away
# from the box once the violin is narrowed.
D_SCALE <- 0.5

p_d <- ggplot(risk_long, aes(x = Region, y = Value)) +
  geom_violin(fill = VIOLIN_COLOR_RISK, color = NA, alpha = 0.85,
              width = 0.85 * D_SCALE,
              trim = TRUE, scale = "width") +
  geom_boxplot(width = 0.16 * D_SCALE, fill = "white", color = "black",
               linewidth = 0.45, outlier.shape = NA) +
  geom_errorbar(data = risk_stats, aes(x = Variable, ymin = ci_lo, ymax = ci_hi),
                inherit.aes = FALSE, color = MEAN_COLOR, width = 0.12 * D_SCALE,
                linewidth = 0.5, position = position_nudge(x = 0.30 * D_SCALE)) +
  geom_point(data = risk_stats, aes(x = Variable, y = mean), inherit.aes = FALSE,
             color = MEAN_COLOR, shape = 18, size = 2.8,
             position = position_nudge(x = 0.30 * D_SCALE)) +
  labs(x = NULL, y = "Percentage (%)", title = "d. Climate risk perception") +
  theme_bw(base_size = 13) +
  COMMON_PANEL_THEME +
  coord_flip(clip = "on") +
  scale_y_continuous(breaks = seq(20, 80, by = 10), limits = c(20, 80))

if (anyNA(d$StateAbbr)) warning("Some rows have missing StateAbbr and cannot be assigned a region.")

# ---- 7. Combine as a flat 2 x 2 figure ----
# A flat layout lets patchwork align all four panel regions in one grid.
combined <- wrap_plots(
  p_a, p_b, p_c, p_d,
  ncol = 2,
  widths = c(1, 1),
  heights = c(1, 1)
) +
  plot_annotation(caption = paste0(
    "Violin: distribution shape; inner box: median and IQR (boxplot outlier points suppressed), across ",
    nrow(d), " U.S. counties (", YEAR_KEEP, ").\n",
    "Red diamond/whiskers (offset above box): mean ± 95% CI. ",
    "Panel c is displayed from 0 to ", format(WEATHER_X_MAX, big.mark = ","),
    " hours; all statistics use the complete raw data."
  )) & theme(plot.caption = element_text(hjust = 0.5, size = 11, face = "italic"))

# ---- 8. Save figure ----
ggsave(OUT_PNG, combined, width = 12, height = 12, dpi = 300, bg = "white")
ggsave(OUT_TIFF, combined, width = 12, height = 12, dpi = 300,
       compression = "lzw", bg = "white")
cat("Saved figure files:\n", OUT_PNG, "\n", OUT_TIFF, "\n")

# ---- 9. Export descriptive statistics ----
round_stats <- function(dat) {
  num_cols <- setdiff(names(dat)[vapply(dat, is.numeric, logical(1))], "n")
  dat %>% mutate(across(all_of(num_cols), ~ round(.x, 3)))
}
add_domain <- function(x, domain) x %>% rename(Variable_label = Variable) %>%
  mutate(Domain = domain, .before = 1) %>% round_stats()

health_stats <- add_domain(summary_stats(health_long, display_order = health_labels), "Health outcomes")
svi_stats <- add_domain(summary_stats(svi_long, display_order = svi_labels), "Social vulnerability indicators")
weather_stats <- add_domain(summary_stats(weather_long, display_order = weather_labels), "Severe weather exposure")
risk_stats_export <- risk_stats %>% mutate(Domain = "Climate risk perception by Census region", .before = 1) %>% round_stats()

wb <- createWorkbook()
sheet_data <- list(All_domains = bind_rows(health_stats, svi_stats, weather_stats, risk_stats_export),
                   Health_outcomes = health_stats, Social_vulnerability = svi_stats,
                   Severe_weather = weather_stats, Risk_perception_region = risk_stats_export)
for (sheet_name in names(sheet_data)) {
  addWorksheet(wb, sheet_name)
  writeData(wb, sheet_name, sheet_data[[sheet_name]])
  freezePane(wb, sheet_name, firstRow = TRUE)
  setColWidths(wb, sheet_name, cols = seq_len(ncol(sheet_data[[sheet_name]])), widths = "auto")
}
saveWorkbook(wb, OUT_XLSX, overwrite = TRUE)
cat("Saved Excel file:\n", OUT_XLSX, "\n")
