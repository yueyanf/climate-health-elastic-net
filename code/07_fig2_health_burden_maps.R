# =========================================================
# County-level Predicted Score Maps (v5) — Figure 2
# GLMNET EN 1SE Force BASE (main model, alpha = 0.5)
#
# Notes:
#   1. Contiguous U.S. only. Alaska and Hawaii are excluded, matching the
#      3,109-county sample used to fit the models (v4 predicted and mapped
#      AK/HI, which were not in the model sample, and computed the septile
#      breaks over all 3,144 counties).
#   2. Septiles are computed over the 3,109 analysis counties.
#   3. Each panel keeps its own legend with the actual numeric range of each
#      colour (septile cut-points of that outcome), titled "Predicted health
#      burden", without black borders around the legend keys.
#   4. Each panel is labelled "a) CHD", "b) Stroke", ... in caption order.
#   5. The 12 panels are assembled into one figure in R (4 rows x 3 columns),
#      and every panel is also saved as its own image. Arial for all text.
# The predicted score itself is computed exactly as in v4:
#   intercept + sum(coefficient x standardized predictor), using the
#   retained predictors of each main model.
# =========================================================

library(tidyverse)
library(sf)
library(readxl)
library(patchwork)

# =========================================================
# 1. FILE PATHS
# =========================================================

base_dir <- "."

# Main-model results (same file as v4; alpha = 0.5, 3,109 counties)
glmnet_file <- "output/main_model/GLMNET_EN1SE_forceBASE_results.xlsx"

county_file <- "data/county_data_2022_model.csv"

shape_file <- "data/shapefiles/tl_2023_us_county/tl_2023_us_county.shp"

output_dir <- "output/fig2_maps"
dir.create(output_dir, showWarnings = FALSE, recursive = TRUE)

# =========================================================
# 2. SETTINGS
# =========================================================

DROP_STATES <- c("AK", "HI")     # same exclusion as the model sample
FONT        <- "Arial"
BORDER_COL  <- "grey35"          # county border colour
LEGEND_TITLE <- "Predicted health burden"

# Legend layout options:
#   "below"  : legend in two rows, centred under each map (recommended)
#   "inside" : small one-column legend in the lower-right corner of the map
#              (note: it overlaps Florida and the south-east coast)
#   "right"  : legend to the right of the map (as in v4)

# Combined figure (12 panels): small text, thin borders
FIG_WIDTH   <- 7.2               # inches (about 183 mm, double-column width)
FIG_HEIGHT  <- 7.6               # inches; reduce if there is white space above/below
FIG_DPI     <- 600
FIG_STYLE   <- list(title_size = 7, legend_size = 5, key_cm = 0.22, border_lwd = 0.03,
                    legend_layout = "below")

# Single-panel images: larger text, slightly thicker borders
PANEL_WIDTH  <- 9                # inches
PANEL_HEIGHT <- 5.5
PANEL_DPI    <- 300
PANEL_STYLE  <- list(title_size = 16, legend_size = 12, key_cm = 0.5, border_lwd = 0.08,
                     legend_layout = "below")

# Outcomes in caption order (panel a to l)
OUTCOMES <- c(
  "CHD_CrudePrev"        = "CHD",
  "STROKE_CrudePrev"     = "Stroke",
  "DIABETES_CrudePrev"   = "Diabetes",
  "OBESITY_CrudePrev"    = "Obesity",
  "CASTHMA_CrudePrev"    = "Asthma",
  "COPD_CrudePrev"       = "COPD",
  "ARTHRITIS_CrudePrev"  = "Arthritis",
  "CANCER_CrudePrev"     = "Cancer",
  "DEPRESSION_CrudePrev" = "Depression",
  "MHLTH_CrudePrev"      = "Mental distress",
  "COGNITION_CrudePrev"  = "Cognitive disability",
  "SLEEP_CrudePrev"      = "Short sleep"
)
PANEL_LETTERS <- letters[seq_along(OUTCOMES)]

# Same palette as v4, lowest -> highest septile
SEPTILE_PALETTE <- c("#EAF3E3", "#D5EBCB", "#C6E3C1", "#A5D4B1", "#7EC3BC", "#519BBF", "#2D66A1")

# =========================================================
# 3. READ DATA
# =========================================================

coef_df     <- read_excel(glmnet_file, sheet = "GLMNET_EN1SE_coefs_long")
summary_df  <- read_excel(glmnet_file, sheet = "GLMNET_EN1SE_summary")
retained_df <- read_excel(glmnet_file, sheet = "Final_retained")

county_dat <- read_csv(county_file, show_col_types = FALSE)

target_year <- max(county_dat$Year, na.rm = TRUE)

county_dat <- county_dat %>%
  filter(Year == target_year, !StateAbbr %in% DROP_STATES) %>%
  mutate(GEOID = sprintf("%05d", as.integer(FIPS)))

cat("\nUsing Year:", target_year,
    "| counties after excluding", paste(DROP_STATES, collapse = ", "), ":",
    nrow(county_dat), "(should be 3,109)\n")

county_map <- st_read(shape_file, quiet = TRUE) %>%
  mutate(GEOID = as.character(GEOID)) %>%
  filter(GEOID %in% county_dat$GEOID)          # contiguous U.S. analysis counties only

cat("Counties matched to the shapefile:", nrow(county_map), "\n")

# =========================================================
# 4. HELPERS
# =========================================================

# Predicted score for one outcome (same formula as v4)
predict_score <- function(outcome_name) {
  vars <- retained_df %>% filter(Outcome == outcome_name) %>% pull(Variable) %>% unique()
  coef_sub <- coef_df %>%
    filter(Outcome == outcome_name, Variable %in% vars) %>%
    select(Variable, EN_coef)
  intercept <- summary_df %>% filter(Outcome == outcome_name) %>% pull(Intercept)
  if (nrow(coef_sub) == 0 || length(intercept) == 0) stop("No model results for ", outcome_name)

  missing_vars <- setdiff(coef_sub$Variable, names(county_dat))
  if (length(missing_vars) > 0) stop("Missing variables: ", paste(missing_vars, collapse = ", "))

  X <- county_dat %>%
    select(all_of(coef_sub$Variable)) %>%
    mutate(across(everything(), as.numeric)) %>%
    as.matrix()
  intercept[1] + as.vector(X %*% coef_sub$EN_coef)
}

# Format a number with a true minus sign, e.g. -0.98 -> "−0.98"
fmt_num <- function(v) sub("^-", "\u2212", sprintf("%.2f", v))

# Septile (1-7) over the analysis counties; ntile() only if breaks tie.
# Returns the group of each county and the numeric range label of each group.
make_septile <- function(x, n = 7) {
  qs <- as.numeric(quantile(x, probs = seq(0, 1, length.out = n + 1), na.rm = TRUE, type = 7))
  if (length(unique(qs)) == length(qs)) {
    grp   <- as.integer(cut(x, breaks = qs, include.lowest = TRUE, labels = FALSE))
    lower <- qs[-length(qs)]
    upper <- qs[-1]
  } else {
    grp   <- ntile(x, n)
    lower <- sapply(1:n, function(k) min(x[grp == k], na.rm = TRUE))
    upper <- sapply(1:n, function(k) max(x[grp == k], na.rm = TRUE))
  }
  list(group = grp, lower = lower, upper = upper,
       labels = paste0(fmt_num(lower), " \u2013 ", fmt_num(upper)))   # e.g. "−0.98 – −0.45"
}

# =========================================================
# 5. PREDICTED SCORES AND SEPTILES
# =========================================================

score_tbl    <- county_dat %>% select(GEOID, county_name, StateAbbr)
breaks_tbl   <- list()
legend_labs  <- list()

for (i in seq_along(OUTCOMES)) {
  oc  <- names(OUTCOMES)[i]
  lab <- unname(OUTCOMES[i])
  s   <- predict_score(oc)
  sp  <- make_septile(s)

  score_tbl[[paste0(oc, "_PredictedScore")]] <- s
  score_tbl[[paste0(oc, "_Septile")]]        <- sp$group

  legend_labs[[oc]] <- sp$labels

  breaks_tbl[[oc]] <- tibble(
    Panel = paste0(PANEL_LETTERS[i], ")"), Outcome = lab,
    Septile = 1:7, Lower = sp$lower, Upper = sp$upper, Legend_label = sp$labels
  )
}
breaks_tbl <- bind_rows(breaks_tbl)

# =========================================================
# 6. ONE PANEL PER OUTCOME
# =========================================================

make_panel <- function(i, style) {
  oc     <- names(OUTCOMES)[i]
  lab    <- unname(OUTCOMES[i])
  labs7  <- legend_labs[[oc]]                       # numeric ranges, lowest -> highest

  map_df <- county_map %>%
    left_join(score_tbl %>% select(GEOID, septile = all_of(paste0(oc, "_Septile"))),
              by = "GEOID") %>%
    mutate(septile = factor(septile, levels = 1:7, labels = labs7))

  # ---- legend layout -------------------------------------------------
  layout <- style$legend_layout
  if (layout == "below") {
    leg_guide <- guide_legend(nrow = 2, byrow = TRUE,          # 4 + 3 keys, low -> high
                              title.position = "top", title.hjust = 0.5,
                              override.aes = list(colour = NA))
    leg_theme <- theme(legend.position = "bottom",
                       legend.justification = "center",
                       legend.direction = "horizontal")
  } else if (layout == "inside") {
    leg_guide <- guide_legend(reverse = TRUE, ncol = 1,        # highest range on top
                              override.aes = list(colour = NA))
    leg_theme <- if (utils::packageVersion("ggplot2") >= "3.5.0") {
      theme(legend.position = "inside",
            legend.position.inside = c(1, 0),
            legend.justification = c(1, 0))
    } else {
      theme(legend.position = c(1, 0), legend.justification = c(1, 0))
    }
    leg_theme <- leg_theme +
      theme(legend.background = element_rect(fill = scales::alpha("white", 0.8), colour = NA))
  } else {
    leg_guide <- guide_legend(reverse = TRUE, override.aes = list(colour = NA))
    leg_theme <- theme(legend.position = "right")
  }

  ggplot(map_df) +
    geom_sf(aes(fill = septile), colour = BORDER_COL, linewidth = style$border_lwd) +
    coord_sf(xlim = c(-125, -66.5), ylim = c(24, 50.5), expand = FALSE) +
    scale_fill_manual(
      values = setNames(SEPTILE_PALETTE, labs7),
      limits = labs7,
      drop = FALSE,
      na.translate = FALSE,
      name = LEGEND_TITLE,
      guide = leg_guide
    ) +
    labs(title = paste0(PANEL_LETTERS[i], ") ", lab)) +
    theme_void(base_family = FONT) +
    theme(
      plot.title   = element_text(family = FONT, size = style$title_size, colour = "black",
                                  hjust = 0, margin = margin(b = 1)),
      legend.title = element_text(family = FONT, size = style$legend_size, colour = "black"),
      legend.text  = element_text(family = FONT, size = style$legend_size, colour = "black",
                                  margin = margin(l = 1, r = 1)),
      legend.key        = element_blank(),
      legend.key.width  = unit(style$key_cm, "cm"),
      legend.key.height = unit(style$key_cm, "cm"),
      legend.spacing.x  = unit(0.05, "cm"),
      legend.spacing.y  = unit(0, "cm"),
      legend.key.spacing.x = unit(2, "pt"),   # horizontal gap between keys (default 5.5 pt)
      legend.key.spacing.y = unit(1, "pt"),   # gap between the two rows
      legend.margin     = margin(0, 0, 0, 0),
      legend.box.spacing = unit(0.08, "cm"),
      plot.margin = margin(2, 2, 2, 2),
      plot.background  = element_rect(fill = "white", colour = NA),
      panel.background = element_rect(fill = "white", colour = NA)
    ) +
    leg_theme
}

png_device <- if (requireNamespace("ragg", quietly = TRUE)) ragg::agg_png else "png"

panels <- lapply(seq_along(OUTCOMES), make_panel, style = FIG_STYLE)

# =========================================================
# 7. COMBINED FIGURE (4 rows x 3 columns) + SINGLE-PANEL IMAGES
# =========================================================

fig2 <- wrap_plots(panels, ncol = 3) + plot_layout(guides = "keep")

fig_file <- file.path(output_dir, "Fig2_PredictedScoreMaps_v5.png")
ggsave(fig_file, fig2, width = FIG_WIDTH, height = FIG_HEIGHT, dpi = FIG_DPI,
       bg = "white", device = png_device)

panel_files <- character(0)
for (i in seq_along(OUTCOMES)) {
  p_single <- make_panel(i, style = PANEL_STYLE)
  f <- file.path(output_dir, sprintf("Fig2%s_%s_PredictedScoreMap_v5.png",
                                     PANEL_LETTERS[i], names(OUTCOMES)[i]))
  ggsave(f, p_single, width = PANEL_WIDTH, height = PANEL_HEIGHT, dpi = PANEL_DPI,
         bg = "white", device = png_device)
  panel_files <- c(panel_files, f)
}

# =========================================================
# 8. EXPORT SCORES AND SEPTILE CUT-POINTS
# =========================================================

write_csv(score_tbl,  file.path(output_dir, "PredictedScores_septiles_v5.csv"))
write_csv(breaks_tbl, file.path(output_dir, "Septile_cutpoints_v5.csv"))

cat("Saved:\n", fig_file, "\n", paste(panel_files, collapse = "\n "), "\n",
    file.path(output_dir, "PredictedScores_septiles_v5.csv"), "\n",
    file.path(output_dir, "Septile_cutpoints_v5.csv"), "\n")
