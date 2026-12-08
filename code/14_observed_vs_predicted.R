# =========================================================
# Observed vs predicted health burden (Supplementary Table 14, Supplementary Fig. 7)
#
# Uses the v5 predicted scores (PredictedScores_septiles_v5.csv) and the
# observed outcomes (z-scored log crude prevalence) for the same 3,109
# contiguous U.S. counties.
#
# Outputs (written to output/observed_vs_predicted/):
#   1. ObsVsPred_agreement_table.csv
#        per outcome: Pearson r and Spearman rho between observed and
#        predicted values, % of counties in the same septile, % within one
#        septile, and the SD of observed and predicted values.
#   2. SuppFig_ObsVsPred_agreement_maps.png
#        12 panels (same layout and labels as Fig. 2). Each county is
#        coloured by predicted septile minus observed septile:
#        lower / same / higher, so over- and under-prediction can be seen
#        directly on the map. One shared legend.
#   3. Single-panel images of the same maps.
#   4. ObsVsPred_county_septiles.csv (observed and predicted septiles).
# =========================================================

library(tidyverse)
library(sf)
library(patchwork)

# =========================================================
# 1. FILE PATHS
# =========================================================

project_dir <- "."
reply_dir   <- "."

county_file <- "data/county_data_2022_model.csv"
# Predicted scores produced by "County-level Predicted Score Heat Maps_v5.R" (Fig. 2)
pred_file   <- "output/fig2_maps/PredictedScores_septiles_v5.csv"
shape_file  <- "data/shapefiles/tl_2023_us_county/tl_2023_us_county.shp"

output_dir  <- "output/observed_vs_predicted"
dir.create(output_dir, showWarnings = FALSE, recursive = TRUE)

# =========================================================
# 2. SETTINGS (same look as Fig. 2 v5)
# =========================================================

DROP_STATES <- c("AK", "HI")
FONT        <- "Arial"
BORDER_COL  <- "grey35"

FIG_WIDTH  <- 7.2
FIG_HEIGHT <- 6.6
FIG_DPI    <- 600
FIG_STYLE  <- list(title_size = 7, legend_size = 6, key_cm = 0.3, border_lwd = 0.03)

PANEL_WIDTH  <- 9
PANEL_HEIGHT <- 5.5
PANEL_DPI    <- 300
PANEL_STYLE  <- list(title_size = 16, legend_size = 12, key_cm = 0.5, border_lwd = 0.08)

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

# Predicted septile minus observed septile
DIFF_LABELS <- c(
  "Predicted lower (≥2 septiles)",
  "Predicted lower (1 septile)",
  "Same septile",
  "Predicted higher (1 septile)",
  "Predicted higher (≥2 septiles)"
)
DIFF_PALETTE <- setNames(c("#2166AC", "#92C5DE", "#EDEDED", "#F4A582", "#B2182B"), DIFF_LABELS)
LEGEND_TITLE <- "Predicted vs observed septile"

# =========================================================
# 3. DATA
# =========================================================

county_dat <- read_csv(county_file, show_col_types = FALSE)
county_dat <- county_dat %>%
  filter(Year == max(Year, na.rm = TRUE), !StateAbbr %in% DROP_STATES) %>%
  mutate(GEOID = sprintf("%05d", as.integer(FIPS))) %>%
  select(GEOID, all_of(names(OUTCOMES)))

pred <- read_csv(pred_file, show_col_types = FALSE, col_types = cols(GEOID = col_character())) %>%
  mutate(GEOID = str_pad(GEOID, 5, pad = "0"))

dat <- pred %>% inner_join(county_dat, by = "GEOID")
cat("Counties with observed and predicted values:", nrow(dat), "(should be 3,109)\n")

county_map <- st_read(shape_file, quiet = TRUE) %>%
  mutate(GEOID = as.character(GEOID)) %>%
  filter(GEOID %in% dat$GEOID)

# Septile helper (same rule as v5)
septile <- function(x, n = 7) {
  qs <- as.numeric(quantile(x, probs = seq(0, 1, length.out = n + 1), na.rm = TRUE, type = 7))
  if (length(unique(qs)) == length(qs)) {
    as.integer(cut(x, breaks = qs, include.lowest = TRUE, labels = FALSE))
  } else {
    ntile(x, n)
  }
}

# =========================================================
# 4. AGREEMENT STATISTICS
# =========================================================

agree_rows <- list()
for (i in seq_along(OUTCOMES)) {
  oc  <- names(OUTCOMES)[i]
  obs <- dat[[oc]]
  prd <- dat[[paste0(oc, "_PredictedScore")]]
  s_o <- septile(obs)
  s_p <- dat[[paste0(oc, "_Septile")]]

  dat[[paste0(oc, "_ObsSeptile")]]  <- s_o
  dat[[paste0(oc, "_SeptileDiff")]] <- s_p - s_o

  agree_rows[[oc]] <- tibble(
    Panel = paste0(PANEL_LETTERS[i], ")"),
    Outcome = unname(OUTCOMES[i]),
    Pearson_r = cor(obs, prd),
    Spearman_rho = cor(obs, prd, method = "spearman"),
    Same_septile_pct = 100 * mean(s_p == s_o),
    Within_one_septile_pct = 100 * mean(abs(s_p - s_o) <= 1),
    SD_observed = sd(obs),
    SD_predicted = sd(prd)
  )
}
agree_tbl <- bind_rows(agree_rows)
print(agree_tbl %>% mutate(across(where(is.numeric), ~ round(.x, 3))), n = Inf, width = Inf)
cat("Chance agreement: same septile = 14.3%, within one septile = 38.8%\n")

# =========================================================
# 5. AGREEMENT MAPS
# =========================================================

diff_to_class <- function(d) {
  cut(d, breaks = c(-Inf, -2, -1, 0, 1, Inf), labels = DIFF_LABELS, right = TRUE)
}
# breaks: (-Inf,-2] = lower >=2; (-2,-1] = lower 1; (-1,0] = same; (0,1] = higher 1; (1,Inf) = higher >=2

make_panel <- function(i, style) {
  oc <- names(OUTCOMES)[i]
  map_df <- county_map %>%
    left_join(dat %>% select(GEOID, d = all_of(paste0(oc, "_SeptileDiff"))), by = "GEOID") %>%
    mutate(diff_class = factor(diff_to_class(d), levels = DIFF_LABELS))

  ggplot(map_df) +
    geom_sf(aes(fill = diff_class), colour = BORDER_COL, linewidth = style$border_lwd) +
    coord_sf(xlim = c(-125, -66.5), ylim = c(24, 50.5), expand = FALSE) +
    scale_fill_manual(values = DIFF_PALETTE, limits = DIFF_LABELS, drop = FALSE,
                      na.translate = FALSE, name = LEGEND_TITLE,
                      guide = guide_legend(nrow = 1, title.position = "top", title.hjust = 0.5,
                                           override.aes = list(colour = NA))) +
    labs(title = paste0(PANEL_LETTERS[i], ") ", unname(OUTCOMES[i]))) +
    theme_void(base_family = FONT) +
    theme(
      plot.title   = element_text(family = FONT, size = style$title_size, colour = "black",
                                  hjust = 0, margin = margin(b = 1)),
      legend.title = element_text(family = FONT, size = style$legend_size, colour = "black"),
      legend.text  = element_text(family = FONT, size = style$legend_size, colour = "black",
                                  margin = margin(l = 1, r = 1)),
      legend.position   = "bottom",
      legend.key        = element_blank(),
      legend.key.width  = unit(style$key_cm, "cm"),
      legend.key.height = unit(style$key_cm, "cm"),
      legend.key.spacing.x = unit(4, "pt"),
      legend.margin     = margin(0, 0, 0, 0),
      plot.margin = margin(2, 2, 2, 2),
      plot.background  = element_rect(fill = "white", colour = NA),
      panel.background = element_rect(fill = "white", colour = NA)
    )
}

png_device <- if (requireNamespace("ragg", quietly = TRUE)) ragg::agg_png else "png"

# Combined figure: one shared legend at the bottom
panels <- lapply(seq_along(OUTCOMES), make_panel, style = FIG_STYLE)
supp_fig <- wrap_plots(panels, ncol = 3) +
  plot_layout(guides = "collect") &
  theme(legend.position = "bottom")

fig_file <- file.path(output_dir, "SuppFig_ObsVsPred_agreement_maps.png")
ggsave(fig_file, supp_fig, width = FIG_WIDTH, height = FIG_HEIGHT, dpi = FIG_DPI,
       bg = "white", device = png_device)

# Single-panel images
for (i in seq_along(OUTCOMES)) {
  f <- file.path(output_dir, sprintf("SuppFig_ObsVsPred_%s_%s.png",
                                     PANEL_LETTERS[i], names(OUTCOMES)[i]))
  ggsave(f, make_panel(i, PANEL_STYLE), width = PANEL_WIDTH, height = PANEL_HEIGHT,
         dpi = PANEL_DPI, bg = "white", device = png_device)
}

# =========================================================
# 6. EXPORT TABLES
# =========================================================

write_csv(agree_tbl, file.path(output_dir, "ObsVsPred_agreement_table.csv"))
write_csv(dat %>% select(GEOID, county_name, StateAbbr,
                         ends_with("_Septile"), ends_with("_ObsSeptile"), ends_with("_SeptileDiff")),
          file.path(output_dir, "ObsVsPred_county_septiles.csv"))

cat("Saved to:", output_dir, "\n")
