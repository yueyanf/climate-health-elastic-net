# ============================================================
# Supplementary Fig. 6 - CRP coefficients by stratum
#   a) U.S. Census region   (output of 09_sens_census_region.R)
#   b) Urban-rural status   (output of 09b_sens_urban_rural.R)
# Plot-only script: reads the saved "Details" sheets; no models are refitted.
# Arial, one font size, black text, panel border, outward ticks, legend
# below, capped 95% intervals, grey dashed lines between outcomes.
#
# Run from the repository root, after 09 and 09b.
# ============================================================

library(openxlsx)
library(dplyr)
library(ggplot2)
library(patchwork)

# ------------------------------------------------------------
# 1. PATHS
# ------------------------------------------------------------

REGION_XLSX <- "output/sens_census_region/Region_stratified_results.xlsx"     # from 09
UR_XLSX     <- "output/sens_urban_rural/Urban_rural_stratified_results.xlsx"   # from 09b
OUT_DIR     <- "output/supp_fig6"
dir.create(OUT_DIR, showWarnings = FALSE, recursive = TRUE)
FIG_PNG     <- file.path(OUT_DIR, "Supp_Fig6_CRP_by_region_urbanrural.png")
FIG_PDF     <- file.path(OUT_DIR, "Supp_Fig6_CRP_by_region_urbanrural.pdf")

FONT      <- "Arial"
FONT_SIZE <- 11

# ------------------------------------------------------------
# 2. SETTINGS
# ------------------------------------------------------------
OUTCOMES <- c("CHD", "Stroke", "Diabetes", "Obesity", "Asthma", "COPD",
              "Arthritis", "Cancer", "Depression", "Mental distress",
              "Cognitive disability", "Short sleep")

REGION_STRATA <- c("All counties", "Northeast", "Midwest", "South", "West")
REGION_COLS   <- c("All counties" = "black", "Northeast" = "#0072B2",
                   "Midwest" = "#009E73", "South" = "#D55E00", "West" = "#CC79A7")

UR_STRATA <- c("All counties", "Metropolitan", "Nonmetropolitan")
UR_COLS   <- c("All counties" = "black", "Metropolitan" = "#E69F00",
               "Nonmetropolitan" = "#56B4E9")

region <- read.xlsx(REGION_XLSX, sheet = "Details")
ur     <- read.xlsx(UR_XLSX,     sheet = "Details")

# Same x-range in both panels so coefficients can be compared by eye
X_LIM <- range(c(region$CI_low, region$CI_high, ur$CI_low, ur$CI_high, 0), na.rm = TRUE)
X_LIM <- c(floor(X_LIM[1] * 10) / 10, max(0.05, ceiling(X_LIM[2] * 20) / 20))

# ------------------------------------------------------------
# 3. ONE PANEL
# ------------------------------------------------------------
make_panel <- function(res, strata, cols, dodge, show_y, tag) {
  offsets <- setNames(seq(-1, 1, length.out = length(strata)) * -dodge * (length(strata) - 1) / 2,
                      strata)                           # first stratum on top
  df <- res %>%
    filter(Outcome %in% OUTCOMES, Stratum %in% strata) %>%
    mutate(Stratum = factor(Stratum, levels = strata),
           y_pos   = length(OUTCOMES) + 1 - match(Outcome, OUTCOMES) +
                     offsets[as.character(Stratum)])

  ggplot(df, aes(y = y_pos, x = CRP_coef, colour = Stratum)) +
    # grey dashed lines between health outcomes
    geom_hline(yintercept = seq(1.5, length(OUTCOMES) - 0.5, by = 1),
               linetype = "dashed", colour = "grey70", linewidth = 0.4) +
    geom_vline(xintercept = 0, linetype = "dashed", colour = "grey50") +
    geom_errorbar(aes(xmin = CI_low, xmax = CI_high), orientation = "y",
                  width = 0.09, linewidth = 0.5, key_glyph = "path", na.rm = TRUE) +
    geom_point(size = 1.8) +
    scale_y_continuous(breaks = rev(seq_along(OUTCOMES)),
                       labels = if (show_y) OUTCOMES else NULL,
                       limits = c(0.4, length(OUTCOMES) + 0.6),   # same y-range in a) and b),
                       expand = c(0, 0)) +                        # so separators line up
    scale_x_continuous(limits = X_LIM) +
    scale_colour_manual(values = cols, breaks = strata, name = NULL) +
    labs(x = "Climate risk perception coefficient\n",
         y = NULL, tag = tag) +
    guides(colour = guide_legend(nrow = 2,   # two rows in both panels
                                 override.aes = list(linewidth = 0.6))) +
    theme_bw(base_size = FONT_SIZE, base_family = FONT) +
    theme(
      text               = element_text(family = FONT, size = FONT_SIZE, colour = "black"),
      axis.text          = element_text(family = FONT, size = FONT_SIZE, colour = "black"),
      axis.title         = element_text(family = FONT, size = FONT_SIZE, colour = "black"),
      axis.title.x       = element_text(margin = margin(t = 8), hjust = 0.5),
      legend.text        = element_text(family = FONT, size = FONT_SIZE, colour = "black"),
      plot.tag           = element_text(family = FONT, size = FONT_SIZE, face = "bold", colour = "black"),
      panel.border       = element_rect(fill = NA, colour = "black", linewidth = 0.6),
      axis.ticks         = element_line(colour = "black", linewidth = 0.5),
      axis.ticks.length  = unit(0.15, "cm"),
      axis.ticks.length.y = if (show_y) unit(0.15, "cm") else unit(0, "cm"),
      panel.grid.major.y = element_blank(),
      panel.grid.minor   = element_blank(),
      panel.grid.major.x = element_line(colour = "grey90", linewidth = 0.4),
      legend.position    = "bottom",
      legend.key.width   = unit(0.9, "cm"),
      legend.background  = element_blank(),
      legend.key         = element_blank()
    )
}

p_a <- make_panel(region, REGION_STRATA, REGION_COLS, dodge = 0.15, show_y = TRUE,  tag = "a)")
p_b <- make_panel(ur,     UR_STRATA,     UR_COLS,     dodge = 0.20, show_y = FALSE, tag = "b)")

p <- p_a + p_b + plot_layout(widths = c(1, 1))

# ------------------------------------------------------------
# 4. SAVE
# ------------------------------------------------------------
png_device <- if (requireNamespace("ragg", quietly = TRUE)) ragg::agg_png else "png"
ggsave(FIG_PNG, p, width = 10, height = 8.5, dpi = 300, bg = "white", device = png_device)
ggsave(FIG_PDF, p, width = 10, height = 8.5, device = cairo_pdf)
cat("Saved:", FIG_PNG, "\n", "Saved:", FIG_PDF, "\n")
