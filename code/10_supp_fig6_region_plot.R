# ============================================================
# Supplementary Fig. 6 — CRP coefficients by U.S. Census region
# Plot-only script: reads the results already saved by
# 09_sens_census_region.R (sheet "Details"); no models are refitted.
#
# Changes from the previous version:
#   - panel border; tick marks pointing outward
#   - legend below the x-axis; legend keys are horizontal lines
#   - Arial for all text; one font size and black colour for all text
#   - vertical caps at both ends of each 95% interval
# ============================================================

library(openxlsx)
library(dplyr)
library(ggplot2)

# ------------------------------------------------------------
# 1. PATHS
# ------------------------------------------------------------
RES_DIR  <- "output/sens_census_region"
RES_XLSX <- file.path(RES_DIR, "Region_stratified_results.xlsx")
FIG_PNG  <- file.path(RES_DIR, "Supp_Fig6_CRP_by_region.png")
# FIG_PDF  <- file.path(RES_DIR, "Supp_Fig6_CRP_by_region.pdf")

FONT      <- "Arial"
FONT_SIZE <- 11          # one size for every piece of text in the figure

# ------------------------------------------------------------
# 2. DATA
# ------------------------------------------------------------
OUTCOMES <- c("CHD", "Stroke", "Diabetes", "Obesity", "Asthma", "COPD",
              "Arthritis", "Cancer", "Depression", "Mental distress",
              "Cognitive disability", "Short sleep")
STRATA <- c("All counties", "Northeast", "Midwest", "South", "West")
STRATUM_COLS <- c("All counties" = "black", "Northeast" = "#0072B2",
                  "Midwest" = "#009E73", "South" = "#D55E00", "West" = "#CC79A7")

res <- read.xlsx(RES_XLSX, sheet = "Details")

# Manual vertical dodging: CHD at the top, strata stacked within each outcome
DODGE   <- 0.15                                     # vertical gap between strata
offsets <- setNames(seq(2, -2) * DODGE, STRATA)     # All counties on top, West at bottom

plot_df <- res %>%
  filter(Outcome %in% OUTCOMES, Stratum %in% STRATA) %>%
  mutate(
    Stratum = factor(Stratum, levels = STRATA),
    y_base  = length(OUTCOMES) + 1 - match(Outcome, OUTCOMES),
    y_pos   = y_base + offsets[as.character(Stratum)]
  )

# ------------------------------------------------------------
# 3. PLOT
# ------------------------------------------------------------
p <- ggplot(plot_df, aes(y = y_pos, x = CRP_coef, colour = Stratum)) +
  geom_vline(xintercept = 0, linetype = "dashed", colour = "grey50") +
  geom_errorbar(aes(xmin = CI_low, xmax = CI_high),
                orientation = "y", width = 0.09, linewidth = 0.5,
                key_glyph = "path", na.rm = TRUE) +           # caps at both ends
  geom_point(size = 1.8) +
  scale_y_continuous(breaks = rev(seq_along(OUTCOMES)), labels = OUTCOMES,
                     expand = expansion(add = 0.5)) +
  scale_colour_manual(values = STRATUM_COLS, breaks = STRATA, name = NULL) +
  labs(x = "Climate risk perception coefficient\n(95% bootstrap interval)", y = NULL) +
  guides(colour = guide_legend(nrow = 1, override.aes = list(linewidth = 0.6))) +
  theme_bw(base_size = FONT_SIZE, base_family = FONT) +
  theme(
    text              = element_text(family = FONT, size = FONT_SIZE, colour = "black"),
    axis.text         = element_text(family = FONT, size = FONT_SIZE, colour = "black"),
    axis.title        = element_text(family = FONT, size = FONT_SIZE, colour = "black"),
    axis.title.x      = element_text(margin = margin(t = 8), hjust = 0.5),
    legend.text       = element_text(family = FONT, size = FONT_SIZE, colour = "black"),
    panel.border      = element_rect(fill = NA, colour = "black", linewidth = 0.6),
    axis.ticks        = element_line(colour = "black", linewidth = 0.5),
    axis.ticks.length = unit(0.15, "cm"),                    # positive = outward
    panel.grid.major.y = element_blank(),
    panel.grid.minor   = element_blank(),
    panel.grid.major.x = element_line(colour = "grey90", linewidth = 0.4),
    legend.position   = "bottom",
    legend.key.width  = unit(0.9, "cm"),
    legend.background = element_blank(),
    legend.key        = element_blank()
  )

# ------------------------------------------------------------
# 4. SAVE (PNG)
# ------------------------------------------------------------
png_device <- if (requireNamespace("ragg", quietly = TRUE)) ragg::agg_png else "png"
ggsave(FIG_PNG, p, width = 7, height = 8.5, dpi = 300, bg = "white", device = png_device)
# ggsave(FIG_PDF, p, width = 7, height = 8.5, device = cairo_pdf)
cat("Saved:", FIG_PNG, "\n")
