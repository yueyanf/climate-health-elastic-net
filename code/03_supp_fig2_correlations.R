# Supplementary Fig. 2: Pearson correlations between social vulnerability
# indicators and health outcomes. Uses all counties in data/county_data_2022.csv.

# Load packages
library(ggplot2)
library(dplyr)
library(tidyr)
library(grid)

# Paths
DATA_PATH <- "data/county_data_2022.csv"
OUT_DIR <- "output/supp_fig2_correlations"

if (!dir.exists(OUT_DIR)) {
  dir.create(OUT_DIR, recursive = TRUE)
}

if (!file.exists(DATA_PATH)) {
  stop(paste0("can't find ", DATA_PATH))
}

# Variables
group1 <- c(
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

group2 <- c(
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

group1_var_labels <- c(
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

group2_var_labels <- c(
  "CHD_CrudePrev" = "CHD",
  "STROKE_CrudePrev" = "Stroke",
  "DIABETES_CrudePrev" = "Diabetes",
  "OBESITY_CrudePrev" = "Obesity",
  "CASTHMA_CrudePrev" = "Asthma",
  "COPD_CrudePrev" = "COPD",
  "ARTHRITIS_CrudePrev" = "Arthritis",
  "CANCER_CrudePrev" = "Cancer",
  "DEPRESSION_CrudePrev" = "Depression",
  "MHLTH_CrudePrev" = "Mental\ndistress",
  "COGNITION_CrudePrev" = "Cognitive\ndisability",
  "SLEEP_CrudePrev" = "Short\nsleep"
)

all_cols_unique <- unique(c(group1, group2))

# Read data
df <- read.csv(DATA_PATH, stringsAsFactors = FALSE, check.names = FALSE)

missing <- setdiff(all_cols_unique, colnames(df))
if (length(missing) > 0) {
  stop(paste("No existed:", paste(missing, collapse = ", ")))
}

# Keep only needed columns and convert to numeric
numeric_df <- df[, all_cols_unique, drop = FALSE]

for (col in all_cols_unique) {
  x <- trimws(as.character(numeric_df[[col]]))
  x[x %in% c("", "nan", "NaN", "None")] <- NA
  numeric_df[[col]] <- suppressWarnings(as.numeric(x))
}

# Drop rows with NA in any selected column
numeric_df <- numeric_df %>% drop_na(all_of(all_cols_unique))

# Matrices for correlation and p-values
corr_matrix <- matrix(
  NA_real_,
  nrow = length(group1),
  ncol = length(group2),
  dimnames = list(group1, group2)
)

pval_matrix <- matrix(
  NA_real_,
  nrow = length(group1),
  ncol = length(group2),
  dimnames = list(group1, group2)
)

# Pearson correlations
for (g1 in group1) {
  for (g2 in group2) {
    x <- numeric_df[[g1]]
    y <- numeric_df[[g2]]
    
    if (sd(x, na.rm = TRUE) == 0 || sd(y, na.rm = TRUE) == 0) {
      r <- NA_real_
      p <- NA_real_
    } else {
      test <- cor.test(x, y, method = "pearson")
      r <- unname(test$estimate)
      p <- test$p.value
    }
    
    corr_matrix[g1, g2] <- r
    pval_matrix[g1, g2] <- p
  }
}

# Convert to plotting data frame
plot_df <- expand.grid(
  y_var = group1,
  x_var = group2,
  stringsAsFactors = FALSE
)

plot_df$r <- mapply(function(yv, xv) corr_matrix[yv, xv], plot_df$y_var, plot_df$x_var)
plot_df$p <- mapply(function(yv, xv) pval_matrix[yv, xv], plot_df$y_var, plot_df$x_var)

plot_df$x_label <- ifelse(
  plot_df$x_var %in% names(group2_var_labels),
  group2_var_labels[plot_df$x_var],
  plot_df$x_var
)

plot_df$y_label <- ifelse(
  plot_df$y_var %in% names(group1_var_labels),
  group1_var_labels[plot_df$y_var],
  plot_df$y_var
)

# Significance stars
plot_df$stars <- ifelse(is.na(plot_df$p), "",
                        ifelse(plot_df$p < 0.001, "***",
                               ifelse(plot_df$p < 0.01, "**",
                                      ifelse(plot_df$p < 0.05, "*", ""))))

plot_df$label_r <- ifelse(is.na(plot_df$r), "NA", sprintf("%.3f", plot_df$r))

# Order factors
plot_df$x_label <- factor(plot_df$x_label, levels = unname(group2_var_labels[group2]))
plot_df$y_label <- factor(plot_df$y_label, levels = rev(unname(group1_var_labels[group1])))

# Bubble plot
p <- ggplot(plot_df, aes(x = x_label, y = y_label)) +
  geom_point(
    aes(size = abs(r), fill = r),
    shape = 21,
    color = "white",# "grey45",
    stroke = 0.25,
    alpha = 0.95
  ) +
  geom_text(aes(label = label_r), size = 5, fontface = "bold", color = "black") +
  geom_text(
    data = subset(plot_df, stars != ""),
    aes(label = stars),
    nudge_y = 0.28,
    size = 6,
    fontface = "bold",
    color = "black"
  ) +
  scale_size(range = c(5.5, 16), guide = "none") +
  scale_fill_gradientn(
    colors = c(
      "#AE454E",
      "#C96A76",   # -1
      "#E6B8C0",
      "#F7F7F7",   # 0
      "#C8D8E8",
      "#5E84AF",    # +1
      "#284D81"
    ),
    limits = c(-1.00, 1.00),
    breaks = c(-1.00, -0.50, 0.00, 0.50, 1.00),
    labels = function(x) sprintf("%.3f", x),
    oob = scales::squish,
    name = NULL
  ) +
  coord_fixed(clip = "off") +
  theme_minimal(base_size = 10) +
  theme(
    axis.title = element_blank(),
    axis.text.x = element_text(
      size = 11.5,
      angle = 0,
      hjust = 0.5,
      vjust = 1
    ),
    axis.text.y = element_text(size = 11),
    
    legend.text = element_text(size = 11),
    
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    panel.background = element_rect(fill = "white", color = NA),
    panel.border = element_rect(
      color = "black",
      fill = NA,
      linewidth = 0.4
    ),
    legend.position = "right",
    legend.box.margin = margin(0, 0, 0, 0),
    legend.margin = margin(0, 0, 0, 0),
    legend.spacing.y = unit(0, "cm"),
    legend.spacing.x = unit(0, "cm"),
    plot.margin = margin(t = 10, r = 10, b = 45, l = 10),
    plot.title = element_text(hjust = 0.5, size = 10, face = "plain")
  ) +
  guides(
    fill = guide_colorbar(
      barheight = unit(8, "cm"),
      barwidth = unit(0.6, "cm"),
      title.position = "right",
      label.position = "right"
    )
  ) +
  ggtitle(" ")

# Optional light grid lines
p <- p +
  geom_hline(
    yintercept = seq_along(levels(plot_df$y_label)) + 0.5,
    color = "#f2f2f2",
    linewidth = 0.4
  ) +
  geom_vline(
    xintercept = seq_along(levels(plot_df$x_label)) + 0.5,
    color = "#f2f2f2",
    linewidth = 0.4
  )

# Save
save_name <- "Pearson correlations coefficients_SVI and health_v2.png"
save_path <- file.path(OUT_DIR, save_name)

ggsave(
  save_path,
  plot = p,
  width = 16,
  height = 10,
  dpi = 300
)

cat("Save:", save_path, "\n")
print(p)