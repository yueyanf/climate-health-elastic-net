# ============================================================
# Climate risk perception (CRP) index: construction and reliability checks
# Produces Supplementary Table 5.
#
# Requires the five YCOM indicators (columns named in ITEMS below, in % of
# adults) in data/county_data_2022.csv; see README and data_dictionary.csv.
#
# This script:
#   1. confirms that the CRP index is the unweighted mean of the five YCOM
#      indicators on their original scale (percentage of adults);
#   2. reports the standard deviation of each indicator and its share of the
#      total, to show that no indicator dominates the unstandardized mean;
#   3. reports inter-indicator correlations and indicator-index correlations;
#   4. computes Cronbach's alpha (raw and standardized);
#   5. compares the index with two alternatives: the mean of standardized
#      indicators and the first principal component.
# No models are fitted. Results are written to a new folder.
# ============================================================

library(readr)
library(dplyr)
library(tibble)
library(openxlsx)

# ------------------------------------------------------------
# 1. CONFIG
# ------------------------------------------------------------
BASE_DIR <- "."

# Use the file WITHOUT "logit-std" in its name: it keeps the YCOM indicators
# on their original scale (percentage of adults). Change the path if needed.
RAW_FILE <- "data/county_data_2022.csv"

YEAR_KEEP <- 2022
# Keep all 3,144 counties so the reliability statistics match
# Supplementary Table 5. Set to c("AK", "HI") to use the 3,109-county
# analysis sample instead.
DROP_STATES <- character(0)

OUTPUT_DIR <- "output/crp_index_check"
dir.create(OUTPUT_DIR, showWarnings = FALSE, recursive = TRUE)
EXPORT_XLSX <- file.path(OUTPUT_DIR, "CRP_index_check_results.xlsx")

# Five YCOM indicators and the composite index as named in the data file
ITEMS <- c(
  "Belief_exp"                = "Experience",
  "RiskPerceptions_futuregen" = "Future generations",
  "RiskPerceptions_harmus"    = "Harm to the U.S.",
  "RiskPerceptions_personal"  = "Personal harm",
  "RiskPerceptions_timing"    = "Perceived timing of impacts"
)
CRP_COL <- "New_Risk perception index"

# ------------------------------------------------------------
# 2. DATA
# ------------------------------------------------------------
raw <- read_csv(RAW_FILE, show_col_types = FALSE)
if ("Year" %in% names(raw)) raw <- raw %>% filter(Year == YEAR_KEEP)
if (length(DROP_STATES) > 0) raw <- raw %>% filter(!StateAbbr %in% DROP_STATES)

missing_cols <- setdiff(c(names(ITEMS), CRP_COL), names(raw))
if (length(missing_cols) > 0) stop("Missing columns: ", paste(missing_cols, collapse = ", "))

X   <- as.data.frame(raw[, names(ITEMS)])
crp <- raw[[CRP_COL]]

# Missing data: counties lacking any indicator or the index
ok           <- complete.cases(cbind(X, crp))
n_counties   <- nrow(X)
n_incomplete <- sum(!ok)
cat("Counties:", n_counties, "| with any missing indicator/index:", n_incomplete, "\n")

X   <- X[ok, , drop = FALSE]
crp <- crp[ok]

# ------------------------------------------------------------
# 3. CHECK 1: is the index the unweighted mean of the raw indicators?
# ------------------------------------------------------------
raw_mean     <- rowMeans(X)
max_abs_diff <- max(abs(raw_mean - crp))
cat("Max |raw mean - CRP index| =", signif(max_abs_diff, 3),
    "(close to 0 means the index is the unweighted raw mean)\n")

# ------------------------------------------------------------
# 4. CHECK 2: descriptives and contribution of each indicator
# ------------------------------------------------------------
sds <- sapply(X, sd)
item_desc <- tibble(
  Indicator = unname(ITEMS[names(X)]),
  Mean = sapply(X, mean),
  SD = sds,
  SD_share = sds / sum(sds),                         # rough share of each indicator in the raw mean
  r_with_index = sapply(X, function(v) cor(v, crp)),
  r_with_rest = sapply(names(X), function(v)         # corrected item-total correlation
    cor(X[[v]], rowMeans(X[, setdiff(names(X), v), drop = FALSE])))
)

# ------------------------------------------------------------
# 5. CHECK 3: inter-indicator correlations
# ------------------------------------------------------------
R <- cor(X)
dimnames(R) <- list(unname(ITEMS[names(X)]), unname(ITEMS[names(X)]))
off_diag <- R[upper.tri(R)]

# ------------------------------------------------------------
# 6. CHECK 4: Cronbach's alpha (computed directly, no extra package)
# ------------------------------------------------------------
k <- ncol(X)
alpha_raw <- (k / (k - 1)) * (1 - sum(apply(X, 2, var)) / var(rowSums(X)))
mean_r    <- mean(off_diag)
alpha_std <- k * mean_r / (1 + (k - 1) * mean_r)

# ------------------------------------------------------------
# 7. CHECK 5: alternative ways of combining the indicators
# ------------------------------------------------------------
z_mean <- rowMeans(scale(X))                         # standardize first, then average
pca    <- prcomp(X, center = TRUE, scale. = TRUE)
pc1    <- pca$x[, 1]
pc1_var_share <- summary(pca)$importance["Proportion of Variance", 1]
pc1_loadings  <- abs(pca$rotation[, 1])

alternatives <- tibble(
  Alternative = c("Mean of standardized indicators", "First principal component"),
  r_with_CRP_index = c(cor(z_mean, crp), abs(cor(pc1, crp)))
)

# ------------------------------------------------------------
# 8. SUMMARY FOR THE TEXT
# ------------------------------------------------------------
summary_tbl <- tibble(
  Item = c(
    "Counties",
    "Counties with missing indicator or index",
    "Max |raw mean - CRP index|",
    "Indicator SD range (percentage points)",
    "Indicator SD share range",
    "Inter-indicator r (range)",
    "Inter-indicator r (mean)",
    "Indicator-index r (range)",
    "Cronbach's alpha (raw)",
    "Cronbach's alpha (standardized)",
    "r: CRP index vs mean of standardized indicators",
    "r: CRP index vs first principal component",
    "First principal component: proportion of variance"
  ),
  Value = c(
    n_counties,
    n_incomplete,
    signif(max_abs_diff, 3),
    paste0(sprintf("%.1f", min(sds)), "–", sprintf("%.1f", max(sds))),
    paste0(sprintf("%.0f%%", 100 * min(item_desc$SD_share)), "–", sprintf("%.0f%%", 100 * max(item_desc$SD_share))),
    paste0(sprintf("%.2f", min(off_diag)), "–", sprintf("%.2f", max(off_diag))),
    sprintf("%.2f", mean_r),
    paste0(sprintf("%.2f", min(item_desc$r_with_index)), "–", sprintf("%.2f", max(item_desc$r_with_index))),
    sprintf("%.3f", alpha_raw),
    sprintf("%.3f", alpha_std),
    sprintf("%.4f", alternatives$r_with_CRP_index[1]),
    sprintf("%.4f", alternatives$r_with_CRP_index[2]),
    sprintf("%.3f", pc1_var_share)
  )
)

print(summary_tbl, n = Inf, width = Inf)
print(item_desc, width = Inf)
print(round(R, 2))

# ------------------------------------------------------------
# 9. EXPORT
# ------------------------------------------------------------
wb <- createWorkbook()
addWorksheet(wb, "Summary_for_text");   writeData(wb, "Summary_for_text", summary_tbl)
addWorksheet(wb, "Indicator_stats");    writeData(wb, "Indicator_stats", item_desc)
addWorksheet(wb, "Correlation_matrix"); writeData(wb, "Correlation_matrix", round(R, 3), rowNames = TRUE)
addWorksheet(wb, "Alternatives");       writeData(wb, "Alternatives", alternatives)
addWorksheet(wb, "PC1_loadings")
writeData(wb, "PC1_loadings",
          tibble(Indicator = unname(ITEMS[names(pc1_loadings)]), Loading = unname(pc1_loadings)))
saveWorkbook(wb, EXPORT_XLSX, overwrite = TRUE)
cat("Saved:", EXPORT_XLSX, "\n")
