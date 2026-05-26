# ================================================
# Network Comparison Analysis of Insomnia Symptoms
# Authors: Niloufar Moohebat & Farhad Khormaei
# Description:
# This script performs Network Comparison Test (NCT)
# between insomnia and non-insomnia groups.
# ================================================

# Install and load required packages
if (!require(haven)) install.packages("haven")
if (!require(NetworkComparisonTest)) install.packages("NetworkComparisonTest")
if (!require(dplyr)) install.packages("dplyr")
if (!require(reshape2)) install.packages("reshape2")
if (!require(qgraph)) install.packages("qgraph")

library(haven)
library(NetworkComparisonTest)
library(dplyr)
library(reshape2)
library(qgraph)

# Select input files
cat("Please select the insomnia group file (.sav or .csv):\n")

file_path1 <- file.choose()

if (tools::file_ext(file_path1) == "sav") {
  data_group1_raw <- read_sav(file_path1)
} else if (tools::file_ext(file_path1) == "csv") {
  data_group1_raw <- read.csv(file_path1)
} else {
  stop("Unsupported file format. Please select a .sav or .csv file.")
}

cat(sprintf("✅ Group 1 file loaded with %d rows.\n", nrow(data_group1_raw)))

cat("Please select the non-insomnia group file (.sav or .csv):\n")

file_path2 <- file.choose()

if (tools::file_ext(file_path2) == "sav") {
  data_group2_raw <- read_sav(file_path2)
} else if (tools::file_ext(file_path2) == "csv") {
  data_group2_raw <- read.csv(file_path2)
} else {
  stop("Unsupported file format. Please select a .sav or .csv file.")
}

cat(sprintf("✅ Group 2 file loaded with %d rows.\n", nrow(data_group2_raw)))

# Select numeric columns
data_group1 <- data_group1_raw[, sapply(data_group1_raw, is.numeric), drop = FALSE]
data_group2 <- data_group2_raw[, sapply(data_group2_raw, is.numeric), drop = FALSE]

common_nodes <- intersect(colnames(data_group1), colnames(data_group2))

if (length(common_nodes) < 2)
  stop("Not enough valid shared variables.")

data_group1 <- data_group1[, common_nodes]
data_group2 <- data_group2[, common_nodes]

cat(sprintf("✅ %d shared numeric variables selected:\n", length(common_nodes)))
print(common_nodes)

# Remove columns with zero variance or all NA
valid_cols <- function(data) {
  apply(data, 2, function(x)
    var(x, na.rm = TRUE) > 0 && !all(is.na(x)))
}

data_group1 <- data_group1[, valid_cols(data_group1), drop = FALSE]
data_group2 <- data_group2[, valid_cols(data_group2), drop = FALSE]

vars <- intersect(colnames(data_group1), colnames(data_group2))

if (length(vars) < 2)
  stop("Not enough valid variables after zero-variance removal.")

data_group1 <- data_group1[, vars]
data_group2 <- data_group2[, vars]

# Handle missing data
if (anyNA(data_group1) || anyNA(data_group2)) {

  cat("Removing rows with missing values...\n")

  data_group1 <- na.omit(data_group1)
  data_group2 <- na.omit(data_group2)

  cat("Dimensions after NA removal:\n")

  cat(
    "Group 1: Rows =", nrow(data_group1),
    ", Columns =", ncol(data_group1), "\n"
  )

  cat(
    "Group 2: Rows =", nrow(data_group2),
    ", Columns =", ncol(data_group2), "\n"
  )
}

if (nrow(data_group1) < 3 || nrow(data_group2) < 3) {
  stop("Sample size is too small after NA removal.")
}

if (nrow(data_group1) < 50 || nrow(data_group2) < 50) {
  warning("Sample sizes are below 50. Results may be unstable.")
}

# Correlation matrix check
cor1 <- cor(data_group1, use = "complete.obs")
cor2 <- cor(data_group2, use = "complete.obs")

if (nrow(cor1) != ncol(cor1) || nrow(cor2) != ncol(cor2)) {
  stop("Correlation matrix is not square.")
}

if (!all(is.finite(cor1)) || !all(is.finite(cor2))) {
  stop("Correlation matrix contains invalid values.")
}

# Run NCT
cat("\n⏳ Running Network Comparison Test...\n")

nct_results <- NCT(
  data1 = data_group1,
  data2 = data.frame(lapply(data_group2, as.numeric)),
  gamma = 0.25,
  it = 500,  # Increase to 1000+ for final analysis
  paired = FALSE,
  test.edges = TRUE,
  test.centrality = TRUE,
  centrality = c("strength", "expectedInfluence"),
  progressbar = TRUE
)

cat("✅ NCT completed successfully!\n")

# Display results
cat("\n--- Global Network Comparison Results ---\n")

cat("Global strength difference:\n")

cat(
  "Insomnia group:",
  round(nct_results$glstrinv.real[1], 3),
  "\n"
)

cat(
  "Non-insomnia group:",
  round(nct_results$glstrinv.real[2], 3),
  "\n"
)

cat(
  "p-value:",
  round(nct_results$glstrinv.pval, 3),
  "\n"
)

if (nct_results$glstrinv.pval < 0.05) {
  cat("The difference in global strength is statistically significant (p < 0.05)\n")
} else {
  cat("The difference in global strength is not statistically significant (p >= 0.05)\n")
}

cat("\n--- Significant Edge Differences ---\n")

if (nrow(nct_results$einv.pvals) > 0) {

  sig_edges <- nct_results$einv.pvals[
    nct_results$einv.pvals$p.value < 0.05,
  ]

  if (nrow(sig_edges) > 0) {

    cat("Edges with significant differences (p < 0.05):\n")

    print(sig_edges)

  } else {

    cat("No significant edge differences were found.\n")
  }
}

cat("\n--- Centrality Differences ---\n")

cat("p-values for centrality measures:\n")

print(nct_results$centrality.pval)

cat("\nCentrality measures for each group:\n")

print(nct_results$centrality)

# Save results
cat("\n💾 Saving results:\n")

cat("Please select a file for global results (e.g., NCT_Global_Results.csv):\n")

global_results_df <- data.frame(
  Test = c(
    "Global Structure Invariance",
    "Global Strength Invariance"
  ),
  p.value = c(
    nct_results$glstrinv.pval,
    nct_results$nwinv.pval
  )
)

write.csv(
  global_results_df,
  file = file.choose(new = TRUE),
  row.names = FALSE
)

cat("Please select a file for edge p-values (e.g., NCT_Edge_PValues.csv):\n")

edge_pvals_df <- reshape2::melt(
  nct_results$einv.pvals,
  na.rm = TRUE,
  value.name = "p.value"
)

colnames(edge_pvals_df) <- c("Node1", "Node2", "p.value")

edge_pvals_df <- edge_pvals_df[
  order(edge_pvals_df$p.value),
]

write.csv(
  edge_pvals_df,
  file = file.choose(new = TRUE),
  row.names = FALSE
)

cat("Please select a file for centrality p-values (e.g., NCT_Centrality_PValues.csv):\n")

cen_pvals_df <- data.frame(
  Node = names(nct_results$ceninv.pvals$strength),
  Strength_p.value = as.numeric(nct_results$ceninv.pvals$strength),
  ExpectedInfluence_p.value = as.numeric(nct_results$ceninv.pvals$expectedInfluence)
)

cen_pvals_df <- cen_pvals_df[
  order(cen_pvals_df$Strength_p.value),
]

write.csv(
  cen_pvals_df,
  file = file.choose(new = TRUE),
  row.names = FALSE
)

# Save plots
cat("Please select a file for the edge difference plot (e.g., NCT_Edge_Difference_Plot.pdf):\n")

pdf(
  file = file.choose(new = TRUE),
  width = 10,
  height = 8
)

plot(nct_results, what = "edge")

dev.off()

cat("Please select a file for network plots (e.g., NCT_Networks.pdf):\n")

pdf(
  file = file.choose(new = TRUE),
  width = 12,
  height = 6
)

par(mfrow = c(1, 2))

qgraph(
  nct_results$nw1,
  title = "Insomnia Group Network",
  layout = "spring",
  labels = vars
)

qgraph(
  nct_results$nw2,
  title = "Non-Insomnia Group Network",
  layout = "spring",
  labels = vars
)

dev.off()

cat("\n🎉 All analyses completed successfully!\n")
