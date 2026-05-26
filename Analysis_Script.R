# ================================================
# Network Analysis of Insomnia - Comparative Study
# Authors: Niloufar Moohebat & Farhad Khormaei
# Date: 2025
# ================================================

# 1. Install and load required packages -----------------
packages <- c("haven", "NetworkComparisonTest", "dplyr", "reshape2", "qgraph", "bootnet")

for (pkg in packages) {
  if (!require(pkg, character.only = TRUE)) {
    install.packages(pkg, dependencies = TRUE)
    library(pkg, character.only = TRUE)
  }
}

# 2. Load data ---------------------------------------
cat("Select the file for Poor Sleepers group:\n")
file1 <- file.choose()
data_poor <- if (tools::file_ext(file1) == "sav") {
  haven::read_sav(file1)
} else {
  read.csv(file1)
}

cat("Select the file for Good Sleepers group:\n")
file2 <- file.choose()
data_good <- if (tools::file_ext(file2) == "sav") {
  haven::read_sav(file2)
} else {
  read.csv(file2)
}

# 3. Data preparation --------------------------------
# Select numeric columns
numeric_cols <- intersect(
  colnames(data_poor)[sapply(data_poor, is.numeric)],
  colnames(data_good)[sapply(data_good, is.numeric)]
)

data_poor <- data_poor[, numeric_cols, drop = FALSE]
data_good <- data_good[, numeric_cols, drop = FALSE]

# Remove columns with zero variance or all NA
valid_cols <- function(df) {
  apply(df, 2, function(x) var(x, na.rm = TRUE) > 0 && !all(is.na(x)))
}

data_poor <- data_poor[, valid_cols(data_poor), drop = FALSE]
data_good <- data_good[, valid_cols(data_good), drop = FALSE]

# Handle missing data
data_poor <- na.omit(data_poor)
data_good <- na.omit(data_good)

cat(sprintf("Final sample sizes: Poor Sleepers = %d, Good Sleepers = %d\n", 
            nrow(data_poor), nrow(data_good)))

# 4. Network Comparison Test (NCT) -------------------
cat("\nRunning Network Comparison Test...\n")

nct_result <- NCT(
  data1 = data_poor,
  data2 = data_good,
  gamma = 0.5,                    # EBIC tuning parameter
  it = 1000,                      # Number of permutations (increase for final analysis)
  test.edges = TRUE,
  test.centrality = TRUE,
  centrality = c("strength", "expectedInfluence"),
  progressbar = TRUE,
  verbose = TRUE
)

# 5. Save results ------------------------------------
# Save NCT results
saveRDS(nct_result, "NCT_Results.rds")

# Export key results to CSV
write.csv(nct_result$glstrinv.pval, "Global_Strength_Invariance.csv", row.names = FALSE)

# 6. Visualization -----------------------------------
pdf("Network_Comparison_Plots.pdf", width = 12, height = 6)
par(mfrow = c(1, 2))
qgraph(nct_result$nw1, title = "Poor Sleepers Network", layout = "spring")
qgraph(nct_result$nw2, title = "Good Sleepers Network", layout = "spring")
dev.off()

cat("\nAnalysis completed successfully!\n")
cat("Results saved.\n")
