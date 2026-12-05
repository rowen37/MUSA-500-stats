# HW5 Part A, script 1: read, check, describe and standardise the course data.
# Run from assignment5/:  Rscript code/HW5_prepare_data.R
# Writes output/table_01_variable_summary.csv and data/processed_prepare/.

source("code/HW5_parameters.R")

dir.create("output", showWarnings = FALSE)
dir.create("data/processed_prepare", recursive = TRUE, showWarnings = FALSE)

data <- read.csv("data/RegressionData.csv")

# Checks against the facts verified when the data were added to the repository.
stopifnot(nrow(data) == HW5_N,
          all(c("POLY_ID", HW5_VARS) %in% names(data)),
          !anyNA(data[, c("POLY_ID", HW5_VARS)]),
          !anyDuplicated(data$POLY_ID),
          identical(sort(data$POLY_ID), seq_len(HW5_N)))

# Descriptive statistics in original units (table 01, used in the Introduction).
x <- data[, HW5_VARS]
dollars <- HW5_VARS %in% c("MEDHVAL", "MEDHHINC")
digits <- ifelse(dollars, 0, 2)
summary_table <- data.frame(
  variable    = HW5_VARS,
  description = unname(HW5_LABELS[HW5_VARS]),
  mean        = round(sapply(x, mean), digits),
  sd          = round(sapply(x, sd), digits),
  min         = round(sapply(x, min), digits),
  median      = round(sapply(x, median), digits),
  max         = round(sapply(x, max), digits),
  n_zero      = sapply(x, function(v) sum(v == 0)),
  row.names   = NULL
)
write.csv(summary_table, "output/table_01_variable_summary.csv", row.names = FALSE)

# Standardise as in the course code: mean 0 and standard deviation 1 for each variable.
# Columns are selected by name because the CSV order differs from the assignment order.
df <- scale(data[, HW5_VARS])
stopifnot(max(abs(colMeans(df))) < 1e-10,
          max(abs(apply(df, 2, sd) - 1)) < 1e-10)

saveRDS(data, "data/processed_prepare/regression_data.Rds")
saveRDS(df, "data/processed_prepare/scaled_data.Rds")

print(summary_table)
cat("Prepared", nrow(df), "block groups and", ncol(df), "standardised variables.\n")
