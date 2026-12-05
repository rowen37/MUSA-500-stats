# HW5 fixed settings: the single source of every parameter used in the analysis.
# Every script and the report source this file; do not repeat these numbers elsewhere.
# Run all code from assignment5/ (for example: Rscript code/HW5_nbclust_analysis.R).

HW5_SEED        <- 671                      # group seed used in HW2 and HW4
HW5_VARS        <- c("MEDHVAL", "MEDHHINC", "PCTBACHMOR",
                     "PCTSINGLES", "PCTVACANT")   # order of the assignment; selected by name
HW5_N           <- 1720                     # Philadelphia block groups
HW5_SCREE_K     <- 1:20                     # numbers of clusters on the scree plot
HW5_NB_MIN      <- 2                        # NbClust min.nc
HW5_NB_MAX      <- 15                       # NbClust max.nc
HW5_NB_DISTANCE <- "euclidean"              # NbClust distance
HW5_NB_METHOD   <- "kmeans"                 # NbClust method
HW5_NB_INDEX    <- "all"                    # 26 indices (excludes GAP, Gamma, Gplus, Tau)
HW5_NSTART      <- 25                       # random starting sets of centres (course code)
HW5_ITER_MAX    <- 100                      # maximum iterations; only prevents early stopping
HW5_ALGORITHM   <- "Hartigan-Wong"          # R's default k-means algorithm
HW5_K           <- 2                        # 8 of 24 valid votes; largest vote count, no tie

# Variable definitions follow the instructor's assignment text.
HW5_LABELS <- c(
  MEDHVAL    = "Median house value (USD)",
  MEDHHINC   = "Median household income (USD)",
  PCTBACHMOR = "Percent of individuals with at least a bachelor's degree",
  PCTSINGLES = "Percent of single/detached housing units",
  PCTVACANT  = "Percent of vacant housing units"
)

# Every script runs from assignment5/; stop early with a clear message otherwise.
if (!file.exists("data/RegressionData.csv"))
  stop("Run this code from the assignment5/ folder, e.g. Rscript code/HW5_prepare_data.R")
