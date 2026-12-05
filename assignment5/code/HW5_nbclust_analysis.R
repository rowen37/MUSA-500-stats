# HW5 Part A, script 2: scree plot and NbClust to choose the number of clusters.
# Run from assignment5/:  Rscript code/HW5_nbclust_analysis.R
# Reads data/processed_prepare/scaled_data.Rds (built by HW5_prepare_data.R).

source("code/HW5_parameters.R")
library(NbClust)

if (!file.exists("data/processed_prepare/scaled_data.Rds")) source("code/HW5_prepare_data.R")
df <- readRDS("data/processed_prepare/scaled_data.Rds")
stopifnot(nrow(df) == HW5_N, identical(colnames(df), HW5_VARS))

dir.create("output", showWarnings = FALSE)
dir.create("data/processed_nbclust", recursive = TRUE, showWarnings = FALSE)
sink("output/nbclust_R_output.txt", split = TRUE)

# 1. Scree plot (course code). With standardised data the k = 1 within-cluster
#    sum of squares is (n - 1) x number of variables = 1719 x 5 = 8595.
wss <- numeric(length(HW5_SCREE_K))
wss[1] <- (nrow(df) - 1) * sum(apply(df, 2, var))
stopifnot(abs(wss[1] - (HW5_N - 1) * length(HW5_VARS)) < 1e-8)
set.seed(HW5_SEED)
for (i in HW5_SCREE_K[-1]) {
  wss[i] <- sum(kmeans(df, centers = i, nstart = HW5_NSTART,
                       iter.max = HW5_ITER_MAX, algorithm = HW5_ALGORITHM)$withinss)
}
scree <- data.frame(k = HW5_SCREE_K, wss = round(wss, 2),
                    pct_drop_from_previous = round(c(NA, -diff(wss) / head(wss, -1) * 100), 1))
write.csv(scree, "data/processed_nbclust/scree_wss.csv", row.names = FALSE)
cat("\nWithin-cluster sum of squares by k:\n"); print(scree)

png("output/fig_01_scree_plot.png", width = 7, height = 5, units = "in", res = 300)
plot(HW5_SCREE_K, wss, type = "b", pch = 19,
     xlab = "Number of clusters", ylab = "Within groups sum of squares",
     main = "Scree plot of k-means solutions (standardised variables)")
dev.off()

# 2. NbClust with the 26 indices. NbClust draws the Hubert and D index plots itself;
#    the png device below saves each of its pages as a separate file.
# NbClust 3.0.1 internally resets its seed to 1 and uses its own kmeans defaults
# (nstart = 1, iter.max = 10). HW5_NSTART/HW5_ITER_MAX above govern the scree
# calculations and Part C, not the package's internal index calculations.
png("output/fig_03_nbclust_graphical_%d.png", width = 8, height = 6, units = "in", res = 300)
set.seed(HW5_SEED)
nc <- NbClust(df, distance = HW5_NB_DISTANCE, min.nc = HW5_NB_MIN, max.nc = HW5_NB_MAX,
              method = HW5_NB_METHOD, index = HW5_NB_INDEX)
dev.off()
saveRDS(nc, "data/processed_nbclust/nbclust_result.Rds")

# 3. Votes. Hubert and D index are graphical methods and are recorded as 0 in Best.n.
best <- data.frame(index      = colnames(nc$Best.nc),
                   best_k     = as.integer(nc$Best.nc["Number_clusters", ]),
                   index_value = round(as.numeric(nc$Best.nc["Value_Index", ]), 4),
                   row.names  = NULL)
best$graphical <- best$index %in% c("Hubert", "Dindex")
write.csv(best, "output/table_02_nbclust_votes.csv", row.names = FALSE)
cat("\nBest number of clusters by index:\n"); print(best)

valid_vote <- !best$graphical & !is.na(best$best_k) &
  best$best_k >= HW5_NB_MIN & best$best_k <= HW5_NB_MAX
votes <- table(best$best_k[valid_vote])
cat("\nVotes by number of clusters:\n"); print(votes)

png("output/fig_02_nbclust_votes.png", width = 7, height = 5, units = "in", res = 300)
barplot(votes, xlab = "Number of clusters", ylab = "Number of criteria",
        main = paste("Number of clusters chosen by", sum(votes), "criteria"))
dev.off()

# 4. Fixed rule: the k with the most votes; a tie goes to the smaller k.
top <- as.integer(names(votes)[votes == max(votes)])
k_opt <- min(top)
tie <- length(top) > 1
cat("\nOptimal k (most votes", if (tie) "; tie broken by the smaller k" else "", "):", k_opt, "\n")
if (!is.na(HW5_K)) stopifnot(HW5_K == k_opt)

sink()

# 5. Hand-off note and session information.
handoff <- c(
  "Homework 5 Part A: scree plot and NbClust",
  sprintf("Data: %d block groups; variables %s; standardised with scale()", HW5_N,
          paste(HW5_VARS, collapse = ", ")),
  sprintf("Scree kmeans (and planned Part C): seed %d, nstart = %d, iter.max = %d",
          HW5_SEED, HW5_NSTART, HW5_ITER_MAX),
  "NbClust 3.0.1 internal kmeans: package resets seed to 1; nstart = 1, iter.max = 10 (package defaults, not overridden).",
  sprintf("NbClust: distance = %s, min.nc = %d, max.nc = %d, method = %s, index = %s",
          HW5_NB_DISTANCE, HW5_NB_MIN, HW5_NB_MAX, HW5_NB_METHOD, HW5_NB_INDEX),
  sprintf("Votes: %s", paste(sprintf("k=%s: %d", names(votes), as.integer(votes)), collapse = "; ")),
  sprintf("Valid numeric votes: %d; graphical indices: %d; other excluded indices: %d",
          sum(valid_vote), sum(best$graphical), sum(!valid_vote & !best$graphical)),
  sprintf("Graphical indices (best_k = 0): %s", paste(best$index[best$graphical], collapse = ", ")),
  sprintf("Optimal k = %d%s", k_opt, if (tie) " (tie between the top values; smaller k taken)" else ""),
  sprintf("Scree WSS: k=1 %.0f; k=2 %.0f; k=3 %.0f; k=4 %.0f; k=5 %.0f; k=6 %.0f",
          wss[1], wss[2], wss[3], wss[4], wss[5], wss[6]),
  if (is.na(HW5_K)) sprintf("Next step: set HW5_K <- %d in code/HW5_parameters.R; Part C reads it for kmeans.", k_opt)
  else sprintf("HW5_parameters.R already sets HW5_K <- %d and matches this run; ready for Part C.", k_opt)
)
writeLines(handoff, "output/analysis_handoff_summary_nbclust.txt")
writeLines(capture.output(sessionInfo()), "output/session_info_nbclust.txt")
writeLines(handoff)
