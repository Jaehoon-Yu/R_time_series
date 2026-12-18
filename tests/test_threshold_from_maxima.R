source("R/threshold_from_maxima.R")
source("R/cusum_panel.R")
source("R/double_cusum.R")
source("R/double_cusum_scan.R")
source("R/double_cusum_decision.R")

# Illustrative maxima, not generated bootstrap samples.
# Sort to 1,2,4,8. At probability .75, rank = 1 + 3*.75 = 3.25.
# Interpolate a quarter of the way from 4 to 8: threshold = 5.
maxima <- c(a = 8, b = 1, c = 4, d = 2)
original <- maxima
stopifnot(identical(threshold_from_maxima(maxima, q = 0.25), 5),
          identical(threshold_from_maxima(maxima, q = 0), 8),
          identical(threshold_from_maxima(maxima, q = 1), 1),
          identical(threshold_from_maxima(c(0, 0, 0)), 0),
          identical(threshold_from_maxima(2L), 2),
          identical(maxima, original))

# The scalar can be passed to the existing decision function after scaling.
# A score equal to the selected threshold must still be rejected.
panel <- rbind(c(0, 0, 4, 4), c(0, 0, 4, 4))
cutoff <- threshold_from_maxima(c(0.5, 1, 1.5, 2), q = 0.5)
accepted <- double_cusum_decision(panel, cutoff, scale = c(2, 2))
equal <- double_cusum_decision(panel,
  threshold_from_maxima(c(0.5, 1, 1.5, 2), q = 0), scale = c(2, 2))
stopifnot(cutoff == 1.25, accepted$statistic == 2,
          isTRUE(accepted$exceeds_threshold), accepted$split == 2L,
          identical(equal$exceeds_threshold, FALSE), is.na(equal$split))

# A matrix of all split scores is not one maximum per replicate.
for (bad in list(numeric(0), NULL, -1, c(1, NA), Inf, NaN, TRUE,
                 "2", 1 + 0i, matrix(1:4, 2), list(1, 2))) {
  caught <- tryCatch({ threshold_from_maxima(bad); FALSE },
                     error = function(e) TRUE)
  stopifnot(caught)
}
for (bad in list(numeric(0), NULL, -0.1, 1.1, NA, Inf, NaN,
                 TRUE, "0.01", 0.1 + 0i, c(0.1, 0.2), matrix(0.1))) {
  caught <- tryCatch({ threshold_from_maxima(maxima, bad); FALSE },
                     error = function(e) TRUE)
  stopifnot(caught)
}
cat("All threshold-from-maxima draft tests passed.\n")
