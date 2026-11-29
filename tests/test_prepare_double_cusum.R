source("R/cusum_panel.R")
source("R/double_cusum.R")
source("R/double_cusum_scan.R")
source("R/double_cusum_tree.R")
source("R/center_by_segments.R")
source("R/estimate_residual_scale.R")
source("R/prepare_double_cusum.R")

# Only split 2 is eligible. Segment means are (0,4), (0,8), and (3,3).
x <- rbind(first = c(-1, 1, 3, 5), second = c(-2, 2, 6, 10),
           constant = c(3, 3, 3, 3))
colnames(x) <- paste0("t", 1:4)
original <- x
prepared <- prepare_double_cusum(x, height = 1, trim = 1)
expected_residuals <- rbind(c(-1, 1, -1, 1), c(-2, 2, -2, 2), c(0, 0, 0, 0))
dimnames(expected_residuals) <- dimnames(x)
expected_scale <- c(first = 1.4826, second = 2.9652, constant = 0.01)
stopifnot(identical(prepared$initial_tree$change_points, 2L),
          identical(prepared$residuals, expected_residuals),
          isTRUE(all.equal(prepared$scale, expected_scale, tolerance = 1e-12)),
          identical(x, original))
# The signal remains in raw x. Scoring residuals instead would remove it.
scores <- cusum_panel(x, scale = prepared$scale)
stopifnot(isTRUE(all.equal(unname(scores[, 2]),
                          c(-4/1.4826, -8/2.9652, 0), tolerance = 1e-12)),
          all(cusum_panel(prepared$residuals, scale = prepared$scale)[, 2] == 0))
# Reuse the existing two-child tree example to catch lost height/trim arguments.
branch <- c(8, 0, 0, 0, 0, 20, 20, 20, 20, 28)
both <- prepare_double_cusum(rbind(branch, branch), height = 2, trim = 1)
expected <- matrix(rep(c(4, -4, 0, 0, 0, 0, 0, 0, -4, 4), each = 2), nrow = 2)
stopifnot(identical(both$initial_tree$change_points, c(2L, 5L, 8L)),
          identical(unname(both$residuals), expected),
          isTRUE(all.equal(unname(both$scale), rep(8/3, 2), tolerance = 1e-12)))
cat("All Double CUSUM preparation tests passed.\n")
