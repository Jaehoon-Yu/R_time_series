source("R/cusum_panel.R")
source("R/double_cusum.R")
source("R/double_cusum_scan.R")
source("R/double_cusum_tree.R")
source("R/center_by_segments.R")

# Root chooses 4 with score 16/sqrt(3); its left child chooses 2 with score 4.
panel <- rbind(c(0, 0, 4, 4, 10, 10), c(0, 0, 4, 4, 10, 10))
root <- double_cusum_tree(panel, height = 1, trim = 1)
tree <- double_cusum_tree(panel, height = 2, trim = 1)
stopifnot(identical(root$change_points, 4L),
          identical(tree$change_points, c(2L, 4L)),
          identical(tree$nodes$level, c(1L, 2L)),
          identical(tree$nodes$start, c(1L, 1L)),
          identical(tree$nodes$end, c(6L, 4L)),
          identical(tree$nodes$split, c(4L, 2L)),
          isTRUE(all.equal(tree$nodes$statistic, c(16/sqrt(3), 4))),
          identical(center_by_segments(panel, tree$change_points), matrix(0, 2, 6)))

# Both children are included at depth 2; their short children must stop.
branch <- c(8, 0, 0, 0, 0, 20, 20, 20, 20, 28)
both <- double_cusum_tree(rbind(branch, branch), height = 2, trim = 1)
stopifnot(identical(both$change_points, c(2L, 5L, 8L)),
          identical(both$nodes$level, c(1L, 2L, 2L)),
          identical(both$nodes$start, c(1L, 1L, 6L)),
          identical(both$nodes$end, c(10L, 5L, 10L)),
          identical(double_cusum_tree(rbind(branch, branch), 5, trim = 1), both))

# Even zero scores produce preparation candidates. These are not detections.
flat <- double_cusum_tree(matrix(3, 2, 8), height = 2, trim = 1)
stopifnot(identical(flat$change_points, c(2L, 4L)),
          all(flat$nodes$statistic == 0), all(flat$nodes$m == 1L))
single <- double_cusum_tree(matrix(c(0, 4), 1), height = 3)
stopifnot(identical(single$change_points, 1L), nrow(single$nodes) == 1L,
          identical(single$nodes$level, 1L))

expect_error <- function(expr) {
  caught <- tryCatch({ force(expr); FALSE }, error = function(e) TRUE)
  stopifnot(caught)
}
for (bad in list(0, -1, 1.5, NA_real_, Inf, numeric(0), c(1, 2),
                 TRUE, "2", 2+0i, matrix(2), 2^31)) {
  expect_error(double_cusum_tree(panel, bad, trim = 1))
}
expect_error(double_cusum_tree(matrix(0, 2, 3), 1, trim = 1))
expect_error(double_cusum_tree(panel, 1, trim = -1))
expect_error(double_cusum_tree(matrix(c(0, NA), 1), 1))
# Independent direct means and depth-first traversal check the whole tree.
source("tests/helpers/reference_candidates.R")
source("R/estimate_residual_scale.R")
reference_tree <- function(x, height, trim) {
  visit <- function(start, end, level) {
    nt <- end - start + 1L
    if (level > height || nt < 2L * trim + 2L) return(NULL)
    candidates <- reference_candidates(x[, start:end, drop = FALSE])
    candidates <- candidates[candidates$split > trim &
                             candidates$split < nt - trim, ]
    winner <- candidates[order(-candidates$statistic,
                                candidates$split, candidates$m)[1L], ]
    split <- as.integer(start + winner$split - 1L)
    node <- data.frame(level = level, start = start, split = split, end = end,
                       statistic = winner$statistic, m = winner$m)
    rbind(node, visit(start, split, level + 1L),
          visit(split + 1L, end, level + 1L))
  }
  visit(1L, ncol(x), 1L)
}
ordered_nodes <- function(nodes) {
  nodes <- nodes[order(nodes$level, nodes$start), ]
  rownames(nodes) <- NULL
  nodes
}
# Reuse the irregular panel from the trim checks, including a one-row case.
mixed <- rbind(c(1, -2, 0, 5, 4, 7, 2, -6, 9, 3),
               c(3, 1, -1, 0, 2, 1, 8, 4, -3, 6),
               c(-4, -3, -5, -1, 1, 2, 7, -2, 0, 5))
checked <- 0L
max_difference <- 0
for (x in list(mixed, mixed[1L, , drop = FALSE])) {
  for (height in 1:3) for (trim in 0:2) {
    expected <- ordered_nodes(reference_tree(x, height, trim))
    actual <- double_cusum_tree(x, height, trim)
    nodes <- ordered_nodes(actual$nodes)
    fields <- c("level", "start", "split", "end", "m")
    stopifnot(identical(nodes[, fields], expected[, fields]),
              identical(actual$change_points, sort(expected$split)))
    difference <- max(abs(nodes$statistic - expected$statistic))
    stopifnot(difference < 1e-12)
    max_difference <- max(max_difference, difference)

    # Direct segment means also check the connection to residual scaling.
    residuals <- x
    bounds <- c(0L, sort(expected$split), ncol(x))
    for (i in seq_len(length(bounds) - 1L)) {
      columns <- seq.int(bounds[i] + 1L, bounds[i + 1L])
      for (j in seq_len(nrow(x))) {
        residuals[j, columns] <- x[j, columns] - mean(x[j, columns])
      }
    }
    centered <- center_by_segments(x, actual$change_points)
    expected_scale <- apply(residuals, 1L, function(row) {
      max(sqrt(sum((row - mean(row))^2) / (length(row) - 1L)),
          1.4826 * median(abs(row - median(row))), 0.01)
    })
    stopifnot(isTRUE(all.equal(centered, residuals, tolerance = 1e-12)),
              isTRUE(all.equal(estimate_residual_scale(centered),
                               expected_scale, tolerance = 1e-12)))
    checked <- checked + 1L
  }
}
cat("All initial Double CUSUM tree tests passed:", checked,
    "independent tree/residual comparisons; max score difference",
    format(max_difference, digits = 16), "\n")
