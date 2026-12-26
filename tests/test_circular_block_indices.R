source("R/circular_block_indices.R")

# 4,5,1,2와 2,3,4를 붙인 뒤 앞의 6개만 남김.
indices <- circular_block_indices(5, c(4, 2), c(4, 3), size = 6)
stopifnot(identical(indices, c(4L, 5L, 1L, 2L, 2L, 3L)),
          identical(circular_block_indices(5, c(4, 2), c(4, 3)),
                    c(4L, 5L, 1L, 2L, 2L, 3L, 4L)),
          identical(circular_block_indices(5, c(4, 2), c(4, 3), 2),
                    c(4L, 5L)),
          identical(circular_block_indices(3, 3, 8),
                    c(3L, 1L, 2L, 3L, 1L, 2L, 3L, 1L)),
          identical(circular_block_indices(1, 1, 3), rep(1L, 3)))

# 같은 시간 번호를 두 행에 함께 적용하면 행 사이의 짝이 유지됨.
panel <- rbind(1:5, 10 * (1:5))
original <- panel
sampled <- panel[, indices, drop = FALSE]
stopifnot(identical(dim(sampled), c(2L, 6L)),
          identical(as.numeric(sampled[1, ]), c(4, 5, 1, 2, 2, 3)),
          identical(as.numeric(sampled[2, ]), c(40, 50, 10, 20, 20, 30)),
          identical(panel, original))

for (args in list(
  list(0, 1, 1), list(5, 0, 1), list(5, 6, 1),
  list(5, 1, 0), list(5, c(1, 2), 3), list(5, 1, 2, 3),
  list(5, 1, 2, 0), list(5, 1, 2, 1.5),
  list(5, c(1, NA), c(1, 1)), list(5, 1, Inf),
  list(5, TRUE, 1), list(5, matrix(1), 1),
  list(5, numeric(0), numeric(0)), list(5, 1, 1 + 0i))) {
  caught <- tryCatch({ do.call(circular_block_indices, args); FALSE },
                     error = function(e) TRUE)
  stopifnot(caught)
}
cat("All circular-block index tests passed.\n")
