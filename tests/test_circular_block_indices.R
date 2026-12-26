source("R/circular_block_indices.R")

# 공개 코드처럼 1부터 n까지 실제로 반복해 놓고 필요한 부분을 꺼냄.
# 나머지 연산을 쓰는 함수와 따로 비교함. 작은 예제의 양의 길이에만 씀.
# https://github.com/cran/hdbinseg/blob/1.0.3/R/dcbs.R#L315-L330
reference_indices <- function(n, starts, block_lengths,
                              size = sum(block_lengths)) {
  blocks <- lapply(seq_along(starts), function(i) {
    repeated <- rep(seq_len(n), 1 + ceiling(block_lengths[i] / n))
    repeated[seq.int(starts[i], length.out = block_lengths[i])]
  })
  unlist(blocks, use.names = FALSE)[seq_len(size)]
}

# 기존 손계산을 유지해 두 계산이 함께 틀리는 경우도 확인함.
cases <- list(
  list(args = list(5, c(4, 2), c(4, 3), 6),
       expected = c(4L, 5L, 1L, 2L, 2L, 3L)),
  list(args = list(5, c(4, 2), c(4, 3)),
       expected = c(4L, 5L, 1L, 2L, 2L, 3L, 4L)),
  list(args = list(5, c(4, 2), c(4, 3), 2), expected = c(4L, 5L)),
  list(args = list(3, 3, 8), expected = c(3L, 1L, 2L, 3L, 1L, 2L, 3L, 1L)),
  list(args = list(1, 1, 3), expected = rep(1L, 3)))
for (case in cases) {
  actual <- do.call(circular_block_indices, case$args)
  reference <- do.call(reference_indices, case$args)
  stopifnot(identical(actual, case$expected),
            identical(reference, case$expected))
}
indices <- do.call(circular_block_indices, cases[[1]]$args)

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
